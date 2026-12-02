module GHC.Debugger.Runtime.Instances.Discover
  (
  -- * Runtime 'DebugView' instance
    DebugViewInstance(..)

  -- * Cache for runtime instances
  , RuntimeInstancesCache
  , getDebugViewInstance
  , emptyRuntimeInstancesCache

  -- * Finding runtime instances utils
  , compileAndLoadMthd
  ) where

import Data.IORef
import Data.Function ((&))
import Control.Exception
import Control.Monad.Reader

import GHC
#if MIN_VERSION_ghc(10,1,0)
import GHC.Builtin.KnownKeys (ioTyConKey)
import GHC.Runtime.Eval.Types
#else
import GHC.Builtin.Names
#endif
import GHC.Core.TyCon
import GHC.Core.Type
import GHC.Core.Map.Type
import GHC.Driver.Config
import GHC.Driver.Env
import GHC.Driver.Main
import GHC.HsToCore.Expr
import GHC.HsToCore.Monad
import GHC.Plugins
import GHC.Rename.Env
import GHC.Rename.Expr
import GHC.Runtime.Interpreter as Interp
import GHC.Tc.Gen.Expr
import GHC.Tc.Solver
import GHC.Tc.Types.Evidence
import GHC.Tc.Utils.Env
import GHC.Tc.Utils.Monad
import GHC.Tc.Utils.TcType
import GHC.Tc.Zonk.Type
import GHCi.Message

import GHC.Debugger.Monad
import GHC.Debugger.Session.Builtin
import Colog.Core as Logger

--------------------------------------------------------------------------------
-- * The Cache-level interface for runtime 'DebugView' instances
--------------------------------------------------------------------------------

-- | Cache 'DebugView' instances found at runtime to avoid trying to find them again.
-- If we found that a particular type doesn't have an instance, we record that as well.
type RuntimeInstancesCache = TypeMap (Maybe DebugViewInstance)

-- | Get a 'DebugViewInstance' for the given type, if one exists.
-- Looks up in the cache and otherwise tries to find the instance.
-- Returns @Nothing@ if no instance could be found.
getDebugViewInstance :: Type -> Debugger (Maybe DebugViewInstance)
getDebugViewInstance ty = do
  rtinMapRef <- asks rtinstancesCache
  rtinMap    <- readIORef rtinMapRef & liftIO
  case lookupTypeMap rtinMap ty of
    Nothing -> do
      res <- findDebugViewInstance ty
      writeIORef rtinMapRef
        (extendTypeMap rtinMap ty res) & liftIO
      return res
    Just res ->
      return res

-- | An empty 'RuntimeInstancesCache'
emptyRuntimeInstancesCache :: RuntimeInstancesCache
emptyRuntimeInstancesCache = emptyTypeMap

--------------------------------------------------------------------------------
-- * Medium level interface for 'DebugView' on 'ForeignHValue's
-- This is cached by GHC.Debugger.Runtime.Instances.Cache
--------------------------------------------------------------------------------

-- | A 'DebugView' instance wrapper to call on values on the (potentially
-- foreign) interpreter heap
data DebugViewInstance = DebugViewInstance
  { -- | 'debugValueIOWrapper' for a specific instance
    instDebugValue  :: ForeignHValue -> IO (Either SomeException ForeignHValue)

    -- | 'debugFieldsIOWrapper' for a specific instance
  , instDebugFields :: ForeignHValue -> IO (Either SomeException ForeignHValue)

    -- | 'VarValueIO' type
    -- todo: pointless to compute this every time... (both of them)
  , varValueIOTy  :: Type
    -- | 'VarFieldsIO' type
  , varFieldsIOTy :: Type
  }

--------------------------------------------------------------------------------
-- * Impl. to find instance and load instance methods applied to right dictionary
--------------------------------------------------------------------------------

-- | Try to find the 'DebugView' instance for a given type using the
-- @haskell-debugger-view@ unit found at session set-up time (see
-- @'hsDbgViewUnitId'@)
findDebugViewInstance :: Type -> Debugger (Maybe DebugViewInstance)
findDebugViewInstance needle_ty = do
  hsc_env <- getSession

  mhdv_uid <- getHsDebuggerViewUid
  case mhdv_uid of
    Just hdv_uid -> do
      let modl = mkModule (RealUnit (Definite hdv_uid)) debuggerViewClassModName
      let mthdRdrName mthStr = mkOrig modl (mkVarOcc mthStr) :: RdrName

      (err_msgs, res) <- liftIO $
        runTcInteractive
#if MIN_VERSION_ghc(10,1,0)
          StartAndStopTcMPlugins
#endif
          hsc_env $ do

        -- Types used by DebugView.
#if MIN_VERSION_ghc(9,14,2)
        let lookupTyConName occ = greName <$> lookupTypeOccRn occ
#else
        let lookupTyConName occ = lookupTypeOccRn occ
#endif
        varValueIOTy    <-  fmap mkTyConTy . tcLookupTyCon
                        =<< lookupTyConName (mkOrig modl (mkTcOcc "VarValueIO"))
        varFieldsIOTy   <-  fmap mkTyConTy . tcLookupTyCon
                        =<< lookupTyConName (mkOrig modl (mkTcOcc "VarFieldsIO"))

#if MIN_VERSION_ghc(10,1,0)
        ioTyCon <- tcLookupKnownKeyTyCon ioTyConKey
#else
        ioTyCon <- tcLookupTyCon ioTyConName
#endif

        -- Try to compile and load an expression for all methods of `DebugView`
        -- applied to the dictionary for the given Type (`needle_ty`)
        let debugValueME  = nlHsVar $ mthdRdrName "debugValueIOWrapper"
            debugFieldsME = nlHsVar $ mthdRdrName "debugFieldsIOWrapper"
            debugValueWrapperMT =
              mkVisFunTyMany needle_ty $
                mkTyConApp ioTyCon [mkListTy varValueIOTy]
            debugFieldsWrapperMT =
              mkVisFunTyMany needle_ty $
                mkTyConApp ioTyCon [mkListTy varFieldsIOTy]
        !debugValue_fval  <- compileAndLoadMthd debugValueME  debugValueWrapperMT
        !debugFields_fval <- compileAndLoadMthd debugFieldsME debugFieldsWrapperMT

        let interp    = hscInterp hsc_env
#if defined(GHC_HAS_MULTITHREADED_DBG)
            eval_opts = (initEvalOpts (hsc_dflags hsc_env) EvalStepNone) { readAllBreaks = False }

            evalAndWait expr = do
              main_tid <- evalStmt interp eval_opts expr
              handleStatus main_tid =<< waitThreadResult interp main_tid eval_opts main_tid

            -- If we hit a breakpoint while evaluating this, just keep going.
            handleStatus main_tid (EvalBreak _ _ resume_tid _) = do
              resume_fhv <- mkFinalizedHValue interp resume_tid
              Interp.resumeStmt interp eval_opts resume_fhv
              handleStatus main_tid =<< waitThreadResult interp resume_fhv eval_opts main_tid
            handleStatus _ (EvalComplete _ r) = handleResult r
#else
            eval_opts = initEvalOpts (hsc_dflags hsc_env) EvalStepNone

            evalAndWait expr = handleStatus =<< evalStmt interp eval_opts expr

            -- If we hit a breakpoint while evaluating this, just keep going.
            handleStatus (EvalBreak _ _ resume_ctxt _) = do
              resume_ctxt_fhv <- mkFinalizedHValue interp resume_ctxt
              handleStatus =<< Interp.resumeStmt interp eval_opts resume_ctxt_fhv
            handleStatus (EvalComplete _ r) = handleResult r
#endif

            -- When completed, return value
            handleResult (EvalException e) =
              return (Left (fromSerializableException e))
            handleResult (EvalSuccess [hval]) =
              return (Right hval)
            handleResult (EvalSuccess _) =
              return (Left (SomeException (userError "unexpected more than one value bound for evaluation of DebugView method")))

        return DebugViewInstance
          { instDebugValue = \x_fval ->
              evalAndWait (EvalThis debugValue_fval `EvalApp` EvalThis x_fval)
          , instDebugFields = \x_fval ->
              evalAndWait (EvalThis debugFields_fval `EvalApp` EvalThis x_fval)
          , varValueIOTy
          , varFieldsIOTy
          }

      case res of
        Nothing -> do
          logSDoc Logger.Debug $
            text "Couldn't compile DebugView instance for" <+> ppr needle_ty $$ ppr err_msgs
          -- The error is for debug purposes. We simply won't use a custom instance:
          return Nothing
        Just is ->
          return $ Just is
    Nothing ->
      -- Custom view is disabled
      return Nothing

-- | Try to compile and load a class method for the given type.
--
-- E.g. @compileAndLoadMthd (nlHsVar "foo") <ty>@ returns the
-- foreign value for an expression @foo@ applied to the dictionary required to
-- produce the final requested type
compileAndLoadMthd :: LHsExpr GhcPs -- ^ Expr of method/expr that takes dictionary
                   -> Type         -- ^ The final type of expr when funct is alredy applied to dict
                   -> TcM ForeignHValue
compileAndLoadMthd expr mthTy = do
  hsc_env <- getTopEnv

  -- Rn, Tc, desugar applied to dictionary
  (expr', _)    <- rnExpr (unLoc expr)
  (expr'', wcs) <- captureConstraints $ tcExpr expr' (Check mthTy)
  ev            <- simplifyTop wcs
  failIfErrsM -- Before Zonking! If solving the constraint failed, `ev == []`.
  let final_exp = mkHsDictLet (EvBinds ev) (noLocA expr'')
  tc_expr_final <- zonkTopLExpr final_exp
  (_, Just ds_expr) <- initDsTc $ dsLExpr tc_expr_final

  -- Compile to a BCO and load it
  (mthd_fval, _, _) <- liftIO $ hscCompileCoreExpr hsc_env noSrcSpan ds_expr

  return mthd_fval
