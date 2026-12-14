{-# LANGUAGE CPP, NamedFieldPuns, TupleSections, LambdaCase,
   DuplicateRecordFields, RecordWildCards, TupleSections, ViewPatterns,
   TypeApplications, ScopedTypeVariables, BangPatterns #-}

-- | Set/unset breakpoints in the debuggee program
module GHC.Debugger.Breakpoint
  (
    -- * Set/unset and get breakpoints
    clearBreakpoints
  , setBreakpoint
  , getBreakpointsAt

    -- ** Conditional breakpoints and logpoints
  , condBreakEnableStatus
  , logMessageExpression
  ) where

import Prelude hiding ((<>))
import Control.Exception
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Reader
import Data.Bits (xor)
import Data.IORef
import qualified Colog.Core as Logger

import GHC
import GHC.ByteCode.Breakpoints
import GHC.Data.Maybe
import GHC.Driver.DynFlags as GHC
import GHC.Driver.Env
import GHC.Driver.Ppr as GHC
import GHC.Unit.Module.Graph as GHC
import GHC.Runtime.Interpreter
import GHC.Runtime.Debugger.Breakpoints as GHC
import GHC.Utils.Error (logOutput)
import GHC.Utils.Outputable as GHC
import qualified GHCi.BreakArray as BA

import GHC.Debugger.Monad
import GHC.Debugger.Session
import GHC.Debugger.Utils
import GHC.Debugger.Interface.Messages
import qualified GHC.Debugger.Data.BreakpointMap as BM
import Data.Function
import System.Directory (canonicalizePath, getCurrentDirectory)
import GHC.Debugger.Session.Builtin (debuggerRuntimeInternalModName)

--------------------------------------------------------------------------------
-- * Breakpoints
--------------------------------------------------------------------------------

-- | Remove all module breakpoints set on the given loaded module by path
--
-- If the argument is @Nothing@, clear all function breakpoints instead.
clearBreakpoints :: Maybe AbsFilePath -> Debugger ()
clearBreakpoints mfile = do
  -- It would be simpler to go to all loaded modules and disable all
  -- breakpoints for that module rather than keeping track,
  -- but much less efficient at scale.
  hsc_env <- getSession
  bpsRef <- asks activeBreakpoints
  bids <- getActiveBreakpoints mfile
  forM_ bids $ \bid -> do
    GHC.setupBreakpoint (hscInterp hsc_env) bid (breakpointStatusInt BreakpointDisabled)
    -- Clear out from the state
    liftIO $ modifyIORef bpsRef (BM.delete bid)

getBreakpointsAt :: Breakpoint -> Debugger (Maybe SourceSpan)
getBreakpointsAt ModuleBreak{path, lineNum, columnNum} = do
  mmodl <- getModuleByPath path
  case mmodl of
    Left e -> do
      logSDoc Logger.Warning e
      return Nothing
    Right modl -> do
      mbfnd <- findBreakpoint (GHC.moduleNodeInfoModule modl) lineNum columnNum
      cwd <- mkAbsolute <$> liftIO getCurrentDirectory
      return $ realSrcSpanToSourceSpan cwd . snd <$> mbfnd
getBreakpointsAt _ = error "unexpected getbreakpoints without ModuleBreak"

-- | Set a breakpoint in this session
setBreakpoint :: Breakpoint -> BreakpointStatus -> BreakpointAction -> Debugger BreakFound
setBreakpoint bp BreakpointAfterCountCond{} _action = do
  logSDoc Logger.Warning $
    text $ "Setting a hit count condition on a conditional breakpoint is not yet supported. Ignoring breakpoint " ++ show bp
  return BreakNotFound
setBreakpoint ModuleBreak{path, lineNum, columnNum} bp_status action = do
  mmodl <- getModuleByPath path
  case mmodl of
    Left e -> do
      logSDoc Logger.Warning e
      return BreakNotFound
    Right modl -> do
      findBreakpoint (GHC.moduleNodeInfoModule modl) lineNum columnNum >>= \case
        Nothing -> return BreakNotFound
        Just (bix, spn) -> do
          let bid = BreakpointId { bi_tick_mod = GHC.moduleNodeInfoModule modl
                                 , bi_tick_index = bix }
              binfo = BreakpointInfo
                        { bpInfoStatus = bp_status
                        , bpInfoKind = ModuleBreakpointKind
                        , bpInfoAction = action}
          (changed, ibis) <- registerBreakpoint bid binfo
          cwd <- mkAbsolute <$> liftIO getCurrentDirectory
          return $ BreakFound
            { changed = changed
            , sourceSpan = realSrcSpanToSourceSpan cwd spn
            , breakId = ibis
            }
setBreakpoint FunctionBreak{function} bp_status action = do
  logger <- getLogger
  resolveFunctionBreakpoint function >>= \case
    Left e -> do
      liftIO $ logOutput logger $ text $
        "Failed to resolve function breakpoint " ++ function ++ ".\n" ++ showPprUnsafe e ++ "\nIgnoring..."
      return BreakNotFound
    Right (modl, mod_info, fun_str) -> do
      let modBreaks = GHC.modInfoModBreaks mod_info
          applyBreak (bix, spn) = do
            let bid = BreakpointId { bi_tick_mod = modl
                                   , bi_tick_index = bix }
                binfo = BreakpointInfo
                        { bpInfoStatus = bp_status
                        , bpInfoKind = FunctionBreakpointKind
                        , bpInfoAction = action}
            (changed, ibis) <- registerBreakpoint bid binfo
            cwd <- mkAbsolute <$> liftIO getCurrentDirectory
            return $ BreakFound
              { changed = changed
              , sourceSpan = realSrcSpanToSourceSpan cwd spn
              , breakId = ibis
              }
      case maybe [] (findBreakForBind fun_str . imodBreaks_modBreaks) modBreaks of
        []  -> do
          liftIO $ logOutput logger (text $ "No breakpoint found by name " ++ function ++ ". Ignoring...")
          return BreakNotFound
        [b] -> applyBreak b
        bs  -> do
          liftIO $ logOutput logger (text $ "Ambiguous breakpoint found by name " ++ function ++ ": " ++ show bs ++ ". Setting breakpoints in all...")
          ManyBreaksFound <$> mapM applyBreak bs
-- The assert can be removed once we have a way to register actions for exception breakpoints.
setBreakpoint exception_bp bp_status action = assert (action == BreakpointStop) $ do
  let ch_opt | BreakpointDisabled <- bp_status
             = gopt_unset
             | otherwise
             = gopt_set
      opt | OnUncaughtExceptionsBreak <- exception_bp
          = Opt_BreakOnError
          | OnExceptionsBreak <- exception_bp
          = Opt_BreakOnException
  dflags <- getInteractiveDebuggerDynFlags
  let
    -- changed if option is ON and bp is OFF (breakpoint disabled), or if
    -- option is OFF and bp is ON (i.e. XOR)
    breakOn = bp_status /= BreakpointDisabled
    didChange = gopt opt dflags `xor` breakOn
  setInteractiveDebuggerDynFlags $ dflags `ch_opt` opt
  return (BreakFoundNoLoc didChange)

--------------------------------------------------------------------------------
-- * Lower-level interface
--------------------------------------------------------------------------------

-- | Registers or deletes a breakpoint in the GHC session and from the list of
-- active breakpoints that is kept in 'DebuggerState', depending on the
-- 'BreakpointStatus' being set.
--
-- Returns @True@ when the breakpoint status is changed.
registerBreakpoint :: GHC.BreakpointId -> BreakpointInfo -> Debugger (Bool, [GHC.InternalBreakpointId])
registerBreakpoint bp info@BreakpointInfo{bpInfoStatus = status} = do

  -- Set breakpoint in GHC session
  let breakpoint_count = breakpointStatusInt status
  hsc_env <- GHC.getSession
  internal_break_ids <- getInternalBreaksOf bp
  changed <- forM internal_break_ids $ \ibi -> do
    GHC.setupBreakpoint (hscInterp hsc_env) ibi breakpoint_count

    -- Register breakpoint in Debugger state for every internal breakpoint
    brksMapRef <- asks activeBreakpoints
    liftIO $ atomicModifyIORef' brksMapRef $ \brksMap ->
      case status of
        -- Disabling the breakpoint:
        BreakpointDisabled ->
          (BM.delete ibi brksMap, True{-assume map always contains BP, thus changes on deletion-})

        -- Enabling the breakpoint:
        _ -> case BM.lookup ibi brksMap of
          Just info'
            | info' == info
            -> -- Nothing changed, OK
               (brksMap, False)
          _ -> -- Else, insert
            (BM.insert ibi info brksMap, True)

  return (any id changed, internal_break_ids)

-- | Get a list with all currently active breakpoints on the given module (by path)
--
-- If the path argument is @Nothing@, get all active function breakpoints instead
getActiveBreakpoints :: Maybe AbsFilePath -> Debugger [GHC.InternalBreakpointId]
getActiveBreakpoints mfile = do
  bm <- asks activeBreakpoints >>= liftIO . readIORef
  case mfile of
    Just file -> do
      mms <- getModuleByPath file
      case mms of
        Right ms -> do
          hug <- hsc_HUG <$> getSession
          -- Return all active IBIs whose occurrence (source) module
          -- matches the argument source module.
          map fst <$> filterM (\(ibi, info)  -> do
            ibi_occ_mod <- getBreakSourceMod ibi <$> readIModBreaks hug ibi & liftIO
            assert (bpInfoStatus info /= BreakpointDisabled) $
              return (ibi_occ_mod == GHC.moduleNodeInfoModule ms)
            ) (BM.toList bm)
        Left e -> do
          logSDoc Logger.Warning e
          return []
    Nothing -> do
      return
        [ ibi
        | (ibi, BreakpointInfo{bpInfoStatus=status, bpInfoKind=kind}) <- BM.toList bm
        -- Keep only function breakpoints in this case
        , FunctionBreakpointKind == kind
        , assert (status > BreakpointDisabled) True
        ]

-- | Turn a 'BreakpointStatus' into its 'Int' representation for 'BreakArray'
breakpointStatusInt :: BreakpointStatus -> Int
breakpointStatusInt = \case
  BreakpointEnabled          -> BA.breakOn  -- 0
  BreakpointDisabled         -> BA.breakOff -- -1
  BreakpointAfterCount n     -> n           -- n
  BreakpointWhenCond{}       -> BA.breakOn  -- always stop, cond evaluated after
  BreakpointAfterCountCond{} -> BA.breakOn  -- ditto, decrease only when cond is true

-- | Find all the internal breakpoints that use the given source-level breakpoint id
getInternalBreaksOf :: BreakpointId -> Debugger [InternalBreakpointId]
getInternalBreaksOf bi = do
  bs <- mkBreakpointOccurrences
  return $
    fromMaybe [] {- still not found after refresh -} $
      lookupBreakpointOccurrences bs bi

--------------------------------------------------------------------------------
-- * Utils
--------------------------------------------------------------------------------

-- | Turn a @hitCount :: Maybe Int@ and @condition :: Maybe Text@ into an enabled @BreakpointStatus@.
condBreakEnableStatus :: Maybe Int {-^ hitCount -} -> Maybe String {-^ condition -} -> BreakpointStatus
condBreakEnableStatus hitCount condition = do
  case (hitCount, condition) of
    (Nothing, Nothing) -> BreakpointEnabled
    (Just i,  Nothing) -> BreakpointAfterCount i
    (Nothing, Just c)  -> BreakpointWhenCond c
    (Just i,  Just c)  -> BreakpointAfterCountCond i c


-- | @logMessageExpression "foo = {show foo}" = "putStrLn (concat [\"foo = \", show foo])"@
--
--   Braces are preserved if escaped with a backslash. Some unescaped braces are
--   fine: opening braces in antiquotations and closing braces outside of them.
logMessageExpression :: String -> String
logMessageExpression tmpl = apply (internal "putStrLn") [ apply (internal "concat") [ parts ]]
  where
    parts = mkList $ map renderPart (parseQC [] tmpl)
    renderPart (Literal s) = show s
    renderPart (AntiQuote e) = e
    mkList ys = foldr (\ x xs -> apply (internal "cons") [x,xs]) (internal "nil") ys
    internal x = GHC.moduleNameString debuggerRuntimeInternalModName ++ "." ++ x
    apply f xs = unwords $ f : map (\x -> "(" ++ x ++ ")") xs

-- Taken from interpolatedstring-perl6 package
data StringPart = Literal String | AntiQuote String deriving Show

unQC :: String -> String -> [StringPart]
unQC a []          = [Literal (reverse a)]
unQC a ('\\':x:xs) = unQC (x:a) xs
unQC a ('\\':[])   = unQC ('\\':a) []
unQC a ('}':xs)    = AntiQuote (reverse a) : parseQC [] xs
unQC a (x:xs)      = unQC (x:a) xs

parseQC :: String -> String -> [StringPart]
parseQC a []           = [Literal (reverse a)]
parseQC a ('\\':'\\':xs) = parseQC ('\\':a) xs
parseQC a ('\\':'{':xs) = parseQC ('{':a) xs
parseQC a ('\\':[])    = parseQC ('\\':a) []
parseQC a ('{':xs)     = Literal (reverse a) : unQC [] xs
parseQC a (x:xs)       = parseQC (x:a) xs

-- | Get a 'ModSummary' of a loaded module given its 'FilePath'
getModuleByPath :: AbsFilePath -> Debugger (Either SDoc GHC.ModuleNodeInfo)
getModuleByPath path = do
  -- TODO (bytecode libraries): getAllLoadedModules skips any ModuleNodeFixed, and only includes modules from home units.
  -- get all loaded modules every time as the loaded modules may have changed
  lms <- getAllLoadedModulesWithPaths

  matches <- case filter ((== path) . fst) lms of
    [] -> do
      -- The two paths can name the same file in different ways, for example
      -- with `..` or through a symbolic link (#422). Compare the canonical paths.
      canonPath <- liftIO $ canonicalize path
      filterM (\(p, _) -> (== canonPath) <$> liftIO (canonicalize p)) lms
    xs -> return xs

  return $ case matches of
    [x] -> Right (snd x)
    [] -> Left $ text "No module matched" <+> text (unAbs path) <> text "."
               $$ text "Loaded modules:"
               $$ vcat (map (text . unAbs . fst) lms)
               $$ text "Perhaps you've set a breakpoint on a module that isn't loaded into the session?"
    xs -> Left $ text "Too many modules (" <> ppr (map (GHC.moduleNodeInfoModule . snd) xs) <> text ") matched" <+> text (unAbs path)
              <> text ". Please report a bug at https://github.com/well-typed/haskell-debugger."
  where
    -- If the path cannot be made canonical, keep it as it is.
    canonicalize :: AbsFilePath -> IO FilePath
    canonicalize (unAbs -> p) = either (\(_ :: IOException) -> p) id <$> try (canonicalizePath p)

-- | Find a 'BreakpointId' index and its span from a module + line + column.
--
-- Used by 'setBreakpoints' and 'GetBreakpointsAt' requests
findBreakpoint :: Module {-^ module -} -> Int {-^ line num -} -> Maybe Int {-^ column num -} -> Debugger (Maybe (Int, RealSrcSpan))
findBreakpoint modl lineNum columnNum = do
  -- TODO: Cache moduleLineMap?
  mticks <- makeModuleLineMap modl
  let mbid = do
        ticks <- mticks
        case columnNum of
          Nothing -> findBreakByLine lineNum ticks
          Just col -> findBreakByCoord (lineNum, col) ticks
  return mbid
