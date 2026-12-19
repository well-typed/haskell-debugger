{-# LANGUAGE LambdaCase, RecordWildCards, TemplateHaskell, ScopedTypeVariables, CPP #-}

module Development.Debug.ScriptRuntime where

import Data.Functor.Contravariant
import Data.List (isPrefixOf)
import System.IO
import System.Exit
import System.Environment
import Control.Monad
import Control.Monad.IO.Class
import Control.Concurrent
#if !MIN_VERSION_ghc(10,0,0)
import GHC.Conc ( labelThread )
#endif
import Control.Exception (displayException, displayExceptionWithInfo, toException, ExceptionWithContext (..))
import Unsafe.Coerce (unsafeCoerce)

import Colog.Core
import qualified Colog.Core as Logger

import Development.Debug.Session.Setup

import GHC.Debugger.Monad
import GHC.Debugger hiding (Command)
import GHC.Debugger.Debuggee (DebuggerLog (..), mkCliInterpreterSettings, DebuggerMessage (LogSDoc))
import GHC.Debugger.Script
    ( ScriptMsg(..),
      DebugExecutionArgs(..),
      Script(Script), mkInitScriptEvalEnv )
import GHC.Debugger.Backend
import GHC.Debugger.Data.Supervisor
import GHC.Debugger.Session (interactiveGhcDebuggerUnitId, addInteractiveGhcDebuggerUnit', modifyInteractiveDebuggerDynFlags)
import GHC.Debugger.Session.Builtin (debuggerScriptUnitId)
import qualified GHC.Debugger.Interface.Messages as D

import GHC (GhcMonad, Ghc, InteractiveImport (IIDecl))
import qualified GHC
import qualified GHC.Driver.Monad as GHC
import qualified GHC.Plugins as GHC hiding (exprType)
import qualified GHC.Runtime.Context as GHCi
import qualified GHC.Runtime.Interpreter as GHC
import GHCi.RemoteTypes (HValue(..))
import qualified GHCi.RemoteTypes as GHC
import qualified GHC.Linker.Loader as Loader
#if MIN_VERSION_ghc(10,0,0)
import qualified GHC.Linker.Types as Loader
#endif
import qualified System.OsString as OsString
import qualified Data.Text as T
import qualified Control.Monad.Catch.Pure as MC
import Language.Haskell.TH (namePackage)
import qualified Language.Haskell.TH.Syntax as TH

haskellDebuggerUnitId :: GHC.UnitId
haskellDebuggerUnitId = GHC.toUnitId . GHC.stringToUnit $ $(maybe (fail "no package") TH.lift (namePackage 'Script))

-- | TODO: make option to support third party Script libraries.
--         Then we would also have to check compatibility of Binary instances (i.e. versioning)
--         I suppose derived instances are not the best for that, we could have golden tests though.
useCompiledScriptUnit :: Bool
useCompiledScriptUnit = False

-- | Bind a host value under 'name'. 'tyStr' is the value's type written
-- as Haskell source, resolved in the current interactive context.
bindHostValue :: String -> String -> a -> Ghc ()
bindHostValue name tyStr val = do
  -- Get the GHC 'Type' by type-checking a dummy expression
  ty <- GHC.exprType GHC.TM_Default ("undefined :: " ++ tyStr)

  us <- liftIO $ GHC.mkSplitUniqSupply
#if MIN_VERSION_ghc(10,0,0)
              GHC.PluginTag   -- no good choice, but only relevant for debugging i believe.
#else
              'H'
#endif
  let n  = GHC.mkInternalName (GHC.uniqFromSupply us) (GHC.mkVarOcc name) GHC.noSrcSpan
      i  = GHC.mkVanillaGlobal n ty

  hsc_env <- GHC.getSession
  let interp = GHC.hscInterp hsc_env

  -- Wrap the value (internal interpreter: this is just a StablePtr)
  fhv <- liftIO $ GHC.mkRemoteRef (HValue (unsafeCoerce val))
                  >>= GHC.mkFinalizedHValue interp

  -- Make the name resolvable at runtime...
  liftIO $ do
    Loader.initLoaderState interp hsc_env
    Loader.extendLoadedEnv interp
#if MIN_VERSION_ghc(10,0,0)
      Loader.modifyHomePackageBytecodeState
#endif
      [(n, fhv)]
  -- ...and visible to the renamer/typechecker
  GHC.modifySession $ \env ->
    env { GHC.hsc_IC = GHCi.extendInteractiveContextWithIds (GHC.hsc_IC env) [i] }

data InteractiveLog
  = IDebuggerLog DebuggerLog
  | ISessionSetupLog (WithSeverity SessionSetupLog)
  | IScriptLog ScriptLog

data ScriptLog
  = ScriptMsg ScriptMsg  -- outputs/errors from scripts
  | DbgLog DebuggerLog   -- setting up ghc session

newtype ScriptCommand = ScriptCommand String

data ScriptRuntime = ScriptRuntime
  { sendScriptCommand :: ScriptCommand -> IO ()
  , backendThread :: ThreadId
  , scriptThread :: ThreadId
    -- ^ output is sent back via the logger.
  , debugExecutionArgs :: DebugExecutionArgs
  }

initScriptRuntime :: LogAction IO InteractiveLog -> Supervisor -> DebugRunnerConf -> RunDebuggerSettings -> DebugExecutionArgs -> IO ScriptRuntime
initScriptRuntime logger sup conf runConf debugExecutionArgs = do
  let hieBiosLogger = contramap ISessionSetupLog logger
  hieDebugRunner hieBiosLogger conf >>= \case
   Left e               -> exitWithMsg e
   Right (ghcInvocation, debugRunner) -> do
     let debugRec = contramap (IDebuggerLog . demoteIgnoredBreakpoint) logger
     (backend, backendAct) <- debuggerThreadBackend debugRec debugRunner runConf
     backendThread <- spawn sup Propagate backendAct
     GotGhcSessionInfo ghcs <- sendSync backend GetGhcSessionInfo
     (sendScriptCommand, scriptEvalAct) <-
       scriptEvalThread (contramap IScriptLog logger) runConf debugExecutionArgs
         ghcs backend ghcInvocation{gi_args = []}
     scriptThread <- spawn sup Propagate scriptEvalAct
     pure $ ScriptRuntime{..}

exitWithMsg :: String -> IO a
exitWithMsg msg = do
  hPutStrLn stderr msg
  exitWith (ExitFailure 33)

scriptEvalThread :: LogAction IO ScriptLog -> RunDebuggerSettings -> DebugExecutionArgs
                 -> GhcSessionInfo -> DbgBackend -> GhcInvocation
                 -> IO (ScriptCommand -> IO (), IO ())
scriptEvalThread logger runConf debugExecutionArgs ghcs dbgBackend gi = do
  cmds <- newChan
  block <- newEmptyMVar
  let sendCmd cmd = do
        writeChan cmds (cmd, putMVar block ())
        takeMVar block
  pure (sendCmd, thread $ readChan cmds) where
  LogAction output = contramap ScriptMsg logger
  dbgLog = contramap DbgLog logger
  -- TODO: this whole thread should run in a separate process and communicate via pipe.
  thread getCmd = do
    setupScriptEvalSession dbgLog runConf debugExecutionArgs gi ghcs $ do
      -- `load` runs within the `execStmt` of its statement, which reads the
      -- session back after evaluation, so the changes persist.
      session <- GHC.reifyGhc pure
      let
        onGhcError :: (String -> Ghc a) -> Ghc a -> Ghc a
        onGhcError h m = m `MC.catches`
          [ MC.Handler $ \(e :: GHC.SourceError) -> h (show e)
          , MC.Handler $ \e@(ExceptionWithContext _ (g :: GHC.GhcException)) -> do
              liftIO $ output $ ScriptDebug $ T.pack $ displayExceptionWithInfo (toException e)
              h (show g) ]
        -- Errors are returned, other messages go to the debug log, like the
        -- deprecation warning for `GHC.GHCi` at each `setContext`.
        loadModule fp = GHC.reflectGhc
          (onGhcError (pure . Just) (Nothing <$ withGhcLoggerToDebug dbgLog (loadScriptModule fp)))
          session
        iScriptEnv = mkInitScriptEvalEnv dbgBackend
          output
          debugExecutionArgs
          loadModule

      withGhcLoggerToDebug dbgLog $ do

        GHC.setContext [ IIDecl $ GHC.simpleImportDecl $ GHC.mkModuleName s
                       | s <- ["GHC.Debugger.Script", "GHC.GHCi"] ]

        -- assumes internal interpreter, which is fine if we run the whole
        -- `thread` function in a separate process, with
        --  - dbgBackend
        --  - getCmd
        -- both backed by a pipe/socket to the process running the debugger thread and CLI,
        -- respectively.
        bindHostValue "_iscript_eval_env" "InitScriptEvalEnv" iScriptEnv

        void $ GHC.execStmt "_script_eval_env <- initScriptEvalEnv _iscript_eval_env" GHC.execOptions

        _ <- GHC.runDecls "instance GHC.GHCi.GHCiSandboxIO Script where ghciStepIO = runScript _script_eval_env"
        GHC.setGHCiMonad "Script"

        -- A 'Name' before GHC 10.1, a 'TyThing' since then.
        [replPrintDef] <- GHC.runDecls "replPrintDef x = runScript _script_eval_env (replPrint x)"

        GHC.modifySession $ \hsc_env ->
          hsc_env {GHC.hsc_IC = GHCi.setInteractivePrintName (GHC.hsc_IC hsc_env) (GHC.getName replPrintDef)}

      liftIO $ do
        tid <- myThreadId
        labelThread tid "Script Evaluator"
      forever $ liftIO getCmd >>= \(ScriptCommand cmd, done) -> (`MC.finally` liftIO done) $ do
        liftIO $ output $ ScriptDebug $ T.pack $ "COMMAND: " ++ cmd
        onGhcError (liftIO . output . ErrorMessage . T.pack) $
          GHC.execStmt cmd GHC.execOptions >>= \case
            -- See Note [Exceptions escaping REPL statements]
            GHC.ExecComplete (Left e) _ -> liftIO $ output $ Stdout (T.pack $ displayException e)
            _ -> pure ()

getDBs :: GhcSessionInfo -> IO [GHC.PackageDBFlag]
getDBs GhcSessionInfo{..} = do
  extra <- traverse OsString.encodeUtf =<< lookupEnv "HDB_SCRIPT_PACKAGEDB"
  pure $ ghcSessionPackageDBs ++ [GHC.PackageDB (GHC.PkgDbPath s) | Just s <- [extra]]

getDepsAndDBs :: GhcSessionInfo -> Ghc ([GHC.UnitId], [GHC.PackageDBFlag])
getDepsAndDBs gsi = do
  dbs <- liftIO $ getDBs gsi
  base <- GHC.baseUnitId <$> GHC.getDynFlags
  pure (base : [haskellDebuggerUnitId | useCompiledScriptUnit], dbs)

setupScriptEvalSession :: LogAction IO DebuggerLog -> RunDebuggerSettings -> DebugExecutionArgs
                       -> GhcInvocation -> GhcSessionInfo -> Ghc () -> IO ()
setupScriptEvalSession dbgL runConf debugExecutionArgs GhcInvocation{..} debuggeeSession m = runGhc (Just gi_libdir) $ do
  cliIS <- liftIO $ mkCliInterpreterSettings True Nothing -- internal, normal stdin.
  let runConf' = runConf {interpreterSettings = cliIS }
  -- TODO: disable writing .hi and .gbc files or set a dump-dir.
  runner dbgL runConf' (unAbs $ projectRoot debugExecutionArgs) gi_args id $ do
    (deps,dbs) <- getDepsAndDBs debuggeeSession

    GHC.modifySessionM $ liftIO . addInteractiveGhcDebuggerUnit' dbs deps
    GHC.modifySession $ GHC.hscSetActiveUnitId interactiveGhcDebuggerUnitId
    unless useCompiledScriptUnit $ do
      dflags <- GHC.getDynFlags
      loadScript dbgL (GHC.targetWays_ dflags)
      GHC.modifySessionM $ liftIO . addInteractiveGhcDebuggerUnit' dbs (debuggerScriptUnitId:deps)

    modifyInteractiveDebuggerDynFlags (`GHC.gopt_unset` GHC.Opt_NoIt)
#if MIN_VERSION_ghc(10,1,0)
    -- To resume a thread, GHC waits for the last sandboxed evaluation that
    -- started in the process. With the internal interpreter that would be the
    -- script statement which asks for the resume, so both would wait forever.
    modifyInteractiveDebuggerDynFlags (`GHC.gopt_unset` GHC.Opt_GhciSandbox)
#endif

    m

-- | Uses `DebuggerLog Logger.Debug` for ghc logs emitted by the enclosed action.
withGhcLoggerToDebug :: GhcMonad m => LogAction IO DebuggerLog -> m a -> m a
withGhcLoggerToDebug l m = do
  dflags <- GHC.getSessionDynFlags
  GHC.modifyLogger $
    -- Emit it all as Debug-level debugger logs
    GHC.pushLogHook $ const $ \_ _ _ sdoc ->
      l <& DebuggerLog Logger.Debug (LogSDoc dflags sdoc)
  m `MC.finally` GHC.modifyLogger GHC.popLogHook

-- | GHC reports breakpoints hit while forcing values as regular output.
demoteIgnoredBreakpoint :: DebuggerLog -> DebuggerLog
demoteIgnoredBreakpoint = \case
  GHCLog _ _ _ sdoc
    | let msg = GHC.showSDocUnsafe sdoc
    , "*** Ignoring breakpoint" `isPrefixOf` msg
    -> DebuggerSessionLog Logger.Debug (T.pack msg)
  l -> l

sendSync :: DbgBackend -> D.Command -> IO Response
sendSync DbgBackend{..} cmd = do
  syncRequests cmd
  syncResponses
