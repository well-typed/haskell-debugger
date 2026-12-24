{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE NondecreasingIndentation #-}

-- | TODO: This module should be called Launch.
module Development.Debug.Adapter.Init
  ( module Development.Debug.Adapter.Init
  , DAPSessionLog(..)
  )
  where


import GHC.IO.Handle
import qualified Data.Text as T
import qualified System.Process as P
import Control.Exception (displayExceptionWithInfo, ExceptionWithContext (ExceptionWithContext), AsyncException (..))
import Control.Monad (when, void)
import Control.Monad.Except
import Control.Monad.Trans
import Control.Monad.Trans.Control (liftBaseDiscard)
import Data.Maybe
import Data.UUID.V4 qualified as UUID
import System.IO
import GHC.IO.Encoding
import Control.Monad.Catch
import Control.Concurrent
import Data.Aeson as Aeson
import GHC.Generics
import System.Directory
import System.FilePath (makeRelative)
import Data.Functor.Contravariant

import Development.Debug.Adapter
import Colog.Core as Logger
import qualified Development.Debug.Adapter.Output as Output

import GHC.Utils.Logger (defaultLogActionWithHandles)
import GHC.Debugger.Utils (forwardHandleToLogger)
import qualified GHC.Debugger.Monad as Debugger
import GHC.Debugger.Interface.Messages hiding (Command, Response)

import DAP
import Development.Debug.Adapter.Handles
import Development.Debug.Session.Setup
import GHC.Debugger.Debuggee as Debugger
import Development.Debug.Adapter.DAPDebuggee
import GHC.Debugger.Monad
import GHC.Debugger.Data.Supervisor
import GHC.Debugger.Backend

--------------------------------------------------------------------------------
-- * Client
--------------------------------------------------------------------------------

-- | Client arguments are custom for launch
data LaunchArgs
  = LaunchArgs
  { __sessionId :: Maybe String
    -- ^ SessionID, set by VSCode client
  , projectRoot :: Maybe FilePath
    -- ^ Absolute path to the project root
  , entryFile :: Maybe FilePath
    -- ^ The file with the entry point e.g. @app/Main.hs@
  , entryPoint :: Maybe String
    -- ^ Either @main@ or a function name
  , entryArgs :: Maybe [String]
    -- ^ The arguments to either set as environment arguments when @entryPoint = "main"@
    -- or function arguments otherwise.
  , extraGhcArgs :: Maybe [String]
    -- ^ Additional arguments to pass to the GHC invocation inferred by hie-bios for this project
  , cradleFile :: Maybe FilePath
    -- ^ specify cradle file rather than let it be inferred from @entryFile@, relative to @projectRoot@.
  , externalInterpreterArgs :: Maybe [String]
    -- ^ Extra arguments to append to the external interpreter invocation. No
    -- effect when using the internal interpreter.
  } deriving stock (Show, Eq, Generic)
    deriving anyclass FromJSON

--------------------------------------------------------------------------------
-- * Launch Debugger
--------------------------------------------------------------------------------

data DAPServerConf = DAPServerConf
  { hdbProgram :: FilePath
    -- ^ invoked with `external-interpreter` to serve as the external interpreter
  , getDebugRunner :: DebugRunnerProvider ()
  , dapServerConfig :: ServerConfig
  }

data InterpreterChoice = InterpreterChoice { runInTerminal :: Bool, internal :: Bool }


-- | Initialize debugger
--
-- Returns @()@ if successful, throws @InitFailed@ otherwise
initDebugger :: LogAction IO (T.Text,DAPSessionLog) -> Supervisor -> DAPServerConf -> InterpreterChoice
             -> LaunchArgs -> DebugAdaptor ()
initDebugger l0 mainScope servConf interpChoice
               LaunchArgs{ __sessionId
                         , projectRoot = givenRoot
                         , entryFile = entryFileMaybe
                         , entryPoint = fromMaybe "main" -> entryPoint
                         , entryArgs  = fromMaybe [] -> entryArgs
                         , extraGhcArgs = fromMaybe [] -> extraGhcArgs
                         , cradleFile
                         , externalInterpreterArgs = fromMaybe [] -> externalInterpreterArgs
                         } = do
  syncRequests  <- liftIO newEmptyMVar
  syncResponses <- liftIO newEmptyMVar

  entryFile <- case entryFileMaybe of
    Nothing -> throwError ("Missing \"entryFile\" key in debugger configuration", Nothing)
    Just ef -> pure ef

  absGivenRoot <- liftIO $ maybe getCurrentDirectory makeAbsolute givenRoot
  projectRoot <- liftIO $ mkAbsolute <$> canonicalizePath absGivenRoot
  let clientRoot = mkAbsolute absGivenRoot
      moveRoot old new file = new /> makeRelative (unAbs old) (unAbs file)
      fromClient file = moveRoot clientRoot projectRoot (clientRoot /> file)
      toClient file
        | null (unAbs file) = file -- no location
        | otherwise = moveRoot projectRoot clientRoot file
      absEntryFile = fromClient entryFile

  sessionId <- liftIO $ maybe (T.show <$> UUID.nextRandom) (pure . T.pack) __sessionId
  let l = contramap (sessionId,) l0

  -- Create a pipe to which messages to send to the DAP console are written and read.
  -- todo: This could just be a Haskell channel now...
  (readDAPOutput, writeDAPOutput) <- liftIO P.createPipe
  liftIO $ do
    hSetBuffering readDAPOutput LineBuffering
    hSetBuffering writeDAPOutput NoBuffering
    -- GHC output uses utf8
    hSetEncoding readDAPOutput utf8
    hSetEncoding writeDAPOutput utf8
    setLocaleEncoding utf8

  dapLogger <- liftIO $ handleLogger writeDAPOutput

  let hieBiosLogger = contramap DAPSessionSetupLog l <> logHieBiosToDAP

      logHieBiosToDAP = LogAction $ \case
        WithSeverity msg sev
          | sev >= Info -> dapLogger <& renderSessionSetupLog msg
          | otherwise -> mempty

  let debugRunnerConf = DebugRunnerConf (unAbs projectRoot) (unAbs absEntryFile) extraGhcArgs (unAbs . fromClient <$> cradleFile)

  liftIO (getDebugRunner servConf hieBiosLogger debugRunnerConf) >>= \case
    Left e              -> throwError (ErrorMessage (T.pack e), Nothing)
    Right (ghcInvocation, debugRunner) -> do

      let
        nextFreshId = 0
        breakpointMap = mempty
        stackFrameMap = mempty
        variablesMap  = mempty

      dbgLog <- liftIO $ createDebuggerLogger l dapLogger writeDAPOutput

      dapd <- initDAPDebuggee l (hdbProgram servConf) interpChoice externalInterpreterArgs

      let
        defaultRunConf = Debugger.RunDebuggerSettings
          { supportsANSIStyling = True     -- TODO: Initialize Request sends supportsANSIStyling; this is False for nvim-dap
          , supportsANSIHyperlinks = False -- VSCode does not support this
          , interpreterSettings = dapdInterpreterSettings dapd
          }
        daState = DAS{entryFile=absEntryFile,waitForDebuggee = dapdWaitForDebuggee dapd,..}
        ld = contramap (ForwardingThreadLog . flip WithSeverity Debug) l
        thrds = [ \withAdaptor -> do
            -- The info here is already taken into account in debugRunner.
            let GhcInvocation libdir units args = ghcInvocation
            withAdaptor $
              Output.console $ T.pack $ unlines $
                [ "libdir: " <> libdir
                , "units: " <> unwords units
                , "args: " <> unwords args
                ]
            debuggerThread dbgLog debugRunner defaultRunConf syncRequests syncResponses
            , \withAdaptor -> forwardHandleToLogger ld readDAPOutput $
            LogAction (\msg -> withAdaptor (Output.neutral msg))
            ]
            ++
            dapdThreads dapd
      registerNewDebugSession sessionId daState $ (:[]) $ destroyDebugSessionOnException l $ \withAdaptor -> do
        registerForShutdown mainScope $ do
          withSupervisor Nothing $ \sessionScope -> do
            mapM_ (spawn sessionScope Propagate) $ map ($ withAdaptor) thrds
            awaitAll sessionScope Nothing
      dapdAfterRegister dapd

destroyDebugSessionOnException :: LogAction IO DAPSessionLog
  -> ((Adaptor a r () -> IO ()) -> IO ())
  -> (Adaptor a r () -> IO ())
  -> IO ()
destroyDebugSessionOnException l k withAdaptor = do
  k withAdaptor
    `catchNoPropagate` \ x@(ExceptionWithContext _ctx e) -> do
      l <& DAPDebuggerLog (DebuggerSessionLog Debug $ (T.pack $ displayExceptionWithInfo (toException x)))
      case fromException e of
        -- TODO: would be better if destroyDebugSession from dap sent a custom exception, so we are sure we don't have to propagate it to the other threads.
        Just ThreadKilled -> return ()
        _ -> do
          withAdaptor $ do
            sendTerminatedEvent (TerminatedEvent False)
            -- Without forkIO we might kill ourselves first and not kill anything else.
            void $ liftBaseDiscard forkIO $
              safeDestroyDebugSession

initDAPDebuggee
  :: LogAction IO DAPSessionLog
  -> FilePath
  -> InterpreterChoice
  -> [String]
  -> DebugAdaptor DAPDebuggee
initDAPDebuggee l _ InterpreterChoice{runInTerminal = False, internal = True} _
  = internalNoInTerminalDAPD l
initDAPDebuggee l hdbProg InterpreterChoice{runInTerminal = False, internal = False} extraInterpArgs
  = externalNoInTerminalDAPD l hdbProg extraInterpArgs
initDAPDebuggee l hdbProg InterpreterChoice{internal = False, runInTerminal = True} extraInterpArgs
  = externalInTerminalDAPD l hdbProg extraInterpArgs
initDAPDebuggee l hdbProg InterpreterChoice{runInTerminal = True, internal = True} _
  = internalInTerminalDAPD l hdbProg

--------------------------------------------------------------------------------
-- * Logging
--------------------------------------------------------------------------------
{-
Note [Debugger, debuggee, and DAP logs]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Specification for the logger given to `Debugger`:

1. All -v3 DebuggerLog and GHCLog messages go to the normal stdout/stderr (this shows up in
  the OUTPUT console in VSCode, without having to send special messages)

2. All -v1 DebuggerLog, GHCLog, and all LogDebuggeeOut and LogDebuggeeErr output
  goes to the DAP console (this is DEBUG CONSOLE in VSCode)

3. All LogDebuggeeOut and LogDebuggeeErr output are forwarded to the proxy if
  the proxy is enabled.
-}

-- See Note [Debugger, debuggee, and DAP logs]
createDebuggerLogger
  :: LogAction IO DAPSessionLog
  -> LogAction IO T.Text -- ^ Logger that writes to to DAP output
  -> Handle              -- ^ Handle to DAP output
  -> IO (LogAction IO Debugger.DebuggerLog)
createDebuggerLogger l dapLogger writeDAPOutput = do
  return $
    -- (1) (all output is logged to normal logger)
    contramap DAPDebuggerLog l <>
    -- (2) and (3) (log relevant output to DAP handle)
      LogAction (\case
        Debugger.DebuggerLog sev msg ->
          when (sev >= Info) $
            dapLogger <& T.pack (show msg)
        Debugger.GHCLog logflags msg_class srcSpan msg ->
          defaultLogActionWithHandles writeDAPOutput writeDAPOutput logflags msg_class srcSpan msg
        -- don't log other messages, already logged to (1)
        Debugger.DebuggerSessionLog{} -> pure ()
        )
