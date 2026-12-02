{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE MultiWayIf #-}
module Test.DAP.Init where

----------------------------------------------------------------------------
import Data.Maybe
import           Control.Exception hiding (handle)
import           Network.Run.TCP
import           Network.Socket             (socketToHandle)
import           System.IO
import           Control.Concurrent         (threadDelay)
import qualified Data.ByteString.Char8      as BS8
import           Data.IORef
import System.Environment (lookupEnv)
import System.FilePath ((</>), (<.>))
import qualified System.Process as P
----------------------------------------------------------------------------
import GHC.Debugger.Utils (silenceEOF)
import           Test.DAP.Messages
import Control.Concurrent.STM
import Control.Concurrent.Async
import Control.Monad.Reader
import Control.Monad
import Data.Aeson.Types
import Test.Tasty.HUnit (assertFailure, HUnitFailure (..))
import DAP.Server (readPayload)
import Test.Utils (withHermeticDir)
import DAP.Types (OutputEvent (..), StoppedEvent (..))
import Test.DAP.Messages.Parser
import DAP.Log (LogAction(..))
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Control.Exception.Annotation
import Control.Exception.Context

--------------------------------------------------------------------------------
-- * Launch the DAP server process (what we're testing)
--------------------------------------------------------------------------------

data TestDAPServer = TestDAPServer
  { testDAPServerPort :: Int
  , testDAPServerCleanup :: IO ()
  , testDAPServerOutput :: String
  , testDAPServerTestDir :: FilePath
  , testDAPServerPaths :: (String,String)
  }

-- | Launch an @hdb server@ for tests and capture stdout. The server binds
--   port 0, so the OS chooses a free port, and we read that port from the
--   server output (see 'waitForServerPort').
--   Prefer withTestDAPServer because it will terminate the process at the end.
startTestDAPServer :: FilePath -> [String] -> IO TestDAPServer
startTestDAPServer testDir flags = do
  let nameTemplate = testDir </> "server"
  let openHandle ext = do
        h <- openFile (nameTemplate <.> ext) WriteMode
        hSetBuffering h LineBuffering
        pure h
  hout <- openHandle "out"
  herr <- openHandle "err"
  (Just hin, Nothing, Nothing, p)
    <- P.createProcess (P.proc "hdb" $ ["server"] ++ flags ++ ["--port", "0"])
        { P.cwd = Just testDir
        , P.std_out = P.UseHandle hout
        , P.std_err = P.UseHandle herr
        , P.std_in = P.CreatePipe
        }

  pid <- fromMaybe 0 <$> P.getPid p
  writeFile (nameTemplate <.> "pid") (show pid)

  testPort <- waitForServerPort p (nameTemplate <.> "out", nameTemplate <.> "err")
    `onException` P.cleanupProcess (Just hin, Just hout, Just herr, p)

  let flushServerOutput = unlines
        [ ""
        , "--- SERVER OUTPUT ---"
        , "See: " ++ testDir
        , "Might need: KEEP_TEMP_DIRS=True"
        , "---------------------"
        ]

  pure TestDAPServer
    { testDAPServerPort = testPort
    , testDAPServerOutput = flushServerOutput
    , testDAPServerCleanup = do
        P.cleanupProcess (Just hin, Just hout, Just herr, p)
    , testDAPServerPaths = (nameTemplate <.> "out", nameTemplate <.> "err")
    , testDAPServerTestDir = testDir
    }

-- | Prefer this to startTestDAPServer
withTestDAPServer :: FilePath -> [String] -> (FilePath -> TestDAPServer -> IO a) -> IO a
withTestDAPServer dir flags check' = do
  keep_tmp_dirs <- maybe False read <$> lookupEnv "KEEP_TEMP_DIRS"
  withHermeticDir keep_tmp_dirs dir $ \test_dir ->
    bracket (startTestDAPServer test_dir flags)
      testDAPServerCleanup
      (check' test_dir)

-- | Wait until the server prints the port it listens on, and return the port.
--   @hdb server@ prints the line after its socket listens (see @hdb/Main.hs@),
--   so a client can connect at once. Fail if the server exits first, or if it
--   does not print the line in 30 seconds.
waitForServerPort :: P.ProcessHandle -> (FilePath, FilePath) -> IO Int
waitForServerPort p (outFile, errFile) = go (600 :: Int)
  where
    seeFiles = " See " ++ outFile ++ " and " ++ errFile
    go 0 = assertFailure $
      "hdb server did not print its port in 30 seconds." ++ seeFiles
    go n = do
      out <- BS8.readFile outFile
      -- Drop the last line if it has no newline yet: the server may still be
      -- writing it, and half a port number is a wrong port number.
      let completeLines = BS8.lines (BS8.dropWhileEnd (/= '\n') out)
      case mapMaybe parsePort completeLines of
        port : _ -> pure port
        [] -> P.getProcessExitCode p >>= \case
          Just code -> assertFailure $
            "hdb server exited (" ++ show code ++ ") before it printed its port." ++ seeFiles
          Nothing -> threadDelay 50_000 >> go (n - 1)

    parsePort line = do
      rest <- BS8.stripPrefix "DAP server listening on port " line
      fst <$> BS8.readInt rest

--------------------------------------------------------------------------------
-- * Launch the client connecting to the server (the test driver)
--------------------------------------------------------------------------------

-- | Like 'withTestDAPServerClientWith' but default:
--  - @RunInTerminal = False@
--  - @clientHandleNoSuccess = \_ _ -> pure Nothing@ (by default, success: false FAILS test)
withTestDAPServerClient :: TestDAPServer -> TestDAP a -> IO a
withTestDAPServerClient = withTestDAPServerClientWith False (\_ _ -> pure Nothing)

data ServerMessages = ServerMessages { server_output :: String, server_err :: String }
  deriving Show
instance ExceptionAnnotation ServerMessages where
  displayExceptionAnnotation ServerMessages{..} =
    unlines $ [server_output, server_err]

--- | Connect a test client to a running 'TestDAPServer', with server log
--- flushing on failure.
withTestDAPServerClientWith :: Bool {-^ Announce support for runInTerminal? -} -> (String -> Value -> IO (Maybe Value))
                            -> TestDAPServer -> TestDAP a -> IO a
withTestDAPServerClientWith clientSupportsRunInTerminal clientHandleNoSuccess server continue = addServerOutput runClient
  where
    addServerOutput m = catchNoPropagate m $ (rethrowIO =<<) . annotate
    annotate = \case
      (ExceptionWithContext ctx e) -> do
        ann <- lookupEnv "PRINT_FULL_SERVER_OUTPUT" >>= \case
          Nothing -> do
            let server_output = testDAPServerOutput server
            let server_err = ""
            pure ServerMessages{..}
          Just{} -> do
            let (out,err) = testDAPServerPaths server
            let bracketWithPath path s =
                  concat ["--- ", path, " ---\n", s, "--- END ", path, " ---\n"]
            server_output <- (testDAPServerOutput server ++) . bracketWithPath out <$> readFile out
            server_err <- bracketWithPath err <$> readFile err
            pure ServerMessages{..}

        -- HUnitFailure is special cased by `testCase` which disregards the
        -- exception context, so we embed the output in the message.
        let e' | Just (HUnitFailure srcpos msg) <- fromException e
              = toException $ HUnitFailure srcpos (msg ++ "\n" ++ displayExceptionAnnotation ann)
               | otherwise
              = e
        pure $ ExceptionWithContext (addExceptionAnnotation ann ctx) e'

    runClient = do
      withNewClient (testDAPServerPort server) $ \clientHandle -> do
        clientCurrentActiveThread  <- newIORef 0
        clientNextSeqRef           <- newIORef 1
        clientReverseRequests      <- newTChanIO
        clientResponses            <- newTChanIO
        clientEvents               <- newTChanIO
        clientFullOutput           <- newTVarIO []
        clientConnectionClosed     <- newTVarIO False
        let ctx = TestDAPClientContext{..}
        let logger = LogAction $ T.appendFile (testDAPServerTestDir server </> "test_client" <.> "out")
        -- The drainer thread can correctly return early if the connection is
        -- closed.
        --
        -- `continue` could still be working on what we drained so far, or
        -- whatever else, so we don't want to kill it yet.
        withAsync (runTestDAP (handleServerTestDAP logger) ctx) $ \ drainer -> do
          link drainer
          runTestDAP continue ctx

-- | Spawns a new mock client that connects to the mock server.
--   No retry is needed: the server listens before it prints its port (see
--   'waitForServerPort').
withNewClient :: Int -- ^ Port
              -> (Handle -> IO a)
              -> IO a
withNewClient port continue =
  runTCPClient "127.0.0.1" (show port) $ \sock -> do
    h <- socketToHandle sock ReadWriteMode
    hSetNewlineMode h NewlineMode { inputNL = CRLF, outputNL = CRLF }
    continue h `finally` hClose h

--------------------------------------------------------------------------------
-- ** Handle server responses, events, and reverse requests
--------------------------------------------------------------------------------

-- | Forever: read messages from handle and write them either to clientNonEvents or clientEvents
handleServerTestDAP :: LogAction IO T.Text -> TestDAP ()
handleServerTestDAP l = do
  TestDAPClientContext{..} <- ask
  -- we do not set clientConnectionClosed to True on an exception so we don't
  -- create a race between reporting the exception originated here and the one
  -- the TChan consumers might throw when the connections closes.
  -- The actual Handle is closed upstream.
  (>> liftIO (atomically $ writeTVar clientConnectionClosed True)) $
      silenceEOFTextDAP l clientHandle $ forever $ do
    payload <- nextPayload
    liftIO $ case parseMaybe parseType payload of
      Just "event"    -> do
        atomically $ writeTChan clientEvents payload
        if | Success (Event _ (Just txt))
                     <- fromJSON @(Event OutputEvent) payload
           -> atomically $ modifyTVar' clientFullOutput (outputEventOutput txt:)
           | Success (Event _ (Just StoppedEvent{..}))
                     <- fromJSON @(Event StoppedEvent) payload
           -> writeIORef clientCurrentActiveThread (fromMaybe 0 stoppedEventThreadId)
           | otherwise
           -> pure ()
      Just "response" ->
        -- Fail immediately if the server reports failure, even if the test
        -- is blocked waiting for some other specific message --
        -- unless the test has opted into handling failed responses itself.
        case parseMaybe parseSuccess payload of
          Just errMsg -> clientHandleNoSuccess errMsg payload >>= \case
            Just v    -> atomically $ writeTChan clientResponses v
            Nothing   -> assertFailure errMsg
          Nothing     -> atomically $ writeTChan clientResponses payload
      Just "request"  -> atomically $ do writeTChan clientReverseRequests payload
      Just ty      -> assertFailure $ "handleServerTestDAP: Unsupported message type: " ++ show ty
      Nothing      -> assertFailure $ "Received message without type: " ++ show payload
  where
    nextPayload = do
      TestDAPClientContext{clientHandle = h} <- ask
      payload <- liftIO $ readPayload h
      case payload of
        Left e -> fail e
        Right actual -> pure actual

    parseType = withObject "message" $ \o -> do
      typ <- o .: "type"
      pure ((typ :: String))

    -- Returns an error message when success is False, Nothing when success is True.
    parseSuccess = withObject "response" $ \o -> do
      success <- o .: "success"
      if success
        then fail "success"
        else do
          msg <- o .:? "message" .!= "DAP response had success: false (no message)"
          pure (msg :: String)

silenceEOFTextDAP :: LogAction IO T.Text -> Handle -> TestDAP () -> TestDAP ()
silenceEOFTextDAP l h m = TestDAP $ \ r -> silenceEOF l h $ runTestDAP m r
