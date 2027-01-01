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
import           Network.Socket             (Family(AF_INET), SockAddr(SockAddrInet), SocketType(Stream), bind, close, defaultProtocol, socket, socketToHandle, tupleToHostAddress)
import           System.IO
import           System.IO.Unsafe (unsafePerformIO)
import           Control.Retry
import           Data.IORef
import System.Environment (lookupEnv)
import System.FilePath ((</>), (<.>))
import qualified System.Process as P
import System.Random (randomRIO)
----------------------------------------------------------------------------
import GHC.Debugger.Utils (silenceEOF)
import           Test.DAP.Messages
import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Concurrent.STM
import Control.Concurrent.Async
import Control.Monad.Reader
import Control.Monad
import Data.Aeson.Types
import Test.Tasty.HUnit (assertFailure, HUnitFailure (..))
import DAP.Server (readPayload)
import qualified Control.Monad.Catch
import Test.Utils (withHermeticDir)
import DAP.Types (OutputEvent (..), StoppedEvent (..))
import Test.DAP.Messages.Parser
import DAP.Log (LogAction(..))
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.IO.Error (ioeGetLocation)
import Data.List (isPrefixOf)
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
  , testDAPServerClientLog :: LogAction IO T.Text
    -- ^ Log for all the test clients of this server
  }

-- | Launch an @hdb server@ for tests on a free local port (see
--   'getAvailablePort') and capture stdout.
--   Prefer withTestDAPServer because it will terminate the process at the end.
startTestDAPServer :: FilePath -> [String] -> IO TestDAPServer
startTestDAPServer testDir flags = do
  testPort <- getAvailablePort
  let nameTemplate= testDir </> ("server_port_" ++ show testPort)
  let openHandle ext = do
        h <- openFile (nameTemplate <.> ext) WriteMode
        hSetBuffering h LineBuffering
        pure h
  hout <- openHandle "out"
  herr <- openHandle "err"
  (Just hin, Nothing, Nothing, p)
    <- P.createProcess (P.proc "hdb" $ ["server"] ++ flags ++ ["--port", show testPort])
        { P.cwd = Just testDir
        , P.std_out = P.UseHandle hout
        , P.std_err = P.UseHandle herr
        , P.std_in = P.CreatePipe
        }

  pid <- fromMaybe 0 <$> P.getPid p
  writeFile (nameTemplate <.> "pid") (show pid)

  -- Clients of one server can run in parallel and write to the same file.
  clientLogLock <- newMVar ()
  let clientLog = LogAction $ \msg -> withMVar clientLogLock $ \() ->
        T.appendFile (testDir </> "test_client" <.> "out") msg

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
    , testDAPServerClientLog = clientLog
    }

-- | Prefer this to startTestDAPServer
withTestDAPServer :: FilePath -> [String] -> (FilePath -> TestDAPServer -> IO a) -> IO a
withTestDAPServer dir flags check' = do
  keep_tmp_dirs <- maybe False read <$> lookupEnv "KEEP_TEMP_DIRS"
  withHermeticDir keep_tmp_dirs dir $ \test_dir ->
    bracket (startTestDAPServer test_dir flags)
      testDAPServerCleanup
      (check' test_dir)

-- | Choose a free port for a test @hdb server@.
--
-- The @dap@ library binds the server socket, so the server cannot simply bind
-- port 0 and report the port it got. We choose the port here, and the server
-- binds it some time later. So we do not ask the OS for a free port (bind port
-- 0, then close): before the server binds that port, the OS can give it to
-- another socket of the parallel tests, and the server then fails with
-- "bind: resource busy (Address already in use)".
--
-- Instead, the ports come from 'testPortRange', which is below the ephemeral port
-- ranges of Linux (32768-60999), macOS and Windows (49152-65535). The OS does
-- not give these ports to a bind of port 0 or to an outgoing connection, so
-- only explicit binds can take them. A process-wide counter makes sure that
-- two tests never get the same port. We still check each port with a bind, to
-- skip ports that other programs use.
getAvailablePort :: IO Int
getAvailablePort = go (100 :: Int)
  where
    go 0 = fail "getAvailablePort: found no free port in testPortRange"
    go attempts = do
      port <- atomicModifyIORef' nextTestPort $ \p -> (wrapTestPort (p + 1), p)
      free <- isPortFree port
      if free then pure port else go (attempts - 1)

-- | Ports for test servers. See 'getAvailablePort'.
testPortRange :: (Int, Int)
testPortRange = (20000, 32767)

wrapTestPort :: Int -> Int
wrapTestPort p = lo + (p - lo) `mod` (hi - lo + 1)
  where (lo, hi) = testPortRange

-- | The next port that 'getAvailablePort' tries. It starts at a random place in
-- 'testPortRange', so that two test runs at the same time are not likely to
-- try the same ports.
nextTestPort :: IORef Int
nextTestPort = unsafePerformIO $ newIORef =<< randomRIO testPortRange
{-# NOINLINE nextTestPort #-}

-- | Check that we can bind the port on all IPv4 addresses. We do not set
-- @SO_REUSEADDR@ (the server does), so this check fails in more cases than the
-- bind of the server: a port that passes it is also free for the server.
isPortFree :: Int -> IO Bool
isPortFree port =
  bracket (socket AF_INET Stream defaultProtocol) close $ \sock -> do
    r <- try $ bind sock (SockAddrInet (fromIntegral port) (tupleToHostAddress (0, 0, 0, 0)))
    pure $ case r of
      Left (_ :: IOException) -> False
      Right () -> True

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

--- | Connect a test client to a running 'TestDAPServer', with retry semantics
--- and server log flushing on failure.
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
        let logger = testDAPServerClientLog server
        -- The drainer thread can correctly return early if the connection is
        -- closed.
        --
        -- `continue` could still be working on what we drained so far, or
        -- whatever else, so we don't want to kill it yet.
        withAsync (runTestDAP (handleServerTestDAP logger) ctx) $ \ drainer -> do
          link drainer
          runTestDAP continue ctx

-- | Spawns a new mock client that connects to the mock server.
withNewClient :: forall a. Int -- ^ Port
              -> (Handle -> IO a)
              -> IO a
withNewClient port continue = do
  recovering (constantDelay 50000 <> limitRetries 50) retry_handlers $ \_ ->
    runTCPClient "127.0.0.1" (show port) $ \sock -> do
      h <- socketToHandle sock ReadWriteMode
      hSetNewlineMode h NewlineMode { inputNL = CRLF, outputNL = CRLF }
      continue h `finally` hClose h
  where
    retry_handlers =
      skipAsyncExceptions ++
      [const $ Control.Monad.Catch.Handler $ \ (e :: IOException) -> return $ "Network.Socket.connect" `isPrefixOf` ioeGetLocation e ]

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
