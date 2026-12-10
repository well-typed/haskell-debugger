{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
module GHC.Debugger.Script.Monad where

import Prelude hiding (break, print)
import GHC.Debugger.Interface.Messages
import qualified Data.Text as T
import Control.Monad.IO.Class
import Control.Monad.Reader

import GHC.Debugger.Interface.Messages as D
import Data.Text
import Control.Exception
import Data.IORef
import Control.Monad
import Control.Monad.Catch as MC
import GHC.Generics
import Data.Binary
import qualified Data.ByteString.Lazy as BS

--------------------------------------------------------------------------------

newtype Script a = Script {unScript :: ScriptEvalEnv -> IO a}
  deriving (Functor, Applicative, Monad, MonadIO, MonadFail, MonadThrow, MonadCatch, MonadMask, MonadReader ScriptEvalEnv)
    via ReaderT ScriptEvalEnv IO

runScript :: ScriptEvalEnv -> Script a -> IO a
runScript e (Script m) = m e

--------------------------------------------------------------------------------

data ScriptMsg = ErrorMessage ErrorMessage | Stdout Text | ScriptDebug Text
  deriving (Show, Generic, Binary)

type ErrorMessage = Text

data LocalState
  = CurrentlyStopped
    { _break :: Break
    , frameIx  :: Int
    }
  | NotStopped

data DebugExecutionArgs = DebugExecutionArgs
  { entryPoint :: EntryPoint
  , entryFile  :: AbsFilePath
  , runArgs    :: [String]
  , projectRoot :: AbsFilePath
  } deriving (Generic,Binary)

data ScriptEvalEnv = SEE
  { dbgBackend         :: DbgBackend
  , _output            :: ScriptMsg -> IO ()
  , currentStop        :: IORef LocalState
  , debugExecutionArgs :: DebugExecutionArgs
  , loadModule         :: FilePath -> IO (Maybe String)
    -- ^ Returns the error, if any.
  }

--------------------------------------------------------------------------------

type InitScriptEvalEnv = ((BS.ByteString -> IO (), IO BS.ByteString),(BS.ByteString -> IO ()),BS.ByteString,BS.ByteString -> IO BS.ByteString)

mkInitScriptEvalEnv :: DbgBackend -> (ScriptMsg -> IO ()) -> DebugExecutionArgs -> (FilePath -> IO (Maybe String)) -> InitScriptEvalEnv
mkInitScriptEvalEnv DbgBackend{..} outpt args loadMod = ((syncRequests . decode , fmap encode syncResponses), outpt . decode, encode args, fmap encode . loadMod . decode)

initScriptEvalEnv :: InitScriptEvalEnv -> IO ScriptEvalEnv
initScriptEvalEnv ((sendCmd,recvReq),outpt,dbgExecArgs,loadMod) = do
  currentStop <- newIORef NotStopped
  let _output = outpt . encode
  let debugExecutionArgs = decode dbgExecArgs
  let syncRequests = sendCmd . encode
  let syncResponses = decode <$> recvReq
  let loadModule = fmap decode . loadMod . encode
  let dbgBackend = DbgBackend{..}
  pure SEE{..}

--------------------------------------------------------------------------------

handleEvalResult :: EvalResult -> Script EvalResult
handleEvalResult res = do
  setCurrentState $ case res of
    EvalStopped b -> CurrentlyStopped{ _break = b, frameIx = 0 }
    _ -> NotStopped
  throwIfAborted res

throwIfAborted :: EvalResult -> Script EvalResult
throwIfAborted = \case
  EvalAbortedWith s -> liftIO $ throwIO $ DebuggeeEvalAborted s
  res -> pure res

setCurrentState :: LocalState -> Script ()
setCurrentState s = liftIO . flip writeIORef s =<< asks currentStop

getCurrentState :: Script LocalState
getCurrentState = liftIO . readIORef =<< asks currentStop

output :: ScriptMsg -> Script ()
output msg = do
  l <- asks _output
  liftIO $ l msg

reportError :: ErrorMessage -> Script ()
reportError = output . ErrorMessage

-- | Synchronously send a command to the debugger and await a response
sendSync :: D.Command -> Script Response
sendSync cmd = do
  SEE{dbgBackend = DbgBackend{..}} <- ask
  liftIO $ syncRequests cmd
  liftIO syncResponses >>= handleErrors

-- | Sends a command to the debugger, then runs the given action, and only after
-- running the action it waits for the result of the debugger
sendInterleaved :: D.Command -> Script () -> Script Response
sendInterleaved cmd action = do
  SEE{dbgBackend = DbgBackend{..}} <- ask
  liftIO $ syncRequests cmd
  () <- action
  liftIO syncResponses >>= handleErrors

handleErrors :: Response -> Script Response
handleErrors (NonFatalError e) =
  liftIO $ throw (NonFatalDebuggerError e)
handleErrors (Aborted e) =
  liftIO $ throw (AbortedDebugSession (T.pack e))
handleErrors r = return r

getCurrentStackPos :: Script (RemoteThreadId,Int)
getCurrentStackPos = maybe (liftIO $ throwIO NotStoppedError) pure =<< getCurrentStackPos'
getCurrentStackPos' :: Script (Maybe (RemoteThreadId, Int))
getCurrentStackPos' = do
  getCurrentState >>= \case
    CurrentlyStopped{..} -> pure $ Just (_break.breakThread,frameIx)
    _ -> pure Nothing

setCurrentStackPos :: (RemoteThreadId, Int) -> Script ()
setCurrentStackPos (tId,frameIx) = do
  CurrentlyStopped{frameIx =_, _break = Break{..}} <- getCurrentState
  unless (breakThread == tId) $ do
    error $ "setCurrentStackPos: TBD breakThread /= tId"
  setCurrentState $ CurrentlyStopped{_break = Break {breakThread = tId, breakId},frameIx}

-------------------------------------------
-- Exceptions
-------------------------------------------

-- Note [Exceptions escaping REPL statements]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHCi renders an exception escaping a REPL statement with 'displayException'
-- and its context (see 'GHCi.Message.toSerializableException'). So debugger
-- errors display the message to show, without a backtrace into this module.
--
-- That's why `backtraceDesired = False` for these debugger exceptions.

data AbortedDebugSession = AbortedDebugSession T.Text
  deriving Show

instance Exception AbortedDebugSession where
  displayException (AbortedDebugSession s) = "Aborted: " ++ T.unpack s
  backtraceDesired _ = False

data NotStoppedError = NotStoppedError
  deriving Show

instance Exception NotStoppedError where
  displayException NotStoppedError = "Not stopped at a breakpoint"
  backtraceDesired _ = False

data NoSourceLocation = NoSourceLocation
  deriving Show

instance Exception NoSourceLocation where
  displayException NoSourceLocation = "No source location"
  backtraceDesired _ = False

data DebuggeeEvalAborted = DebuggeeEvalAborted String
  deriving Show

instance Exception DebuggeeEvalAborted where
  displayException (DebuggeeEvalAborted s) = "Aborted: " ++ s
  backtraceDesired _ = False

-- | The debugger failed to handle a request, but can handle further ones.
data NonFatalDebuggerError = NonFatalDebuggerError String
  deriving Show

instance Exception NonFatalDebuggerError where
  displayException (NonFatalDebuggerError s) = "Encountered error: " ++ s
  backtraceDesired _ = False

data LoadFailed = LoadFailed String
  deriving Show

instance Exception LoadFailed where
  displayException (LoadFailed s) = s
  backtraceDesired _ = False
