{-# LANGUAGE GADTs #-}
module GHC.Debugger.Backend where

import Colog.Core as Logger
import qualified GHC.Debugger as Debugger
import qualified GHC.Debugger.Monad as Debugger
import GHC.Debugger.Interface.Messages
import GHC
import GHC.Debugger.Debuggee as Debugger

import Control.Concurrent
import Control.Monad.IO.Class
import GHC.Conc
import GHC.Debugger.Utils (text)
import Control.Exception
import Control.Monad.Catch qualified as MC
import Data.Function


-- | A command paired with where to write its result
data Request where
  Request :: Command a -> MVar (Either DebuggerFailure a) -> Request

-- | The main debugger thread launches a GHC.Debugger session.
--
-- Then, forever:
--  1. Reads requests from the given 'MVar'
--  2. Executes the command with `execute`
--  3. Writes the result to the request's reply 'MVar'
--
-- Concurrently, it reads from the process's stderr forever and outputs it through OutputEvents.
--
debuggerThread :: LogAction IO Debugger.DebuggerLog
               -> Debugger.DebugRunner Ghc ()
               -> Debugger.RunDebuggerSettings -- ^ Settings for running the debugger
               -> MVar Request -- ^ Read requests
               -> IO ()
debuggerThread l debugRunner runConf requests = do
  liftIO $ do
    tid <- myThreadId
    labelThread tid "Main Debugger Thread (before runDebugger)"
  Debugger.runDebugger l debugRunner runConf $ do
    liftIO $ do
      tid <- myThreadId
      labelThread tid "Main Debugger Thread"
    let loop = do
          Request req reply <- takeMVar requests & liftIO
          -- TODO: remove once interpCmd stops calling `uninterruptibleMask`
          -- while waiting for a reply.
          resp <- Debugger.interruptible $ MC.try (Debugger.execute req)
          case resp of
            Right x -> do
              liftIO (putMVar reply (Right x))
              loop
            Left e | Just (Debugger.NonFatalException {Debugger.userMessage = userm,
                            Debugger.debugMessage = dbgm}) <- fromException e  -> do
              Debugger.logSDoc Logger.Error (text userm)
              Debugger.logSDoc Logger.Debug (text dbgm)
              liftIO $ putMVar reply (Left (NonFatalError userm))
              loop
            Left e ->
              -- don't loop in this case! just exit.
              liftIO $ putMVar reply (Left (Aborted ("Aborted debugger thread: " ++ displayExceptionWithInfo e)))
    loop

debuggerThreadBackend :: LogAction IO Debugger.DebuggerLog
               -> Debugger.DebugRunner Ghc ()
               -> Debugger.RunDebuggerSettings -- ^ Settings for running the debugger
               -> IO (DbgBackend,IO ())
debuggerThreadBackend l runner settings = do
  requests <- newEmptyMVar
  let backend = DbgBackend $ \cmd -> do
        reply <- newEmptyMVar
        putMVar requests (Request cmd reply)
        pure (takeMVar reply)
  pure (backend, debuggerThread l runner settings requests)
