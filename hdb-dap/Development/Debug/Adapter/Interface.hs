{-# LANGUAGE LambdaCase, NamedFieldPuns #-}
module Development.Debug.Adapter.Interface where

import qualified Data.Text as T
import Control.Monad.IO.Class
import Data.Binary (Binary)

import DAP

import GHC.Debugger.Interface.Messages as D
import Development.Debug.Adapter
import qualified Development.Debug.Adapter.Output as Output

-- | Synchronously send a command to the debugger and await its result
sendSync :: Binary a => D.Command a -> DebugAdaptor a
sendSync cmd = sendInterleaved cmd (pure ())

-- | Sends a command to the debugger, then runs the given action, and only after running the action it waits for the result of the debugger
sendInterleaved :: Binary a => D.Command a -> DebugAdaptor () -> DebugAdaptor a
sendInterleaved cmd action = do
  DAS{dbgBackend = DbgBackend{sendCommand}} <- getDebugSession
  wait <- liftIO $ sendCommand cmd
  action
  liftIO wait >>= either handleFailure pure

handleFailure :: DebuggerFailure -> DebugAdaptor a
handleFailure (NonFatalError e) = do
  Output.console (T.pack e)
  -- reply still in this connection with "ErrorResponse" to pending request
  sendError (ErrorMessage (T.pack e)) Nothing
handleFailure (Aborted e) = do
  Output.console (T.pack e)
  sendTerminatedEvent (TerminatedEvent False)
  destroyDebugSession -- kill this debug session's threads
  -- reply still in this connection with "ErrorResponse" to pending request
  sendError (ErrorMessage (T.pack e)) Nothing
