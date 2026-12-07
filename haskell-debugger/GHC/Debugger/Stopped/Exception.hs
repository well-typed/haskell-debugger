{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultilineStrings #-}

-- | Helpers used when the debugger is stopped due to an exception.
-- These helpers execute code on the remote process which teach us information
-- about the exception we are stopped at.
module GHC.Debugger.Stopped.Exception
  ( getExceptionInfo
  , defaultExceptionInfo
  ) where

import GHC

import GHC.Debugger.Monad
import GHC.Debugger.Interface.Messages
  ( ExceptionInfo(..)
  , RemoteThreadId(..)
  )
import GHC.Debugger.Runtime.Thread
import GHCi.RemoteTypes
import qualified GHC.Debugger.Runtime.Interpreter as Debuggee

-- | Retrieve structured exception information for the requested thread when
-- the debugger is currently stopped on an exception.
getExceptionInfo :: RemoteThreadId -> Debugger ExceptionInfo
        -- The only context in which it is excusable to use getResumeContext with
        -- latest GHC because we haven't yet per-thread exception breakpoints upstream.
getExceptionInfo req_tid = GHC.getResumeContext >>= \case
  [] -> return defaultExceptionInfo
  r:_ -> do
    r_tid <- getRemoteThreadIdFromRemoteContext (GHC.resumeContext r)
    case (r_tid == req_tid, GHC.resumeBreakpointId r) of
      (True, Nothing) ->
        Debuggee.collectExceptionInfo (castForeignRef (resumeApStack r))
      _ -> return defaultExceptionInfo

-- | Placeholder exception info returned when the context could not be
-- inspected.
defaultExceptionInfo :: ExceptionInfo
defaultExceptionInfo = ExceptionInfo
  { exceptionInfoTypeName = "Exception"
  , exceptionInfoFullTypeName = "Exception"
  , exceptionInfoMessage = "Exception information not available"
  , exceptionInfoContext = Nothing
  , exceptionInfoSourceSpan = Nothing
  , exceptionInfoInner = []
  }
