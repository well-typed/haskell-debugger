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
#if MIN_VERSION_ghc(10,1,0)
import GHC.Debugger.Runtime.Thread.Resume (readResume)
#else
import GHC.Debugger.Runtime.Thread
#endif
import GHCi.RemoteTypes
import qualified GHC.Debugger.Runtime.Interpreter as Debuggee

-- | Retrieve structured exception information for the requested thread when
-- the debugger is currently stopped on an exception.
getExceptionInfo :: RemoteThreadId -> Debugger ExceptionInfo
getExceptionInfo req_tid = stoppedAt >>= \case
  Just r
    | Nothing <- GHC.resumeBreakpointId r ->
      Debuggee.collectExceptionInfo (castForeignRef (resumeApStack r))
  _ -> return defaultExceptionInfo
  where
    -- Where the requested thread is stopped, if it is.
    stoppedAt :: Debugger (Maybe Resume)
#if MIN_VERSION_ghc(10,1,0)
    stoppedAt = readResume req_tid
#else
    stoppedAt = GHC.getResumeContext >>= \case
      [] -> return Nothing
      r:_ -> do
        r_tid <- getRemoteThreadIdFromRemoteContext (GHC.resumeContext r)
        return $ if r_tid == req_tid then Just r else Nothing
#endif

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
