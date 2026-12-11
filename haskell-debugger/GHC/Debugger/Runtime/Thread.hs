{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns #-}
-- |
-- TODO
-- - [] Consider caching once and forall the expressions we dynamically compile and load in this module.
module GHC.Debugger.Runtime.Thread
  (
    getRemoteThreadIdFromRemoteContext
  , getRemoteThreadId
  , listAllLiveRemoteThreads

  -- * Re-exports
  , ThreadInfo(..)
  ) where

import Control.Concurrent
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Reader
import Data.IORef

#ifdef GHC_HAS_MULTITHREADED_DBG
#else
import GHC.Runtime.Heap.Inspect
import GHCi.Message
#endif

#if MIN_VERSION_ghc(10,1,0)
import GHC.Builtin.WiredIn.Types
#else
import GHC.Builtin.Types
#endif
import GHC.Utils.Outputable

import GHCi.RemoteTypes

import Colog.Core as Logger
import GHC.Debugger.Monad
import GHC.Debugger.Interface.Messages
import GHC.Debugger.Runtime.Term.Parser
import GHC.Debugger.Data.ThreadMap

import GHC.Debugger.Runtime.Interpreter.Types
import qualified GHC.Debugger.Runtime.Eval.RemoteExpr as Remote
import qualified GHC.Debugger.Runtime.Eval.RemoteExpr.Builtin as Remote

import qualified GHC.Debugger.Runtime.Interpreter as Debuggee

#ifdef GHC_HAS_MULTITHREADED_DBG
-- Shim to keep rest of codebase as is despite resumeContext now being just ForeignRef ThreadId
getRemoteThreadIdFromRemoteContext :: ForeignRef ThreadId -> Debugger RemoteThreadId
getRemoteThreadIdFromRemoteContext = getRemoteThreadId
#else
-- | Get a 'RemoteThreadId' from a remote 'ResumeContext' gotten from an 'ExecBreak'
-- (in 10.2 'ResumeContext' is gone, now it's just the 'ThreadId')
getRemoteThreadIdFromRemoteContext :: ForeignRef (ResumeContext [HValueRef]) -> Debugger RemoteThreadId
getRemoteThreadIdFromRemoteContext fctxt = do
  -- Get the ResumeContext term and fetch the resumeContextThreadId field
  parsed_threadid <- obtainParsedTerm "RemoteContext's ThreadId" 2 True anyTy (castForeignRef fctxt)
                        (subtermWith 2{-RemoteContext's ThreadId-} anyTerm)
  case parsed_threadid of
    Left errs -> do
      logSDoc Logger.Error (vcat (map (text . getTermErrorMessage) errs))
      liftIO $ fail "Failed to parse remote ResumeContext's thread id"
    Right Term{val=threadIdVal} -> do
      getRemoteThreadId (castForeignRef threadIdVal)
    _ -> liftIO $ fail "Expected threadIdTerm to be a Term!"
#endif

-- | Call 'listThreads' on the (possibly) remote debuggee process to get the
-- list of threads running on the debuggee. The interpreter leaves out the
-- finished and dead threads.
-- This may include the debugger threads if using the internal interpreter.
--
-- The 'threadMap' is then trimmed to the live threads, so that threads which
-- died after an earlier call are not kept alive by it. Evaluations in the
-- interpreter run in new threads, so otherwise the list of threads, and the
-- cost of this function, grow with every step (#305).
listAllLiveRemoteThreads :: Debugger [(RemoteThreadId, ThreadInfo ForeignRef)]
listAllLiveRemoteThreads = do
  threadInfos <- Debuggee.listThreads
  live <- forM threadInfos $ \ti -> do
    rti <- getRemoteThreadId ti.threadInfoRef
    pure (rti, ti)
  tmap_ref <- asks threadMap
  liftIO $ modifyIORef' tmap_ref $
    restrictThreadMap [ remoteThreadIntRef rti | (rti, _) <- live ]
  pure live

getRemoteThreadId :: ForeignRef ThreadId -> Debugger RemoteThreadId
getRemoteThreadId threadIdRef = do
  thread_id_fv <- expectRight =<< Remote.eval
    (Remote.fromThreadId (Remote.ref threadIdRef))

  parsed_int <-
    obtainParsedTerm "ThreadId's Int value" 2 True wordTy{-really, Word64, but we won't look at the type-} (castForeignRef thread_id_fv) intParser

  case parsed_int of
    Left errs -> do
      logSDoc Logger.Error (vcat (map (text . getTermErrorMessage) errs))
      liftIO $ fail "Failed to parse remote thread id on fromThreadId result!"
    Right tid_int -> do

      tmap_ref <- asks threadMap
      -- unconditionally write to the map the foreign ref (it should always
      -- refer to the same ThreadId as a possible existing entry)
      liftIO $ modifyIORef' tmap_ref $
        insertThreadMap tid_int threadIdRef

      return (RemoteThreadId tid_int)
