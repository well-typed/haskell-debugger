{-# LANGUAGE CPP, NamedFieldPuns, TupleSections, LambdaCase,
   DuplicateRecordFields, RecordWildCards, TupleSections, ViewPatterns,
   TypeApplications, ScopedTypeVariables, BangPatterns #-}


-- | Entry point to execute debugging commands
module GHC.Debugger
  (
    -- * Execute debugger commands
    execute

    -- * Re-export command types
  , module GHC.Debugger.Interface.Messages

  ) where

import qualified GHC.Debugger.Breakpoint as Break
import qualified GHC.Debugger.Run        as Run
import qualified GHC.Debugger.Stopped    as Stopped
import GHC.Debugger.Monad
import GHC.Debugger.Interface.Messages
import qualified GHC.Debugger.Monad.Load as Load

--------------------------------------------------------------------------------
-- * Executing commands
--------------------------------------------------------------------------------

-- | Execute the given debugger command in the current 'Debugger' session
execute :: Command -> Debugger Response
execute = \case

  ------------------------------------------------------------------------------
  -- GHC.Debugger.Breakpoint
  ------------------------------------------------------------------------------

  ClearFunctionBreakpoints -> DidClearBreakpoints <$
    Break.clearBreakpoints Nothing
  ClearModBreakpoints fp -> DidClearBreakpoints <$
    Break.clearBreakpoints (Just fp)
  SetBreakpoint brk BreakOpts{..} -> DidSetBreakpoint <$>
    Break.setBreakpoint brk
                  (Break.condBreakEnableStatus breakHitCount breakCondition)
                  (maybe BreakpointStop (BreakpointLogAndResume . Break.logMessageExpression) breakLogMessage)
  DelBreakpoint bp -> DidRemoveBreakpoint <$>
    Break.setBreakpoint bp BreakpointDisabled BreakpointStop
  GetBreakpointsAt bp -> DidGetBreakpoints <$>
    Break.getBreakpointsAt bp

  ------------------------------------------------------------------------------
  -- GHC.Debugger.Stopped
  ------------------------------------------------------------------------------

  GetThreads -> GotThreads <$>
    Stopped.getThreads -- should this really be in Stopped?
  GetStacktrace i -> GotStacktrace . Backtrace <$>
    Stopped.getStacktrace i
  GetScopes threadId frameIx -> GotScopes <$>
    Stopped.getScopes threadId frameIx
  GetVariables threadId frameIx varRef -> GotVariables <$>
    Stopped.getVariables threadId frameIx varRef
  GetExceptionInfo threadId -> GotExceptionInfo <$>
    Stopped.getExceptionInfo threadId

  GetGhcSessionInfo -> GotGhcSessionInfo <$> Load.getGhcSessionInfo
  ------------------------------------------------------------------------------
  -- GHC.Debugger.Run
  ------------------------------------------------------------------------------

  DoEval mfid exp_s -> DidEval <$>
    Run.doEvalCommand mfid exp_s

  -- TODO: We shouldn't block waiting for the result of these operations, because that means we can never resume/step two threads simultaneously.
  -- Recall we take things to evaluate from the message queue, but we execute them serially. Here we should do something like `forkIO $ reply`
  -- We need an async model that sets them off running and replies once the answer comes back
  -- We should just do this in the dap side thread which is running serially
  --
  -- Even more generally, I think when we read an handleExecResult we should
  -- probably clear the MVar as soon as possible so we can receive as many paused
  -- thread hits as possible and emit thread paused events.
  --
  -- Resuming invalidates the variable references handed out so far.
  DoResume tid step world -> DidResume <$> do
    clearTermKeys
    Run.doResume tid step world

  DebugExecution { entryPoint, entryFile, runArgs } -> DidExec <$> do
    clearTermKeys
    Run.debugExecution entryFile entryPoint runArgs

  -----------------------------------------------------------------------------
  -- GHC.Debugger.Monad
  -----------------------------------------------------------------------------

  -- TODO: will only work on a running debuggee once the GHC.Debugger.Run
  -- operations are made non-blocking. Until then, the only way to terminate a
  -- running debugee is to kill the main debugger thread.
  --
  -- This Command can already be used to fully terminate a stopped debuggee though.
  TerminateDebuggee -> DidTerminate <$> terminateDebuggee
