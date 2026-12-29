{-# LANGUAGE RecordWildCards, OverloadedRecordDot, DuplicateRecordFields #-}
module Development.Debug.Adapter.Evaluation where

import qualified Data.Text as T
import qualified Data.Map as M
import qualified Data.IntSet as IS
import qualified Data.IntMap as IM

import DAP

import GHC.Debugger.Interface.Messages
import Development.Debug.Adapter
import Development.Debug.Adapter.Interface
import qualified Development.Debug.Adapter.Output as Output

--------------------------------------------------------------------------------
-- * Executing debuggee
--------------------------------------------------------------------------------

-- | Start executing from entry point
--
-- TODO:
--  [ ] Consider using Output events for debuggee evaluation.
startExecution :: DebugAdaptor EvalResult
startExecution = do
  DAS{entryFile, entryPoint, entryArgs} <- getDebugSession
  let entry
        | entryPoint == "main" = MainEntry Nothing
        | otherwise            = FunctionEntry entryPoint
  DidExec er <- sendSync DebugExecution{entryPoint = entry, entryFile, runArgs = entryArgs}
  return er

--------------------------------------------------------------------------------
-- * Eval
--------------------------------------------------------------------------------

-- | Command for evaluation (includes evaluation-on-hover)
commandEvaluate :: DebugAdaptor ()
commandEvaluate = do
  EvaluateArguments {evaluateArgumentsFrameId=mdapFrameId, ..} <- getArguments
  sfMap <- stackFrameMap <$> getDebugSession

  frame <- case mdapFrameId of
    Nothing -> pure Nothing
    Just dapFrameId -> case IM.lookup dapFrameId sfMap of
      Just (StackFrameIx tid frameId) -> pure (Just (tid, frameId))
      Nothing -> sendError (ErrorMessage (T.pack $ "Could not find stack frame for id " ++ show dapFrameId)) Nothing

  DidEval er <- sendSync (DoEval frame (T.unpack evaluateArgumentsExpression))

  let simpleEvalResp res ty = EvaluateResponse
        { evaluateResponseResult             = res
        , evaluateResponseType               = ty
        , evaluateResponsePresentationHint   = Nothing
        , evaluateResponseVariablesReference = 0
        , evaluateResponseNamedVariables     = Nothing
        , evaluateResponseIndexedVariables   = Nothing
        , evaluateResponseMemoryReference    = Nothing
        }

  case er of
    EvalStopped{} -> error "impossible, execution is resumed automatically for 'DoEval'"
    EvalAbortedWith e ->
      -- Evaluation failed, we report it but don't terminate.
      sendEvaluateResponse (simpleEvalResp (T.pack e) (T.pack ""))
    EvalException e ->
      sendEvaluateResponse (simpleEvalResp (T.pack e.val) (T.pack e.type_))
    EvalCompleted v -> do
      varIx <- case v.structureRef of
        NoVariables     -> pure 0
        LocalVariables  -> error "Impossible! Eval result ref should always be NoVariables or SpecificVariable"
        ModuleVariables -> error "Impossible! Eval result ref should always be NoVariables or SpecificVariable"
        GlobalVariables -> error "Impossible! Eval result ref should always be NoVariables or SpecificVariable"
        SpecificVariable _ -> do
          varId <- getFreshId
          updateDebugSession $ \s ->
            s { variablesMap =
                  IM.insert varId
                    (VariablesIx (StackFrameIx (RemoteThreadId (-1)) (-1) {- shouldn't be a problem bc it's not Local/Module/Global vars -}) v.structureRef)
                    s.variablesMap
              }
          pure varId

      let orIfNoResult !x !y
            | Just IsStmt <- v.sourceKind = y
            | v.type_ == "()" = y
            | otherwise = x

      sendEvaluateResponse EvaluateResponse
        { evaluateResponseResult             = T.pack v.val `orIfNoResult` T.empty
        , evaluateResponseType               = T.pack v.type_ `orIfNoResult` T.empty
        , evaluateResponsePresentationHint   = Nothing
        , evaluateResponseVariablesReference = varIx `orIfNoResult` 0
        , evaluateResponseNamedVariables     = Nothing
        , evaluateResponseIndexedVariables   = Nothing
        , evaluateResponseMemoryReference    = Nothing
        }

--------------------------------------------------------------------------------
-- * Utils
--------------------------------------------------------------------------------

-- | Handle an EvalResult by sending a stopped or exited event.
--
-- In particular, the result of evaluation is ignored by this function.
-- The 'EvaluateRequest' handler inspects the EvalResult itself and reports on the result.
handleEvalResult :: Bool {-^ Whether we are "stepping" -} -> EvalResult -> DebugAdaptor ()
handleEvalResult stepping er = case er of
  EvalAbortedWith e -> do
    Output.console (T.pack e)
    sendTerminatedEvent defaultTerminatedEvent
    sendExitedEvent (ExitedEvent 43)
  EvalCompleted v -> do
    Output.console (T.pack $ "Evaluation returned: " ++ show v)
    sendTerminatedEvent defaultTerminatedEvent
    sendExitedEvent (ExitedEvent 0)
  EvalException DebuggeeExit{exitCode} -> do
    Output.console (T.pack $ "Evaluation exited with code " ++ show exitCode)
    sendTerminatedEvent defaultTerminatedEvent
    sendExitedEvent (ExitedEvent exitCode)
  EvalException e -> do
    Output.stderr (T.pack $ "Uncaught exception of type " ++ e.type_ ++ " was thrown!")
    Output.stderr (T.pack e.val)
    sendTerminatedEvent defaultTerminatedEvent
    sendExitedEvent (ExitedEvent 42)
  EvalStopped Break{breakId = Nothing, breakThread} ->
    sendStoppedEvent
      defaultStoppedEvent {
        stoppedEventAllThreadsStopped = False -- TODO: Allow configuring "YES"
      , stoppedEventReason = StoppedEventReasonException
      , stoppedEventHitBreakpointIds = []
      , stoppedEventThreadId = Just $ remoteThreadIntRef breakThread
      }
  EvalStopped Break{breakId = Just bid, breakThread} -> do
    DAS{breakpointMap} <- getDebugSession
    sendStoppedEvent
      defaultStoppedEvent {
        stoppedEventAllThreadsStopped = False -- TODO: Allow configuring "YES", as above.
         -- could be more precise here by saying "function breakpoint" rather than always "breakpoint"
      , stoppedEventReason
          = if stepping then StoppedEventReasonStep
                        else StoppedEventReasonBreakpoint
      , stoppedEventHitBreakpointIds
          = maybe [] IS.toList (M.lookup bid breakpointMap)
      , stoppedEventThreadId = Just $ remoteThreadIntRef breakThread
      }
