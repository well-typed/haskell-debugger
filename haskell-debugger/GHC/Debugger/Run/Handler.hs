{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns #-}

-- | Determine how the debugger handles a breakpoint being hit
module GHC.Debugger.Run.Handler
  ( handleExecResult
  ) where

import GHC.Utils.Outputable
import Control.Exception (fromException)
import Control.Monad.IO.Class
import Control.Monad.Reader
import Data.IORef
import System.Exit (ExitCode (..))

import GHC (
  ExecResult (..),
  SingleStep (..),
  )

import Colog.Core as Logger
import GHC.Runtime.Eval.Types

import GHC.Debugger.Interface.Messages
import GHC.Debugger.Monad
import GHC.Debugger.Run.Resume
import GHC.Debugger.Runtime.Thread.Resume

import qualified GHC.Debugger.Data.BreakpointMap as BM
import GHC.Debugger.Run.Eval
import GHC.Debugger.Stopped.Variables

--------------------------------------------------------------------------------

-- | Turn a GHC's 'ExecResult' into an 'EvalResult' response
handleExecResult :: GHC.ExecResult -> Debugger EvalResult
handleExecResult = \case
    ExecComplete {execResult} -> do
      case execResult of
        Left e -> return (EvalException (debuggeeException e))
        Right [] -> return (EvalCompleted (Value "" "" Nothing NoVariables)) -- Evaluation completed without binding any result.
        Right (n:_ns) -> idToVarInfo n >>= \case
          Just VarInfo{varValue, varType, varRef} -> do
            return (EvalCompleted (Value varValue varType Nothing varRef))
          Nothing     -> liftIO $ fail "doEval failed"
    br@ExecBreak {breakPointId = Nothing} -> do
      -- Stopped at an exception
      -- TODO: force the exception to display string with Backtrace?
      res   <- execBreakResume br
      pushResume res
      rt_id <- getResumeThreadId res
      return (EvalStopped Break{ breakId = Nothing
                               , breakThread = rt_id })
    br@ExecBreak {breakPointId = Just bid} -> do

      res <- execBreakResume br
      pushResume res
      rt_id <- getResumeThreadId res

      let performAction BreakpointStop = do
                return (EvalStopped Break{ breakId = Just bid
                                         , breakThread = rt_id })
          performAction (BreakpointLogAndResume logExpr) = do
            let evalFailedMsg e = text $ unlines ["Evaluation of log message expression failed with " ++ e
                  , "Expr: " ++ logExpr
                  , "Ignoring..."]
            doEval' logExpr evalFailedMsg rt_id $ \ _ _ -> resume rt_id

      bm <- liftIO . readIORef =<< asks activeBreakpoints
      case BM.lookup bid bm of
        -- When stepping (`GHC.resumeExec SingleStep` or similar), we will
        -- typically stop at locations not explicitly enabled by the user (i.e.
        -- not registered in `activeBreakpoints`).
        Nothing -> performAction BreakpointStop
        Just BreakpointInfo{bpInfoStatus = status, bpInfoAction = action} -> do
          case status of
           -- todo: BreakpointAfterCountCond is not handled yet.
            BreakpointAfterCountCond{} -> performAction action
            BreakpointWhenCond cond -> do
              let evalFailedMsg e = text $ "Evaluation of conditional breakpoint expression failed with " ++ e ++ "\nIgnoring..."

              doEval' cond evalFailedMsg rt_id $ \ resultVal resultType -> do
                if resultType == "Bool" then do
                  if resultVal == "True" then do
                    performAction action
                  else
                    resume rt_id
                else do
                  logSDoc Logger.Warning (evalFailedMsg "\"expression resultType is != Bool\"")
                  resume rt_id
            BreakpointDisabled -> resume rt_id
            -- The counting is handled by @GHC.setupBreakpoint@
            BreakpointAfterCount _ -> performAction action
            BreakpointEnabled -> performAction action
  where
    doEval' expr evalFailedMsg rt_id k = do
      doEval handleExecResult (Just (rt_id, 0)) expr >>= \case
        EvalStopped{} -> error "impossible for doEval"
        EvalCompleted Value{ val, type_ } ->
          k val type_
        EvalException e -> do
          logSDoc Logger.Warning (evalFailedMsg e.val)
          resume rt_id
        EvalAbortedWith e -> do
          logSDoc Logger.Warning (evalFailedMsg e)
          resume rt_id
    debuggeeException e = case fromException e of
      -- fromSerializableException does decode an ExitCode thrown on debuggee as an ExitCode exception.
      Just ExitSuccess     -> DebuggeeExit (show e) "ExitCode" 0
      Just (ExitFailure n) -> DebuggeeExit (show e) "ExitCode" n
      Nothing              -> DebuggeeException (show e) "SomeException"
    resume rt_id = popResume rt_id >>= resumeExec GHC.RunToCompletion Nothing >>= handleExecResult
