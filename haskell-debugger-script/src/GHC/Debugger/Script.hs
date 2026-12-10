{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
module GHC.Debugger.Script
  ( module GHC.Debugger.Script
  , module GHC.Debugger.Script.REPL
  , module GHC.Debugger.Script.Monad
  , module GHC.Debugger.Interface.Messages
  , module Prelude
  , liftIO, MC.try, MC.catch
  )
  where

import Prelude hiding (break, print)
import GHC.Debugger.Interface.Messages
import qualified Data.Text as T
import Control.Monad.IO.Class
import Control.Monad.Reader

import Control.Exception
import System.IO (readFile')
import Data.Coerce
import Control.Monad
import qualified Data.List as List
import Control.Monad.Catch as MC

import GHC.Debugger.Script.REPL
import GHC.Debugger.Script.Monad

----------------------------------------------
-- API Types
----------------------------------------------

-- | Result of a stepping command, shown as the scopes where it stopped.
newtype Stepped = Stepped { stepped :: EvalResult }
  deriving Show

instance REPLShow Stepped where
  replShow (Stepped (EvalStopped b)) = do
    GotScopes scopes <- sendSync (GetScopes b.breakThread 0)
    (T.show scopes <>) <$> showExceptionStop b
  replShow (Stepped e) = replShow e

data StackFrame = StackFrame {tId :: RemoteThreadId, ix :: Int, frame :: DbgStackFrame }
  deriving Show

instance REPLShow StackFrame

-- | Numbered source lines around a location, see 'list'.
data Listing = Listing SourceSpan [(LineNo, String)]
  deriving Show

instance REPLShow Listing where
  replShow (Listing sp ls) = pure $ T.pack $ List.intercalate "\n" $ List.concatMap render ls
    where
      width = List.maximum (0 : [List.length (Prelude.show n) | (n, _) <- ls])
      render (n, l) =
        (prefix ++ l) :
        [ List.replicate (List.length prefix + sp.startCol - 1) ' '
            ++ List.replicate (sp.endCol - sp.startCol) '^'
        | n == sp.startLine, n == sp.endLine ]
        where
          prefix = (if sp.startLine <= n && n <= sp.endLine then "> " else "  ")
            ++ List.replicate (width - List.length (Prelude.show n)) ' ' ++ Prelude.show n ++ "  "

-- | Returned by non-blocking calls, can wait on it.
data Async a = Async (Script a) -- TODO: not be supported by GHC.Debugger atm, we stash just the "handling of result" part in here.

data StackFrameIndexOutOfBound = StackFrameIndexOutOfBound Int
  deriving Show

instance Exception StackFrameIndexOutOfBound

-- | Variables of the stack frame with the given thread and index.
data Variables = Variables (RemoteThreadId, Int) VariableResult
  deriving Show

-------------------------------------------------------
-- API
-------------------------------------------------------

-- | Break at the given line (and column) of a module, relative to the project root.
break :: FilePath -> LineNo -> Maybe ColNo -> Script BreakFound
break fp lineNum columnNum = breakWith =<< moduleBreak fp lineNum columnNum

breakWith :: Breakpoint -> Script BreakFound
breakWith brk = breakWithOpts brk defaultBreakOpts

-- | Stop at every hit.
defaultBreakOpts :: BreakOpts
defaultBreakOpts = BreakOpts Nothing Nothing Nothing

-- | Like 'breakWith', with the given settings, e.g.
-- @breakWithOpts bp defaultBreakOpts{breakCondition = Just "x > 3"}@
breakWithOpts :: Breakpoint -> BreakOpts -> Script BreakFound
breakWithOpts brk opts = do
  DidSetBreakpoint bf <- sendSync $ SetBreakpoint brk opts
  return bf

-- | Remove a breakpoint set with 'break'.
delete :: FilePath -> LineNo -> Maybe ColNo -> Script BreakFound
delete fp lineNum columnNum = deleteWith =<< moduleBreak fp lineNum columnNum

-- | Remove a breakpoint set with 'breakWith'.
deleteWith :: Breakpoint -> Script BreakFound
deleteWith brk = do
  DidRemoveBreakpoint bf <- sendSync $ DelBreakpoint brk
  return bf

moduleBreak :: FilePath -> LineNo -> Maybe ColNo -> Script Breakpoint
moduleBreak fp lineNum columnNum = do
  env <- ask
  let path = env.debugExecutionArgs.projectRoot /> fp
  pure ModuleBreak{..}

-- | Load a module, relative to the project root, and import it at the REPL.
-- Its definitions can be used from the next statement on. A module can only be
-- loaded once.
load :: FilePath -> Script ()
load fp = do
  env <- ask
  liftIO $ env.loadModule (unAbs $ env.debugExecutionArgs.projectRoot /> fp)
    >>= mapM_ (throwIO . LoadFailed)

-- the "active thread" is implicitly set to the returned Break's thread
run :: Script EvalResult
run = runWith . (.runArgs) =<< asks debugExecutionArgs

-- | Like 'run', but passing the given arguments to the debuggee rather than
-- those given at the debugger invocation.
runWith :: [String] -> Script EvalResult
runWith runArgs = do
  DebugExecutionArgs{entryPoint, entryFile} <- asks debugExecutionArgs
  DidExec res <- sendSync DebugExecution{..}
  handleEvalResult res

-- Nothing = active thead
backtrace :: Script BackTrace
backtrace = backtraceAt Nothing

backtraceAt :: Maybe DebuggeeThread -> Script BackTrace
backtraceAt m =
  case m of
    Nothing -> do
      CurrentlyStopped{..} <- getCurrentState
      backtrace' (_break.breakThread)
    Just t -> do
      backtrace' t.tId
  where
    backtrace' :: RemoteThreadId -> Script BackTrace
    backtrace' tid = do
      GotStacktrace st <- sendSync $ GetStacktrace tid
      pure st

threads :: Script [DebuggeeThread]
threads = do
  GotThreads ts <- sendSync GetThreads
  pure $ coerce ts

-- make the "current stack frame" the frame 5 frames before the current one for the current active thread
up, down :: Int -> Script StackFrame
up n = do
  (tId,frameIx) <- getCurrentStackPos
  -- TODO: cache?
  Backtrace st <- backtraceAt (Just (DebuggeeThread tId Nothing))
  let newFrameIx = frameIx + n
  case st List.!? newFrameIx of
    Just fr -> do
      setCurrentStackPos (tId,newFrameIx)
      return $ StackFrame tId newFrameIx fr
    Nothing -> do
      liftIO $ throw (StackFrameIndexOutOfBound newFrameIx)
down = up . negate

-- Nothing = current stack frame.
var :: Maybe StackFrame -> String -> Script (Maybe VarInfo)
var m name0 = do
  (tId,ix) <- case m of
    Nothing -> getCurrentStackPos
    Just StackFrame{tId,ix} -> pure (tId,ix)
  displayVar' tId ix name0
  where
    displayVar' tId ix name = do
      GotVariables vs <- sendSync $ GetVariables tId ix LocalVariables
      pure $ List.find ((== name) . varName) (variableResultToList vs)


-- | The variables, with their fields up to the given depth.
showVariables :: Int -> Variables -> Script T.Text
showVariables depth (Variables pos vr) =
  T.pack . List.intercalate "\n" . List.concat <$> mapM (render depth "") (variableResultToList vr)
  where
    render d indent v = ((indent ++ showVarInfo v) :) <$> fields
      where
        fields
          | d <= 0 = pure []
          | otherwise = fetchFields pos v >>= \case
              Left err -> pure [indent ++ "  " ++ err]
              Right vs -> List.concat <$> mapM (render (d - 1) (indent ++ "  ")) vs

showVarInfo :: VarInfo -> String
showVarInfo VarInfo{..} = Prelude.unwords [varName, ":", varType, "=", varValue]

outputStrLn :: [Char] -> Script ()
outputStrLn = output . Stdout . T.pack

-- | The fields of the variable, or why they couldn't be fetched.
fetchFields :: (RemoteThreadId, Int) -> VarInfo -> Script (Either String [VarInfo])
fetchFields (tId, ix) VarInfo{varRef = ref@(SpecificVariable _), ..} =
  MC.try (sendSync (GetVariables tId ix ref)) >>= \case
    Right (GotVariables res) -> pure $ Right (variableResultToList res)
    Right _ -> pure $ Left ("Unexpected response when fetching fields for " ++ varName)
    Left (NonFatalDebuggerError err) -> pure $ Left ("Failed to fetch fields for " ++ varName ++ ": " ++ err)
fetchFields _ _ = pure (Right [])

instance REPLShow Variables where
  replShow = showVariables 0
  replPrint vs = output . Stdout =<< showVariables 1 vs

variablesAt :: Maybe StackFrame -> Script Variables
variablesAt m = do
  pos@(tId,ix) <- case m of
    Nothing -> getCurrentStackPos
    Just StackFrame{tId,ix} -> pure (tId,ix)
  GotVariables vs <- sendSync $ GetVariables tId ix LocalVariables
  pure $ Variables pos vs

variables :: Script Variables
variables = variablesAt Nothing

-- | The source around the location of the current stack frame.
list :: Script Listing
list = do
  (tId, ix) <- getCurrentStackPos
  GotStacktrace (Backtrace st) <- sendSync $ GetStacktrace tId
  let sp = (st List.!! ix).sourceSpan
  when (List.null (unAbs sp.file)) $ liftIO $ throwIO NoSourceLocation
  src <- liftIO $ readFile' (unAbs sp.file)
  pure $ Listing sp
    [ l | l@(n, _) <- List.zip [1 ..] (List.lines src)
        , sp.startLine - 3 <= n, n <= sp.endLine + 3 ]

-- Non-blocking, sets per-thread.
-- TODO: actually non-block
resume :: DebuggeeThread -> Script (Async EvalResult)
resume dbgTh = do
  DidResume e <- sendSync $ DoResume dbgTh.tId ResumeNoStep ResumeJustThisThread
  pure $ Async $ handleEvalResult e


-- TODO: Async TBD
waitAny :: [Async a] -> Script a
waitAny (Async x:_) = x
waitAny [] = error "waitAny: Nothing to wait on."

-- resume all, set stop-the-world, wait until break
resumeAll :: Script EvalResult
resumeAll = do
  (tId,_) <- getCurrentStackPos
  DidResume e <- sendSync $ DoResume tId ResumeNoStep ResumeTheWorld
  handleEvalResult e

-- | Like 'resumeAll' for backward compatibility at CLI
continue :: Script EvalResult
continue = resumeAll

-- TODO: is `print` what other debuggers use ? If not, is there a better name?
print :: String -> Script EvalResult
print code = do
  m <- getCurrentStackPos'
  DidEval e <- sendSync $ DoEval m code
  -- Evaluation runs to completion, so we are still stopped where we were.
  throwIfAborted e

-- | Step over to the next line.
next :: Script Stepped
next = stepWith ResumeStepLocal

-- | Step in to the next immediate location.
step :: Script Stepped
step = stepWith ResumeSingleStep

-- | Step out of the current function into the caller/its continuation.
finish :: Script Stepped
finish = stepWith ResumeStepOut

stepWith :: ResumeStep -> Script Stepped
stepWith s = do
  (tid,_) <- getCurrentStackPos
  DidResume e <- sendSync $ DoResume tid s ResumeTheWorld
  Stepped <$> handleEvalResult e
