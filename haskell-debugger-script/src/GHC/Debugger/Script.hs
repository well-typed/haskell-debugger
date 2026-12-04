{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
module GHC.Debugger.Script
  (module GHC.Debugger.Script
  , module GHC.Debugger.Interface.Messages
  , module Prelude
  , liftIO
  )
  where

import Prelude hiding (break, print)
import GHC.Debugger.Interface.Messages
import qualified Data.Text as T
import Control.Monad.IO.Class

import GHC.Debugger.Interface.Messages as D
import Data.Text
import Control.Exception
import Data.IORef
import System.IO (readFile')
import qualified GHC
import Data.Coerce
import Control.Monad
import qualified Data.List as List
import Control.Monad.Catch as MC
import GHC.Generics
import Data.Binary
import qualified Data.ByteString.Lazy as BS

-------------------------------------------
-- Types
-------------------------------------------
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

newtype Script a = Script {unScript :: ScriptEvalEnv -> IO a}

instance Functor Script where
  fmap f (Script m) = Script $ fmap f . m

instance Applicative Script where
  pure x = Script $ const (pure x)
  Script f <*> Script m = Script $ \ x -> f x <*> m x
instance Monad Script where
  Script m >>= f = Script $ \x -> m x >>= \ a -> unScript (f a) x
instance MonadIO Script where
  liftIO m = Script $ const m
instance MonadFail Script where
  fail s = liftIO $ fail s
instance MonadThrow Script where
  throwM e = liftIO $ throwM e
instance MonadCatch Script where
  catch (Script m) h = Script $ \ x -> MC.catch (m x) $ \ e -> unScript (h e) x
instance MonadMask Script where
  mask f = Script $ \ x -> MC.mask $ \ restore -> unScript (f $ Script . (restore .) . unScript) x
  uninterruptibleMask f = Script $ \ x -> MC.uninterruptibleMask $ \ restore -> unScript (f $ Script . (restore .) . unScript) x
  generalBracket (Script o) c k = Script $ \ x -> generalBracket (o x) (\ a e -> unScript (c a e) x) (\ a -> unScript (k a) x)

runScript :: ScriptEvalEnv -> Script a -> IO a
runScript e (Script m) = m e

-- Note [Exceptions escaping REPL statements]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- GHCi renders an exception escaping a REPL statement with 'displayException'
-- and its context (see 'GHCi.Message.toSerializableException'). So debugger
-- errors display the message to show, without a backtrace into this module.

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

----------------------------------------------
-- API Types
----------------------------------------------

-- | Result of setting a breakpoint
-- TODO: unpack into API types.
newtype BreakResult = BreakResult {unBR :: BreakFound }
  deriving Show

instance REPLShow BreakResult where
  replShow (BreakResult bf) = pure . T.show $ bf
-- | Somewhere we stopped at.
data Break = Break { breakId :: Maybe GHC.InternalBreakpointId, breakThread :: RemoteThreadId }
  deriving Show

instance REPLShow Break

type LineNo = Int
type ColNo = Int

-- | Live thread (or thread id?), might be stopped or running.
newtype Thread = Thread DebuggeeThread -- TODO
  deriving Show

instance REPLShow Thread where
  replShow (Thread t) = pure $ T.show t

instance REPLShow a => REPLShow [a] where
  replShow xs = do
    ss <- mapM replShow xs
    pure $ T.pack "[" <> T.intercalate (T.pack ",") ss <> T.pack "]"

instance {-# OVERLAPPING #-} REPLShow String where
  replShow = pure . T.show

instance REPLShow Int where
  replShow = pure . T.show

instance REPLShow Integer where
  replShow = pure . T.show

newtype BackTrace = Backtrace [DbgStackFrame] -- TODO
  deriving Show

instance REPLShow BackTrace where
  replShow (Backtrace bt) = pure . T.show $ bt

data Value = Value
  { val :: String
  , type_ :: String
  , sourceKind :: Maybe SourceKind
  , structureRef :: VariableReference
  }

instance Show Value where
  show v = v.val ++ " :: " ++ v.type_

instance REPLShow Value

data DebuggeeException = DebuggeeException { val :: String, type_ :: String}
  deriving Show

instance REPLShow DebuggeeException

-- | Result of `run`.
data Exec = Stopped Break | ExceptionThrown DebuggeeException | Completed Value
  deriving Show

instance REPLShow Exec where
  replShow = \case
    Stopped b -> (T.pack "Stopped at breakpoint" <>) <$> showExceptionStop b
    (Completed v) -> pure $ T.pack v.val
    (ExceptionThrown dbge) -> pure $ T.pack dbge.val

-- | Result of a stepping command, shown as the scopes where it stopped.
newtype Stepped = Stepped { stepped :: Exec }
  deriving Show

instance REPLShow Stepped where
  replShow (Stepped (Stopped b)) = do
    GotScopes scopes <- sendSync (GetScopes b.breakThread 0)
    (T.show scopes <>) <$> showExceptionStop b
  replShow (Stepped e) = replShow e

showExceptionStop :: Break -> Script T.Text
showExceptionStop Break{breakId = Just _} = pure T.empty
showExceptionStop Break{breakId = Nothing, breakThread} = do
  info <- MC.try @_ @NonFatalDebuggerError (sendSync (GetExceptionInfo breakThread)) >>= \case
    Right (GotExceptionInfo excInfo) -> pure $ renderExceptionInfo excInfo ++ "\n"
    _ -> pure ""
  loc <- MC.try @_ @NonFatalDebuggerError (sendSync (GetStacktrace breakThread)) >>= \case
    Right (GotStacktrace (frame:_)) -> pure $ renderSourceSpan frame.sourceSpan
    _ -> pure "<unknown>"
  pure $ T.pack $ "\n" ++ info ++ "Exception location: " ++ loc

renderSourceSpan :: SourceSpan -> String
renderSourceSpan SourceSpan{..} =
  unAbs file ++ ":" ++ Prelude.show startLine ++ ":" ++ Prelude.show startCol

renderExceptionInfo :: ExceptionInfo -> String
renderExceptionInfo = Prelude.unlines . go 0
  where
    go :: Int -> ExceptionInfo -> [String]
    go depth exInfo =
      let indent = Prelude.replicate (depth * 2) ' '
          typeLine = indent ++ "Exception: " ++ exceptionInfoTypeName exInfo
          messageLine = indent ++ "Message: " ++ exceptionInfoMessage exInfo
          ctxLine = case exceptionInfoContext exInfo of
            Nothing -> indent ++ "Call stack: <unavailable>"
            Just ctx -> indent ++ "Call stack:\n" ++ indentMultiline (depth + 1) ctx
          innerLines = case exceptionInfoInner exInfo of
            [] -> []
            xs -> (indent ++ "Inner exceptions:") : Prelude.concatMap (go (depth + 1)) xs
      in typeLine : messageLine : ctxLine : innerLines

    indentMultiline depth txt =
      let pref = Prelude.replicate (depth * 2) ' '
      in List.intercalate "\n" (Prelude.map (pref ++) (Prelude.lines txt))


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

-- | Resolved variable in a StackFrame/Scope.
newtype Var = Var {unVar :: VarInfo}

-- | Returned by non-blocking calls, can wait on it.
data Async a = Async (Script a) -- TODO: not be supported by GHC.Debugger atm, we stash just the "handling of result" part in here.


data StackFrameIndexOutOfBound = StackFrameIndexOutOfBound Int
  deriving Show

instance Exception StackFrameIndexOutOfBound

-- | Variables of the stack frame with the given thread and index.
data Variables = Variables (RemoteThreadId, Int) VariableResult
  deriving Show

class REPLShow a where
  replShow :: a -> Script T.Text
  default replShow :: Show a => a -> Script T.Text
  replShow = pure . Data.Text.show
  replPrint :: REPLShow a => a -> Script ()
  replPrint x = do
    s <- replShow x
    l <- asks' _output
    liftIO $ l $ Stdout s

instance REPLShow () where
  replPrint m = m `seq` pure m
  replShow m = replPrint m >> pure T.empty

instance REPLShow a => REPLShow (IO a) where
  replPrint m = replPrint =<< liftIO m
  replShow m = replPrint m >> pure T.empty

-------------------------------------------------------------
-- Internals
-------------------------------------------------------------

handleEvalResult :: EvalResult -> Script Exec
handleEvalResult res = do
  setCurrentState $ case res of
    EvalStopped{..} -> CurrentlyStopped{ _break = Break{..}, frameIx = 0 }
    _ -> NotStopped
  evalResultToExec res

evalResultToExec :: EvalResult -> Script Exec
evalResultToExec = \case
  EvalCompleted{..} ->
    return $ Completed $ Value
      { val = resultVal
      , type_ = resultType
      , sourceKind = resultSourceKind
      , structureRef = resultStructureRef
      }
  EvalException{..} ->
    return $ ExceptionThrown (DebuggeeException resultVal resultType)
  EvalStopped{..} ->
    pure $ Stopped Break{..}
  EvalAbortedWith s ->
    liftIO $ throw $ DebuggeeEvalAborted s

setCurrentState :: LocalState -> Script ()
setCurrentState s = liftIO . flip writeIORef s =<< asks' currentStop

getCurrentState :: Script LocalState
getCurrentState = liftIO . readIORef =<< asks' currentStop

asks' :: (ScriptEvalEnv -> a) -> Script a
asks' f = Script $ pure . f

ask' :: Script ScriptEvalEnv
ask' = asks' id

output :: ScriptMsg -> Script ()
output msg = do
  l <- asks' _output
  liftIO $ l msg

reportError :: ErrorMessage -> Script ()
reportError = output . ErrorMessage

-- | Synchronously send a command to the debugger and await a response
sendSync :: D.Command -> Script Response
sendSync cmd = do
  SEE{dbgBackend = DbgBackend{..}} <- ask'
  liftIO $ syncRequests cmd
  liftIO syncResponses >>= handleErrors

-- | Sends a command to the debugger, then runs the given action, and only after
-- running the action it waits for the result of the debugger
sendInterleaved :: D.Command -> Script () -> Script Response
sendInterleaved cmd action = do
  SEE{dbgBackend = DbgBackend{..}} <- ask'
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


-------------------------------------------------------
-- API
-------------------------------------------------------

-- | Break at the given line (and column) of a module, relative to the project root.
break :: FilePath -> LineNo -> Maybe ColNo -> Script BreakResult
break fp lineNum columnNum = breakWith =<< moduleBreak fp lineNum columnNum

breakWith :: Breakpoint -> Script BreakResult
breakWith brk = breakWithOpts brk defaultBreakOpts

-- | The field names differ from those of 'SetBreakpoint' so they aren't
-- ambiguous at the REPL.
data BreakOpts = BreakOpts
  { breakHitCount :: Maybe Int
    -- ^ Ignore the first N hits (if @isJust breakCondition@, count only hits
    -- where the condition is @True@), then stop at every hit.
  , breakCondition :: Maybe String
    -- ^ Only stop if this expression evaluates to @True@.
  , breakLogMessage :: Maybe String
    -- ^ Rather than stopping, log this message and resume. Expressions in
    -- braces are interpolated, e.g. @"x = {show x}"@.
  }
  deriving Show

-- | Stop at every hit.
defaultBreakOpts :: BreakOpts
defaultBreakOpts = BreakOpts Nothing Nothing Nothing

-- | Like 'breakWith', with the given settings, e.g.
-- @breakWithOpts bp defaultBreakOpts{breakCondition = Just "x > 3"}@
breakWithOpts :: Breakpoint -> BreakOpts -> Script BreakResult
breakWithOpts brk BreakOpts{..} = do
  DidSetBreakpoint bf <- sendSync SetBreakpoint
    { brk, hitCount = breakHitCount, condition = breakCondition, logMessage = breakLogMessage }
  return $ BreakResult bf

-- | Remove a breakpoint set with 'break'.
delete :: FilePath -> LineNo -> Maybe ColNo -> Script BreakResult
delete fp lineNum columnNum = deleteWith =<< moduleBreak fp lineNum columnNum

-- | Remove a breakpoint set with 'breakWith'.
deleteWith :: Breakpoint -> Script BreakResult
deleteWith brk = do
  DidRemoveBreakpoint bf <- sendSync $ DelBreakpoint brk
  return $ BreakResult bf

moduleBreak :: FilePath -> LineNo -> Maybe ColNo -> Script Breakpoint
moduleBreak fp lineNum columnNum = do
  env <- ask'
  let path = env.debugExecutionArgs.projectRoot /> fp
  pure ModuleBreak{..}

-- | Load a module, relative to the project root, and import it at the REPL.
-- Its definitions can be used from the next statement on. A module can only be
-- loaded once.
load :: FilePath -> Script ()
load fp = do
  env <- ask'
  liftIO $ env.loadModule (unAbs $ env.debugExecutionArgs.projectRoot /> fp)
    >>= mapM_ (throwIO . LoadFailed)

-- the "active thread" is implicitly set to the returned Break's thread
run :: Script Exec
run = runWith . (.runArgs) =<< asks' debugExecutionArgs

-- | Like 'run', but passing the given arguments to the debuggee rather than
-- those given at the debugger invocation.
runWith :: [String] -> Script Exec
runWith runArgs = do
  DebugExecutionArgs{entryPoint, entryFile} <- asks' debugExecutionArgs
  DidExec res <- sendSync DebugExecution{..}
  handleEvalResult res


-- Nothing = active thead
backtrace :: Script BackTrace
backtrace = backtraceAt Nothing

backtraceAt :: Maybe Thread -> Script BackTrace
backtraceAt m =
  case m of
    Nothing -> do
      CurrentlyStopped{..} <- getCurrentState
      backtrace' (_break.breakThread)
    Just (Thread t) -> do
      backtrace' t.tId
  where
    backtrace' :: RemoteThreadId -> Script BackTrace
    backtrace' tid = do
      GotStacktrace st <- sendSync $ GetStacktrace tid
      pure $ Backtrace st

threads :: Script [Thread]
threads = do
  GotThreads ts <- sendSync GetThreads
  pure $ coerce ts


-- make the "current stack frame" the frame 5 frames before the current one for the current active thread
up, down :: Int -> Script StackFrame
up n = do
  (tId,frameIx) <- getCurrentStackPos
  -- TODO: cache?
  Backtrace st <- backtraceAt (Just (Thread (DebuggeeThread tId Nothing)))
  let newFrameIx = frameIx + n
  case st List.!? newFrameIx of
    Just fr -> do
      setCurrentStackPos (tId,newFrameIx)
      return $ StackFrame tId newFrameIx fr
    Nothing -> do
      liftIO $ throw (StackFrameIndexOutOfBound newFrameIx)
down = up . negate

-- Nothing = current stack frame.
var :: Maybe StackFrame -> String -> Script (Maybe Var)
var m name0 = do
  (tId,ix) <- case m of
    Nothing -> getCurrentStackPos
    Just StackFrame{tId,ix} -> pure (tId,ix)
  displayVar' tId ix name0
  where
    displayVar' tId ix name = do
      GotVariables vs <- sendSync $ GetVariables tId ix LocalVariables
      pure . fmap Var $ List.find ((== name) . varName) (variableResultToList vs)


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
  GotStacktrace st <- sendSync $ GetStacktrace tId
  let sp = (st List.!! ix).sourceSpan
  when (List.null (unAbs sp.file)) $ liftIO $ throwIO NoSourceLocation
  src <- liftIO $ readFile' (unAbs sp.file)
  pure $ Listing sp
    [ l | l@(n, _) <- List.zip [1 ..] (List.lines src)
        , sp.startLine - 3 <= n, n <= sp.endLine + 3 ]

-- Non-blocking, sets per-thread.
-- TODO: actually non-block
resume :: Thread -> Script (Async Exec)
resume (Thread dbgTh) = do
  DidResume e <- sendSync $ DoResume dbgTh.tId ResumeNoStep ResumeJustThisThread
  pure $ Async $ handleEvalResult e


-- TODO: Async TBD
waitAny :: [Async a] -> Script a
waitAny (Async x:_) = x
waitAny [] = error "waitAny: Nothing to wait on."

-- resume all, set stop-the-world, wait until break
resumeAll :: Script Exec
resumeAll = do
  (tId,_) <- getCurrentStackPos
  DidResume e <- sendSync $ DoResume tId ResumeNoStep ResumeTheWorld
  handleEvalResult e

-- | Like 'resumeAll' for backward compatibility at CLI
continue :: Script Exec
continue = resumeAll

-- TODO: is `print` what other debuggers use ? If not, is there a better name?
print :: String -> Script Exec
print code = do
  m <- getCurrentStackPos'
  DidEval e <- sendSync $ DoEval m code
  -- Evaluation runs to completion, so we are still stopped where we were.
  evalResultToExec e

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
