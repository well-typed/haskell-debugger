{-# OPTIONS_GHC -Wno-orphans #-} -- TODO: drop this and Show GHC.InternalBreakpointId...
{-# LANGUAGE LambdaCase,
             StandaloneDeriving,
             DataKinds,
             OverloadedStrings,
             DuplicateRecordFields,
             OverloadedRecordDot,
             TypeApplications
             #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | Types for sending and receiving messages to/from haskell-debugger
module GHC.Debugger.Interface.Messages where

import qualified GHC
import qualified GHC.Utils.Outputable as GHC
import GHCi.RemoteTypes (ForeignRef, RemoteRef)

import Data.Binary (Binary(..))
import qualified GHC.Stack as Stack
import System.FilePath (isAbsolute, joinDrive, joinPath, normalise, splitDirectories, splitDrive, (</>))
import Control.Exception (assert)
import qualified GHC.Exts.Heap.Closures as Heap
import GHC.Generics
import GHC.Driver.DynFlags
import GHC.Data.FastString (bytesFS, mkFastStringByteString)
import qualified GHC.Unit as GHC
import qualified GHC.Plugins as GHC
import System.OsString (OsString)
import qualified System.OsString as OsString

{-
Note [Paths should be made absolute at the source]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

We get `FilePath`s from a few different sources, and those sources do not always agree on what the paths should be relative to.

To avoid mistakes in interpreting relative paths, they should be made absolute as soon as we get them.

At the time of writing (25/07/2026), we handle paths from:
- CLI: relative to getCurrentDirectory.
- GHC: relative to getCurrentDirectory.
- DAP: relative to projectRoot.
- HIE: relative to projectRoot/workingDir, these are made absolute when creating DynFlags.

`..` is resolved, so paths can be compared with `==`. Symbolic links are not resolved.
-}

-- | See Note [Paths should be made absolute at the source]
newtype AbsFilePath = MkAbsFilePath {unAbs :: FilePath}
  deriving newtype (Eq,Show)

mkAbsolute :: FilePath -> AbsFilePath
mkAbsolute "" = MkAbsFilePath ""
mkAbsolute fp = assert (isAbsolute fp) $
  MkAbsFilePath $ joinDrive (normalise drive) $ joinPath $ reverse $ foldl' resolveDots [] $ splitDirectories path
  where
    (drive, path) = splitDrive fp
    resolveDots parents "."  = parents
    resolveDots parents ".." = drop 1 parents
    resolveDots parents dir  = dir : parents

-- | Decoding goes through 'mkAbsolute', to check paths are still absolute.
instance Binary AbsFilePath where
  put = put . unAbs
  get = mkAbsolute <$> get

(/>) :: AbsFilePath -> FilePath -> AbsFilePath
MkAbsFilePath fp /> fp' = mkAbsolute $ fp </> fp'


--------------------------------------------------------------------------------
-- Debugger (backend)
--------------------------------------------------------------------------------

-- | Interface to Debugger backend
--   TODO: change to allow async req/resp.
data DbgBackend = DbgBackend
  { syncRequests       :: Command -> IO ()
  , syncResponses      :: IO Response
  }

--------------------------------------------------------------------------------
-- Messages
--------------------------------------------------------------------------------

-- | The commands sent to the debugger
data Command

  -- | Set a breakpoint on a given function, or module by line number
  = SetBreakpoint Breakpoint BreakOpts

  -- | Delete a breakpoint on a given function, or module by line number
  | DelBreakpoint Breakpoint

  -- | Find the valid breakpoints locations for the given module Breakpoint
  | GetBreakpointsAt Breakpoint

  -- | Clear all breakpoints in the specified file.
  -- This is useful because DAP's `setBreakpoints` re-sets all breakpoints from zero for a source rather than incrementally.
  | ClearModBreakpoints { file :: AbsFilePath }

  -- | Clear all function breakpoints
  | ClearFunctionBreakpoints

  -- | Get all threads
  | GetThreads

  -- | Get the evaluation stacktrace until the current breakpoint.
  | GetStacktrace RemoteThreadId

  -- | Get the list of available scopes at the current breakpoint
  | GetScopes RemoteThreadId Int

  -- | Get the variables in scope for the current breakpoint.
  --
  -- Note: for GHCs <9.16 this only reports the variables free in the expression
  -- we're stopped at rather than all variables in scope.
  | GetVariables RemoteThreadId Int{-stack frame positional ix-} VariableReference

  -- | Get information about the current exception (if any) on a thread.
  | GetExceptionInfo RemoteThreadId

  -- | Get information about ghc session used.
  | GetGhcSessionInfo

  -- | Evaluate an expression at the current breakpoint.
  --
  -- When the frame id is given, the expression is run in the context of that frame.
  | DoEval (Maybe (RemoteThreadId, Int{-stack frame positional ix-})) String

  -- | Resume the paused thread using the given 'ResumeStep' and 'ResumeTheWorld' options.
  -- See the respective haddocks for details.
  --
  -- Examples:
  --
  -- - To "global continue": @DoResume <active tid> ResumeNoStep ResumeTheWorld@
  -- (in this case, the active tid is of no consequence, but still passed)
  --
  -- - To "single-thread step in": @DoResume <a tid> ResumeSingleStep ResumeJustThisThread@
  --
  -- - To "global step-next": @DoResume <a tid> ResumeStepLocal ResumeTheWorld@;
  --   All threads will be resumed and the specified thread will break at the
  --   next local breakpoint.
  | DoResume RemoteThreadId ResumeStep ResumeTheWorld

  -- | Execute a prog with debugging enabled. Breaks on the existing breakpoints.
  --
  -- Constructed with an entry point function name and the arguments to pass it.
  --
  -- When the @'EntryPoint'@ is @'Main'@, @'runArgs'@ are set as process
  -- invocation arguments (as in @argv@) rather than passed directly as a
  -- Haskell function arguments.
  | DebugExecution { entryPoint :: EntryPoint, entryFile :: AbsFilePath, runArgs :: [String] }

  -- | Request the debuggee to stop.
  --
  -- Does not forcibly kill the debuggee, reports whether it actually stopped instead.
  | TerminateDebuggee
  deriving stock (Generic)
  deriving anyclass (Binary)

-- | The responses sent by `haskell-debugger` to the client
data Response
  = DidEval EvalResult
  | DidSetBreakpoint BreakFound
  | DidRemoveBreakpoint BreakFound
  | DidGetBreakpoints (Maybe SourceSpan)
  | DidClearBreakpoints
  | DidResume EvalResult
  | DidExec EvalResult
  | DidTerminate Bool
  | GotThreads [DebuggeeThread]
  | GotStacktrace BackTrace
  | GotScopes [ScopeInfo]
  | GotVariables VariableResult
  | GotExceptionInfo ExceptionInfo
  | GotGhcSessionInfo GhcSessionInfo
  | Aborted String
  | NonFatalError String
  | Initialised
  deriving stock (Generic)
  deriving anyclass (Binary)

--------------------------------------------------------------------------------
-- Core Datatypes
--------------------------------------------------------------------------------

-- | The type of stepping to do when resuming a thread.
data ResumeStep
  = ResumeNoStep     -- ^ No stepping, i.e. just resume/continue the thread.
  | ResumeSingleStep -- ^ Single step, i.e. stop at the immediate next breakpoint
  | ResumeStepLocal  -- ^ Step to the next breakpoint on the same function at the source level
  | ResumeStepOut    -- ^ Step out to the case continuation to which the thread
                     -- returns from the current function
  deriving stock (Generic)
  deriving anyclass (Binary)

-- | Options for setting breakpoints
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
  deriving (Show, Generic, Binary)

-- | Describes whether to resume all threads besides the specified one.
-- In the default stop-the-world mode, pause/continue should resume all threads
-- when we resume and pause all threads when we hit a breakpoint. When in
-- non-stop-the-world mode, only the specified thread gets resumed.
--
-- Important:
--
--   - When 'ResumeJustThisThread' is used, the debugger mode is toggled to
--     non-stop-the-world, so, when that thread hits a breakpoint, it is only
--     reported for that thread.
--
--   - When 'ResumeTheWorld' is used, the debugger mode is toggled to
--     stop-the-world (regardless of threads having just been resumed with
--     'ResumeJustThisThread'). From that point on, until 'ResumeJustThisThread'
--     is used again, all breakpoints hit pause all threads in addition to the
--     one that hit the breakpoint.
data ResumeTheWorld
  -- | Resume only the specified thread and toggle the non-stop-the-world mode
  = ResumeJustThisThread
  -- | Resume all threads in addition to the specified one and toggle stop-the-world mode
  | ResumeTheWorld
  deriving stock (Generic)
  deriving anyclass (Binary)

-- | An entry point for program execution.
data EntryPoint = MainEntry { mainName :: Maybe String } | FunctionEntry { fnName :: String }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

-- | A breakpoint can be set/removed on functions by name, or in modules by
-- line number. And, globally, for all exceptions, or just uncaught exceptions.
data Breakpoint
  = ModuleBreak { path :: AbsFilePath, lineNum :: LineNo, columnNum :: Maybe ColNo }
  | FunctionBreak { function  :: String }
  | OnExceptionsBreak
  | OnUncaughtExceptionsBreak
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

type LineNo = Int
type ColNo = Int

-- | Information about a scope
data ScopeInfo = ScopeInfo
      { kind :: ScopeVariablesReference
      , sourceSpan :: SourceSpan
      , numVars :: Maybe Int
      , expensive :: Bool }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

newtype VarFields = VarFields [VarInfo]
  deriving stock (Generic)
  deriving anyclass (Binary)

-- | Information about a variable
data VarInfo = VarInfo
      { varName  :: String
      , varType  :: String
      , varValue :: String
      , isThunk  :: Bool
      , varRef   :: VariableReference
      -- ^ A reference back to this variable

      -- TODO:
      --  memory reference using ghc-debug.
      }
  deriving stock (Generic, Show)
  deriving anyclass (Binary)

-- | Somewhere we stopped at.
data Break = Break
      { breakId :: Maybe GHC.InternalBreakpointId
      -- ^ Did we stop at an exception (@Nothing@) or at a breakpoint (@Just@)?
      , breakThread :: RemoteThreadId
      -- ^ In which thread did we hit the breakpoint?
      }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

-- | Result of requesting variables.
--
-- If the variable you requested is a thunk then `ForcedVariable` is returned, which
-- is the variable you requested but forced.
--
-- If the variable you requested is not a thunk, then 'VariableFields` is returned which
-- contains the subfields of the variable.
data VariableResult
  = ForcedVariable VarInfo
  | VariableFields [VarInfo]
  deriving stock (Generic, Show)
  deriving anyclass (Binary)

variableResultToList :: VariableResult -> [VarInfo]
variableResultToList = \case
  ForcedVariable vi -> [vi]
  VariableFields vis -> vis

-- | What kind of breakpoint are we referring to, module or function breakpoints?
-- Used e.g. in the 'ClearBreakpoints' request
data BreakpointKind
  -- | Module breakpoints
  = ModuleBreakpointKind
  -- | Function breakpoints
  | FunctionBreakpointKind
  deriving stock (Show, Eq, Generic)
  deriving anyclass (Binary)

instance GHC.Outputable BreakpointKind where ppr = GHC.text . show

-- | Referring to existing scopes
data ScopeVariablesReference
  = LocalVariablesScope
  | ModuleVariablesScope
  | GlobalVariablesScope
  deriving stock (Show, Eq, Ord, Generic)
  deriving anyclass (Binary)

-- | The type of variables referenced, or a particular variable referenced for its fields or value (when inspecting a thunk)
data VariableReference
  -- | A void reference to nothing at all. Used e.g. for ty cons and data cons
  = NoVariables

  -- | Variables in the local context (includes arguments, previous bindings)
  | LocalVariables

  -- | Variables in the module where we're stopped
  | ModuleVariables

  -- | Variables in the global context
  | GlobalVariables

  -- | A reference to a specific variable.
  -- Used to force its result or get its structured children
  | SpecificVariable VarKey
  deriving stock (Generic, Show)
  deriving anyclass (Binary)

-- | An opaque handle to a variable, standing for a @TermKey@ held by the debugger.
--
-- A @TermKey@ refers to live values in the debugger session, so it never leaves
-- the debugger: clients get a 'VarKey' instead and send it back to inspect the
-- variable further. Like the @TermKey@ it stands for, a 'VarKey' is only valid
-- until execution is resumed.
newtype VarKey = VarKey Int
  deriving stock (Show, Eq, Ord)
  deriving newtype (Binary)

scopeToVarRef :: ScopeVariablesReference -> VariableReference
scopeToVarRef = \case
  LocalVariablesScope -> LocalVariables
  ModuleVariablesScope -> ModuleVariables
  GlobalVariablesScope -> GlobalVariables

-- | A source span type for the interface. Like 'RealSrcSpan'.
data SourceSpan = SourceSpan
      { file :: !AbsFilePath
      -- ^ Path to file where this span is located.
      -- See Note [Paths should be made absolute at the source]
      , startLine :: {-# UNPACK #-} !Int
      -- ^ RealSrcSpan start line
      , endLine :: {-# UNPACK #-} !Int
      -- ^ RealSrcSpan end line
      , startCol :: {-# UNPACK #-} !Int
      -- ^ RealSrcSpan start col
      , endCol :: {-# UNPACK #-} !Int
      -- ^ RealSrcSpan end col
      }
  deriving stock (Show, Eq, Generic)
  deriving anyclass (Binary)

-- | This is a completely unhelpful source span!
-- It doesn't point to anything and is of no help to the user
-- whatsoever.
--
-- Use this only as a last resort if no other source span can be provided.
unhelpfulSourceSpan :: SourceSpan
unhelpfulSourceSpan = SourceSpan
  { file = mkAbsolute ""
  , startLine = 0
  , endLine = 0
  , startCol = 0
  , endCol = 0
  }

-- | See Note [Paths should be made absolute at the source]
srcLocToSourceSpan :: AbsFilePath -> Stack.SrcLoc -> SourceSpan
srcLocToSourceSpan prefix srcLoc =
  SourceSpan
    { file = prefix /> Stack.srcLocFile srcLoc
    , startLine = Stack.srcLocStartLine srcLoc
    , endLine = Stack.srcLocEndLine srcLoc
    , startCol = Stack.srcLocStartCol srcLoc
    , endCol = Stack.srcLocEndCol srcLoc
    }

data BreakFound
  = BreakFound
    { changed :: !Bool
    -- ^ Did the status of the found breakpoint change?
    , breakId :: [GHC.InternalBreakpointId]
    -- ^ Internal breakpoint identifier (module + ix) (TODO: Don't expose GHC)
    , sourceSpan :: SourceSpan
    -- ^ Source span for interface
    }
  -- | Breakpoint found but without location info.
  -- This happens when setting breakpoints on exceptions.
  | BreakFoundNoLoc
    { changed :: Bool }
  -- | No breakpoints found
  | BreakNotFound
  -- | Found many breakpoints.
  -- Caused by setting breakpoint on a name with multiple matches or many equations.
  | ManyBreaksFound [BreakFound]
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

-- | A reference to a remote thread by remote id
-- See 'getRemoteThreadId'.
newtype RemoteThreadId = RemoteThreadId
    { remoteThreadIntRef :: Int
    -- ^ The number identifier of the thread on the (remote) interpreter. To
    -- find the proper remote 'ThreadId' corresponding to this numeric
    -- identifier, lookup the 'remoteThreadIntRef' in the 'ThreadMap'
    }
    deriving (Show, Eq, Ord)
    deriving newtype (Binary)

data SourceKind = IsExpr | IsStmt
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

data EvalResult
  = EvalCompleted Value
  | EvalException DebuggeeException
  | EvalStopped   Break
  -- | Evaluation failed for some reason other than completed/completed-with-exception/stopped.
  | EvalAbortedWith String
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

data Value = Value
  { val :: String
  , type_ :: String
  , sourceKind :: Maybe SourceKind
  , structureRef :: VariableReference
  -- ^ A structured representation of the result of evaluating
  -- the expression given as a "virtual" 'VariableReference'
  -- that the user can use to refer to the result and inspect
  -- interactively and expand it.
  }
  deriving stock (Generic)
  deriving anyclass (Binary)

data DebuggeeException
  = DebuggeeException { val :: String, type_ :: String }
  -- | The debuggee exited by throwing an 'System.Exit.ExitCode'
  | DebuggeeExit { val :: String, type_ :: String, exitCode :: Int }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

data DebuggeeThread
  = DebuggeeThread
    { tId :: !RemoteThreadId
    -- ^ An identifier for a thread on the (possibly remote) debuggee process
    , tName :: !(Maybe String)
    -- ^ Thread label, if there is one
    }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)


data DbgStackFrameBCOArgs ref
  = DbgStackFrameBCOArgs
    { bcoArgs :: NoShow (ref [Heap.StackField])
    -- ^ payload of the frame, c.f. @Heap.RetBCO@.
    , bcoArgsOffset :: Maybe Word
    -- ^ offset of bcoArgs in an hypotethical AP_STACK closure,
    --   see Note [Ask the RTS for memory layout of AP_STACK].
    }
  deriving stock (Generic, Show)

-- | Only the 'RemoteRef' version is serialisable, 'ForeignRef's are tied to the
-- 'GHC.Interp' that made them.
deriving anyclass instance Binary (DbgStackFrameBCOArgs RemoteRef)

data DbgStackFrame
  = DbgStackFrame
    { name :: String
    -- ^ Title of stack frame
    , sourceSpan :: SourceSpan
    -- ^ Source span for this stack frame
    , breakId :: Maybe (GHC.InternalBreakpointId)
    -- ^ Is this a BCO continuation frame with a breakpoint?
    -- If yes, we can leverage the breakpoint info to report scopes.
    , args :: Maybe (DbgStackFrameBCOArgs ForeignRef)
    }
  deriving stock (Show)

newtype BackTrace = Backtrace [DbgStackFrame]
  deriving stock Show
  deriving newtype Binary

-- | 'args' is not sent over the wire: a 'ForeignRef' only makes sense to the
-- 'GHC.Interp' that created it, and only the debugger itself looks at it (it
-- recomputes the stack frames for every request that needs them). Decoded
-- frames always have @args = Nothing@.
instance Binary DbgStackFrame where
  put (DbgStackFrame n ss bid _args) = do
    put n
    put ss
    put bid
  get = DbgStackFrame <$> get <*> get <*> get <*> pure Nothing

data ExceptionInfo = ExceptionInfo
  { exceptionInfoTypeName     :: String
  , exceptionInfoFullTypeName :: String
  , exceptionInfoMessage      :: String
  , exceptionInfoContext      :: Maybe String
  , exceptionInfoSourceSpan   :: Maybe SourceSpan
  , exceptionInfoInner        :: [ExceptionInfo]
  }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

data GhcSessionInfo = GhcSessionInfo
  { ghcSessionPackageDBs :: [PackageDBFlag]
  }
  deriving stock (Show, Generic)
  deriving anyclass (Binary)

--------------------------------------------------------------------------------
-- Instances
--------------------------------------------------------------------------------

instance Show GHC.InternalBreakpointId where
  show (GHC.InternalBreakpointId m ix) = "InternalBreakpointId " ++ GHC.showPprUnsafe m ++ " " ++ show ix

deriving stock instance Show PkgDbRef
deriving stock instance Generic PkgDbRef
deriving anyclass instance Binary PkgDbRef

deriving stock instance Show PackageDBFlag
deriving stock instance Generic PackageDBFlag
deriving anyclass instance Binary PackageDBFlag

-- ** Binary instances for GHC types

-- | Needed for 'PkgDbRef', whose 'PkgDbPath' takes an @OsPath@.
-- Each platform code unit is stored as one 'Char', which round-trips exactly.
instance Binary OsString where
  put = put . map OsString.toChar . OsString.unpack
  get = OsString.pack . map OsString.unsafeFromChar <$> get

-- | Serialised as its UTF-8 encoding.
instance Binary GHC.FastString where
  put = put . bytesFS
  get = mkFastStringByteString <$> get

deriving newtype instance Binary GHC.ModuleName
deriving newtype instance Binary GHC.UnitId
deriving newtype instance Binary uid => Binary (GHC.Definite uid)

-- | Only the defining fields are serialised, the rest (hash, unique, free
-- holes) is recomputed by 'GHC.mkInstantiatedUnit' on the way back.
instance (GHC.IsUnitId uid, Binary uid) => Binary (GHC.GenInstantiatedUnit uid) where
  put iu = do
    put (GHC.instUnitInstanceOf iu)
    put (GHC.instUnitInsts iu)
  get = GHC.mkInstantiatedUnit <$> get <*> get

deriving stock instance Generic (GHC.GenUnit uid)
deriving anyclass instance (GHC.IsUnitId uid, Binary uid) => Binary (GHC.GenUnit uid)

deriving stock instance Generic (GHC.GenModule unit)
deriving anyclass instance Binary unit => Binary (GHC.GenModule unit)

deriving stock instance Generic GHC.InternalBreakpointId
deriving anyclass instance Binary GHC.InternalBreakpointId

newtype NoShow a = NoShow a
  deriving newtype (Binary)

instance Show (NoShow a) where
  show _ = "<noshow>"

instance Show Value where
  show v = v.val ++ " :: " ++ v.type_
