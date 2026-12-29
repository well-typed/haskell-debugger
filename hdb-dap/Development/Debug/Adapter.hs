{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE DerivingStrategies #-}
module Development.Debug.Adapter where

import Control.Concurrent
import Control.Monad.Catch
import Control.Monad.Error.Class (MonadError(..))
import Control.Monad.IO.Class (MonadIO(..))
import qualified Data.IntSet as IS
import qualified Data.Map as Map
import qualified Data.IntMap as IM
import qualified Data.Text as T

import DAP
import qualified GHC
import qualified GHC.Debugger.Interface.Messages as D (Command, Response, RemoteThreadId, VariableReference)
import GHC.Debugger.Interface.Messages (AbsFilePath, unAbs)

type DebugAdaptor = Adaptor DebugAdaptorState Request
type DebugAdaptorCont = Adaptor DebugAdaptorState ()
type DebugAdaptorX r = Adaptor DebugAdaptorState r ()

deriving newtype instance MonadThrow (Adaptor a b)
deriving newtype instance MonadCatch (Adaptor a b)

-- | Debugger state:
--
-- * Keep a mapping from DAP breakpoint ids to internal breakpoint ids
-- * Keep the MVar through which synchronous communication with the debugger is done.
--    - The debugger main worker writes to this MVar responses (and, for now, events too)
--    - The handler worker reads from this MVar and writes them to the client with the 'Adapter'.
data DebugAdaptorState = DAS
      { syncRequests  :: MVar D.Command
      , syncResponses :: MVar D.Response
      , nextFreshId   :: !Int
      , breakpointMap :: Map.Map GHC.InternalBreakpointId BreakpointSet
      , breakpointGroups :: Map.Map BreakpointGroup BreakpointSet
        -- ^ The DAP breakpoint ids that the last request for each group
        -- registered, so that the next request for the same group can
        -- remove them from 'breakpointMap'.
      , stackFrameMap :: IM.IntMap StackFrameIx
      , variablesMap  :: IM.IntMap VariablesIx
      , entryFile     :: AbsFilePath
      , entryPoint    :: String
      , entryArgs     :: [String]
      , projectRoot   :: AbsFilePath
      , waitForDebuggee :: IO ()
        -- ^ Blocks until the debuggee is ready for @startExecution@.
      }

type BreakpointId = Int
type BreakpointSet = IS.IntSet

-- | The breakpoints that one request replaces: a @setBreakpoints@ request
-- replaces all breakpoints of one file, and a @setFunctionBreakpoints@
-- request replaces all function breakpoints.
data BreakpointGroup
  = FileBreakpoints FilePath
  | FunctionBreakpoints
  deriving (Eq, Ord)

data StackFrameIx = StackFrameIx D.RemoteThreadId Int{-stack frame ix-}
  deriving (Eq, Ord)
data VariablesIx = VariablesIx StackFrameIx D.VariableReference

instance MonadFail DebugAdaptor where
  fail a = sendError (ErrorMessage (T.pack a)) Nothing

safeDestroyDebugSession :: Adaptor app request ()
safeDestroyDebugSession = do
  destroyDebugSession `catchError` \ e -> liftIO $ putStrLn ("safeDestroyDebugSession: ignoring missing session: " ++ show e)

-- | Thrown from commandDisconnect so the DAP lib disconnects from client.
data DisconnectDAPClientCleanly = DisconnectDAPClientCleanly
  deriving Show

instance Exception DisconnectDAPClientCleanly

--------------------------------------------------------------------------------
-- * Utilities
--------------------------------------------------------------------------------

-- | Transform the given file into a DAP 'Source'. The file may be modified:
--
--    * if the given filepath is absolute, it's returned unchanged
--    * if it is relative it's made absolute by prepending the current directory.
fileToSource :: AbsFilePath -> DebugAdaptor Source
fileToSource file = do
  let fullPath = unAbs file
  return defaultSource{sourcePath = Just (T.pack fullPath)}

-- | Generate fresh Int identifier.
getFreshId :: DebugAdaptor Int
getFreshId = do
  nid <- nextFreshId <$> getDebugSession
  updateDebugSession $ \s -> s { nextFreshId = nextFreshId s + 1 }
  pure nid
