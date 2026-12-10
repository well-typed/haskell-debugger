{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE LambdaCase #-}
module GHC.Debugger.Script.REPL where

import Prelude hiding (break, print)
import GHC.Debugger.Interface.Messages
import qualified Data.Text as T
import Control.Monad.IO.Class
import Control.Monad.Reader

import Data.Text
import qualified Data.List as List
import Control.Monad.Catch as MC

import GHC.Debugger.Script.Monad

class REPLShow a where
  replShow :: a -> Script T.Text

  default replShow :: Show a => a -> Script T.Text
  replShow = pure . Data.Text.show

  replPrint :: REPLShow a => a -> Script ()
  replPrint x = do
    s <- replShow x
    l <- asks _output
    liftIO $ l $ Stdout s

instance REPLShow Int
instance REPLShow Integer

instance REPLShow () where
  replPrint m = m `seq` pure m
  replShow m = replPrint m >> pure T.empty

instance REPLShow a => REPLShow (IO a) where
  replPrint m = replPrint =<< liftIO m
  replShow m = replPrint m >> pure T.empty

instance REPLShow BreakFound
instance REPLShow Break
instance REPLShow DebuggeeThread

instance REPLShow a => REPLShow [a] where
  replShow xs = do
    ss <- mapM replShow xs
    pure $ T.pack "[" <> T.intercalate (T.pack ",") ss <> T.pack "]"

instance {-# OVERLAPPING #-} REPLShow String where
  replShow = pure . T.show

instance REPLShow BackTrace where
  replShow (Backtrace bt) = pure . T.show $ bt

instance REPLShow Value
instance REPLShow DebuggeeException

instance REPLShow EvalResult where
  replShow = \case
    EvalStopped b -> (T.pack "Stopped at breakpoint" <>) <$> showExceptionStop b
    EvalCompleted v -> pure $ T.pack v.val
    EvalException dbge -> pure $ T.pack dbge.val
    EvalAbortedWith s -> pure $ T.pack s

showExceptionStop :: Break -> Script T.Text
showExceptionStop Break{breakId = Just _} = pure T.empty
showExceptionStop Break{breakId = Nothing, breakThread} = do
  info <- MC.try @_ @NonFatalDebuggerError (sendSync (GetExceptionInfo breakThread)) >>= \case
    Right (GotExceptionInfo excInfo) -> pure $ renderExceptionInfo excInfo ++ "\n"
    _ -> pure ""
  loc <- MC.try @_ @NonFatalDebuggerError (sendSync (GetStacktrace breakThread)) >>= \case
    Right (GotStacktrace (Backtrace (frame:_))) -> pure $ renderSourceSpan frame.sourceSpan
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
