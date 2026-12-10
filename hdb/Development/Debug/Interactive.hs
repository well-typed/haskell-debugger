{-# LANGUAGE LambdaCase, RecordWildCards, ScopedTypeVariables #-}

module Development.Debug.Interactive where

import Data.Char (isDigit, isSpace)
import Data.List (intercalate)
import System.IO
import System.Exit
import System.Directory
import System.FilePath ((</>))
import System.Console.Haskeline
import Control.Monad.RWS
import Options.Applicative

import Development.Debug.Session.Setup
import Development.Debug.ScriptRuntime

import Colog.Core

import GHC.Debugger.Monad
import GHC.Debugger hiding (Command, Break)
import Control.Monad
import GHC.Debugger.Script (DebugExecutionArgs(..))
import GHC.Debugger.Data.Supervisor
import Control.Exception (displayException, IOException, try)

data RunContext = RunContext
  { runLastCommand :: Maybe String
    -- ^ Repeated on empty input, see 'repeatable'
  , pendingInput :: [String]
    -- ^ Lines to read before asking the user
  }

-- | Interactive debugging monad
type InteractiveDM a = InputT (RWST ScriptRuntime () RunContext IO) a

-- | Run it
runIDM :: LogAction IO InteractiveLog -> Supervisor
       -> String   -- ^ entryPoint
       -> FilePath -- ^ entryFile
       -> [String] -- ^ entryArgs
       -> [String] -- ^ extraGhcArgs
       -> Maybe FilePath
       -> RunDebuggerSettings
       -> InteractiveDM a
       -> IO a
runIDM logger sup runEntryPoint runEntryFile runArgs extraGhcArgs cradleFile runConf act = do
  projectRoot <- mkAbsolute <$> getCurrentDirectory

  let entryFile = projectRoot /> runEntryFile

  entryFileExists <- doesFileExist (unAbs entryFile)
  unless entryFileExists $
    exitWithMsg $ "Entry file \"" ++ unAbs entryFile ++ "\" does not exist or is a directory."

  let dbgRunConf = DebugRunnerConf (unAbs projectRoot) (unAbs entryFile) extraGhcArgs cradleFile
  let entryPoint
        | runEntryPoint == "main" = MainEntry Nothing
        | otherwise            = FunctionEntry runEntryPoint
  let dbgExecArgs = DebugExecutionArgs {..}
  scriptRuntime <- initScriptRuntime logger sup dbgRunConf runConf dbgExecArgs
  historyDir <- getXdgDirectory XdgState "hdb"
  createDirectoryIfMissing True historyDir
  let settings = (setComplete noCompletion defaultSettings)
        { historyFile = Just (historyDir </> "history") }
  sessionInput <- readSessionFile (unAbs (projectRoot /> ".hdb-session"))
  fst <$> evalRWST (runInputT settings act)
                   scriptRuntime
                   (RunContext { runLastCommand = Nothing, pendingInput = sessionInput })

-- | The non-blank lines of the file, if it exists.
readSessionFile :: FilePath -> IO [String]
readSessionFile fp = do
  exists <- doesFileExist fp
  if exists
    then readScriptFile fp
    else pure []

-- | The non-blank lines of the file.
readScriptFile :: FilePath -> IO [String]
readScriptFile fp = filter (not . all isSpace) . lines <$> readFile' fp

-- | Run the interactive command-line debugger
debugInteractive :: InteractiveDM ()
debugInteractive = withInterrupt loop
  where
    loop = handleInterrupt loop $ do
      getInput >>= \case
        Nothing -> exit
        Just "" -> lift (gets runLastCommand) >>= mapM_ run
        Just input -> do
          lift $ modify (\c -> c { runLastCommand = input <$ guard (repeatable input) })
          run input
      loop
    run input = parseCmd input >>= \case
      Nothing -> pure ()
      Just Exit -> exit
      Just (Do cmd) -> interpretCmd cmd
    exit = outputStrLn "Exiting..." >> liftIO (exitWith ExitSuccess)

-- | Commands which an empty input repeats.
repeatable :: String -> Bool
repeatable input = case words input of
  [w] -> w `elem` ["next", "step", "finish", "continue"]
  [w, n] -> w `elem` ["up", "down"] && all isDigit n
  _ -> False

-- | Read a line, or the lines between @:{@ and @:}@ joined with newlines.
getInput :: InteractiveDM (Maybe String)
getInput = readLine "(hdb) " >>= \case
  Just ":{" -> fmap (intercalate "\n") <$> block
  input -> pure input
  where
    block = readLine "(hdb)| " >>= \case
      Nothing   -> pure Nothing
      Just ":}" -> pure (Just [])
      Just l    -> fmap (l :) <$> block

-- | Take a pending line, or read one from the user.
readLine :: String -> InteractiveDM (Maybe String)
readLine prompt = lift (gets pendingInput) >>= \case
  l : ls -> Just l <$ lift (modify (\c -> c { pendingInput = ls }))
  []     -> getInputLine prompt

interpretCmd :: Either ReplCommand ScriptCommand -> InteractiveDM ()
interpretCmd = \case
  Right scmd -> send scmd
  Left (Print s) -> send $ ScriptCommand $ "print " ++ show s
  Left Break{..} -> send $ ScriptCommand $ unwords
    [ "breakWithOpts", breakpointExpr brk
    , "BreakOpts {"
      ++ "breakHitCount = (" ++ show hitCount ++ "), "
      ++ "breakCondition = (" ++ show condition ++ "), "
      ++ "breakLogMessage = (" ++ show logMessage ++ ")}" ]
  Left (DeleteBP bp) -> send $ ScriptCommand $ "deleteWith " ++ breakpointExpr bp
  Left (Source fp) -> liftIO (try (readScriptFile (unAbs fp))) >>= \case
    Left (e :: IOException) -> outputStrLn (displayException e)
    Right ls -> lift $ modify (\c -> c { pendingInput = ls ++ pendingInput c })
  where
    send scmd = do
      ScriptRuntime{..} <- lift ask
      liftIO $ sendScriptCommand scmd

-- 'AbsFilePath' shows as a 'String' literal, so we can't use 'show'.
breakpointExpr :: Breakpoint -> String
breakpointExpr bp = "(" ++ expr ++ ")"
  where
    expr = case bp of
      ModuleBreak{..} -> unwords
        [ "ModuleBreak", "(mkAbsolute " ++ show (unAbs path) ++ ")"
        , show lineNum, "(" ++ show columnNum ++ ")" ]
      FunctionBreak{..} -> "FunctionBreak " ++ show function
      OnExceptionsBreak -> "OnExceptionsBreak"
      OnUncaughtExceptionsBreak -> "OnUncaughtExceptionsBreak"

--------------------------------------------------------------------------------
-- Command parser
--------------------------------------------------------------------------------

-- TODO: adapt to a QuasiQuote ?
breakpointParser :: AbsFilePath -> Parser Breakpoint
breakpointParser root =
  ( ModuleBreak
  <$> argument ((root />) <$> str)
      ( metavar "PATH" -- todo: accept module breaks using module name
     <> help "Path to module to break at" )
  <*> argument auto
      ( metavar "LINE_NUM"
     <> help "The line number to break at" )
  <*> optional (argument auto
      ( metavar "COLUMN_NUM"
     <> help "The column number to break at" ))
  )
  <|>
  ( FunctionBreak
    <$> option str
      ( long "name"
     <> short 'n'
     <> metavar "FUNCTION_NAME"
     <> help "Set a breakpoint using the function name" )
  )
  <|>
  ( flag' OnExceptionsBreak ( long "exceptions" )
  )
  <|>
  ( flag' OnUncaughtExceptionsBreak ( long "error" )
  )

conditionalBreakParser :: Parser (Maybe String)
conditionalBreakParser =
  optional (option str
    ( long "condition"
   <> metavar "CONDITION"
   <> help "Only stop when CONDITION evaluates to True" ))

hitCountBreakParser :: Parser (Maybe Int)
hitCountBreakParser =
  optional (option auto
    ( long "hit"
   <> metavar "N:INT"
   <> help "Ignore first N:INT times this breakpoint is hit" ))

data OrExit a = Do a | Exit

-- | TODO: handle this as part of issue #144
logMessageParser :: Parser (Maybe String)
logMessageParser = pure Nothing

-- | Parse command line arguments
parseCmd :: String -> InteractiveDM (Maybe (OrExit (Either ReplCommand ScriptCommand)))
parseCmd input = do
  opts <- lift $ asks debugExecutionArgs
  case execParserPure parserPrefs (cmdParserInfo opts) (words input) of
    Success Exit -> pure $ Just Exit
    Success (Do cmd) -> pure $ Just $ Do $ Left cmd
    Failure _bad ->
      -- TODO: debug log bad or figure out how to integrate it as error.
      pure $ Just $ Do $ Right $ ScriptCommand input
    _ -> outputStrLn "Unsupported command parsing mode" >> pure Nothing

parserPrefs :: ParserPrefs
parserPrefs = prefs (disambiguate <> showHelpOnError <> showHelpOnEmpty)

data ReplCommand
  = Print String
  | Break
    { brk :: Breakpoint
    , hitCount :: Maybe Int
      -- ^ Stop after N hits (if @isJust condition@, count down only when @eval condition == True@)
    , condition :: Maybe String
      -- ^ Stop if condition evaluates to True
    , logMessage :: Maybe String
      -- ^ Log only if @condition@ (and @hitCondition@ when supported) are @True@.
    }
  | DeleteBP Breakpoint
  | Source AbsFilePath

-- | Combined parser for 'ReplCommand'
cmdParser :: DebugExecutionArgs -> Parser (OrExit ReplCommand)
cmdParser opts = hsubparser
   (
    Options.Applicative.command "delete"
    ( info (Do . DeleteBP <$> breakpointParser (projectRoot opts))
      ( progDesc "Delete a breakpoint" ) )
  <>
    Options.Applicative.command "print"
    ( info (Do . Print . unwords <$> many (argument str ( metavar "EXPRESSION"
     <> help "Expression to evaluate in the current context" )))
      ( progDesc "Evaluate an expression in the current context" ) )
  <>
    Options.Applicative.command "exit"
    ( info (pure Exit)
      ( progDesc "Terminate and exit the debugger session" ) )
  <> Options.Applicative.command "break"
    ( info (Do <$> (Break <$> breakpointParser (projectRoot opts) <*> hitCountBreakParser <*> conditionalBreakParser <*> logMessageParser))
      ( progDesc "Set a breakpoint" ) )
  <> Options.Applicative.command "source"
    ( info (Do . Source <$> argument ((projectRoot opts />) <$> str)
        ( metavar "FILE" <> help "File with one command per line" ))
      ( progDesc "Run the commands in FILE, as if typed at the prompt" ) )
  )

-- | Main parser info
cmdParserInfo :: DebugExecutionArgs -> ParserInfo (OrExit ReplCommand)
cmdParserInfo opts = info (cmdParser opts) fullDesc

