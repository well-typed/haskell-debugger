{-# LANGUAGE CPP #-}
-- | Tests for the @haskell-debugger-script@ unit, which gets compiled in memory
-- in the user's session (see 'addInMemoryDebuggerScriptUnit').
module Test.ScriptUnit (scriptUnitTests) where

import Data.List (stripPrefix)
import Data.Maybe (mapMaybe)
import Data.Version (showVersion)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath ((</>), (<.>), takeDirectory)
import System.Info (fullCompilerVersion)
import System.IO
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess, readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

#if MIN_VERSION_ghc(10,0,0)
import GHC.Unit.Module.Name
#else
import GHC
#endif
import GHC.Data.StringBuffer (StringBuffer, lexemeToString, len)
import GHC.Debugger.Session.Builtin (debuggerScriptModules, debuggerScriptUnitDeps)

scriptUnitTests :: TestTree
scriptUnitTests =
  testGroup "Script unit"
    [ testCase "compiles with only the global package db" compilesWithGlobalDb
    ]

-- | Compile the embedded 'debuggerScriptModules' (i.e. exactly what gets
-- loaded at runtime) seeing only the global package db and, of that, only
-- @base@ and 'debuggerScriptUnitDeps'.
compilesWithGlobalDb :: Assertion
compilesWithGlobalDb = do
  ghc <- projectCompiler
  withSystemTempDirectory "hdb-script-unit" $ \tmp -> do
    let srcDir = tmp </> "src"
    mapM_ (writeModule srcDir) debuggerScriptModules
    let args =
          [ "-fno-code", "-outputdir", tmp </> "out"
          , "-package-env", "-", "-clear-package-db", "-global-package-db"
          , "-hide-all-packages"
          ]
          ++ concat [ ["-package", p] | p <- "base" : debuggerScriptUnitDeps ]
          ++ [ "-i" ++ srcDir ]
          ++ map (moduleNameString . fst) debuggerScriptModules
    (code, out, err) <- readProcessWithExitCode ghc args ""
    case code of
      ExitSuccess   -> pure ()
      ExitFailure _ -> assertFailure $
        "The script unit doesn't compile with only the global package db and "
        ++ "debuggerScriptUnitDeps:\n" ++ out ++ err

writeModule :: FilePath -> (ModuleName, StringBuffer) -> IO ()
writeModule srcDir (mn, contents) = do
  let file = srcDir </> moduleNameSlashes mn <.> "hs"
  createDirectoryIfMissing True (takeDirectory file)
  withFile file WriteMode $ \h -> do
    hSetEncoding h utf8
    hPutStr h (lexemeToString contents (len contents))

-- | The compiler of the cabal project the tests are run from.
-- We use `cabal path` and verify the version matches `System.Info.fullCompilerVersion`.
projectCompiler :: IO FilePath
projectCompiler = do
  out <- readProcess "cabal" ["path", "-v0"] ""
  ghc <- case mapMaybe (stripPrefix "compiler-path: ") (lines out) of
    [p] -> pure p
    _   -> assertFailure ("No compiler-path in `cabal path` output:\n" ++ out)
  version <- takeWhile (/= '\n') <$> readProcess ghc ["--numeric-version"] ""
  let expected = showVersion fullCompilerVersion
  assertEqual
    ("Version of the project compiler " ++ ghc ++ " (from `cabal path`) vs. the one which built the test suite."
      ++ " If you passed -w, use with-compiler in cabal.project.local instead.")
    expected version
  pure ghc
