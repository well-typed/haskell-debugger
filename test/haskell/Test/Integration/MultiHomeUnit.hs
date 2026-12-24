-- | Multiple home unit tests ported from the NodeJS integration testsuite.
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Test.Integration.MultiHomeUnit (multiHomeUnitTests) where

import Control.Monad.IO.Class (liftIO)
import DAP (Source(..), StackFrame(..))
import qualified Data.Text as T
import Test.DAP
import Test.Tasty
import Test.Tasty.HUnit
import System.Directory (createDirectoryLink, renameDirectory)
import System.FilePath ((</>))
#ifdef mingw32_HOST_OS
import Test.Tasty.ExpectedFailure
#endif

multiHomeUnitTests :: TestTree
multiHomeUnitTests =
#ifdef mingw32_HOST_OS
  ignoreTestBecause "Needs to be fixed for Windows (#199)" $
#endif
  testGroup "DAP.Integration.MultiHomeUnit" $
    [testGroup dirname [ testCase "should run program to the end" $ runToTheEnd dirname
    , testCase "should stop at break-point in the same home unit" $ sameHomeUnitBP dirname
    , testCase "should stop at break-point in different home unit 1" $ otherHomeUnitBP1 dirname
    , testCase "should stop at break-point in different home unit 2" $ otherHomeUnitBP2 dirname
    ] |
    dirname <- ["cabal-mhu1","T38"]
    ] ++
    [ testCase "should stop at break-point in a package outside the project root (#422)" $ outsideProjectRootBP "T422"
    , testCase "should run an entry file given with .. in its path (#422)" $ dotdotEntryFile "T422"
    , testCase "should stop at break-point when the project root is a symlink" $ symlinkedRootBP "cabal-mhu1"
    , testCase "should stop at break-point in a source folder that is a symlink" $ symlinkedSourceDirBP "cabal-mhu1"
    ]

withCommonSetup :: (FilePath -> TestDAP ()) -> String -> Assertion
withCommonSetup test dirname =
  withTestDAPServer ("test/integration" </> dirname) [] $ \test_dir server ->
    withTestDAPServerClient server $ do
      test test_dir
      disconnect

runToTheEnd :: String -> Assertion
runToTheEnd = withCommonSetup $ \test_dir -> do
  let cfg = mkLaunchConfig test_dir "bar/app/Main.hs"
  runToEnd cfg

sameHomeUnitBP :: String -> Assertion
sameHomeUnitBP = withCommonSetup $ \test_dir -> do
  let cfg = mkLaunchConfig test_dir "bar/app/Main.hs"
  hitBreakpointWith cfg 8

otherHomeUnitBP1 :: String -> Assertion
otherHomeUnitBP1 = withCommonSetup $ \test_dir -> do
  -- Use bar/app/Main.hs as the entry file; set a breakpoint in a
  -- *different* home unit (bar/src/Bar.hs).
  let cfg = mkLaunchConfig test_dir "bar/app/Main.hs"
  hitBreakpointIn cfg "bar/src/Bar.hs" 8

otherHomeUnitBP2 :: String -> Assertion
otherHomeUnitBP2 = withCommonSetup $ \test_dir -> do
  let cfg = mkLaunchConfig test_dir "bar/app/Main.hs"
  hitBreakpointIn cfg "foo/src/Foo.hs" 6

-- GHC knows this Lib.hs as proj/../lib/src/Lib.hs
outsideProjectRootBP :: String -> Assertion
outsideProjectRootBP = withCommonSetup $ \test_dir -> do
  let cfg = mkLaunchConfig (test_dir </> "proj") "app/Main.hs"
  stopsAt cfg (test_dir </> "lib/src/Lib.hs") 5

dotdotEntryFile :: String -> Assertion
dotdotEntryFile = withCommonSetup $ \test_dir ->
  runToEnd $ mkLaunchConfig (test_dir </> "proj") "../proj/app/Main.hs"

symlinkedRootBP :: String -> Assertion
symlinkedRootBP = withCommonSetup $ \test_dir -> do
  let root = test_dir </> "link"
  liftIO $ createDirectoryLink "." root
  stopsAt (mkLaunchConfig root "bar/app/Main.hs") (root </> "foo/src/Foo.hs") 6

-- GHC keeps this symlink in the path
symlinkedSourceDirBP :: String -> Assertion
symlinkedSourceDirBP = withCommonSetup $ \test_dir -> do
  liftIO $ do
    renameDirectory (test_dir </> "foo/src") (test_dir </> "foo-src")
    createDirectoryLink "../foo-src" (test_dir </> "foo/src")
  stopsAt (mkLaunchConfig test_dir "bar/app/Main.hs") (test_dir </> "foo/src/Foo.hs") 6

-- | Stop at the breakpoint, with the same path reported back
stopsAt :: LaunchConfig -> FilePath -> Int -> TestDAP ()
stopsAt cfg file line = do
  hitBreakpointIn cfg file line
  frame:_ <- stackTrace =<< getCurrentActiveThread
  liftIO $ (sourcePath =<< stackFrameSource frame) @?= Just (T.pack file)
