-- | Multiple home unit tests ported from the NodeJS integration testsuite.
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Test.Integration.MultiHomeUnit (multiHomeUnitTests) where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson.Types (parseMaybe, withObject, (.:))
import DAP (Breakpoint(..), StoppedEventReason(..))
import Test.DAP
import Test.DAP.Messages.Parser (Response(..))
import Test.Tasty
import Test.Tasty.HUnit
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
    [ testCase "should stop at break-point in a package outside the project root (#422)" outsideProjectRootBP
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

-- The project root is T422/proj and its cabal.project has `packages: . ../lib`.
-- GHC knows Lib.hs as proj/../lib/src/Lib.hs, but an editor sends the path without `..`.
outsideProjectRootBP :: Assertion
outsideProjectRootBP = withCommonSetup (\test_dir -> do
  let cfg = mkLaunchConfig (test_dir </> "proj") "app/Main.hs"
  _ <- sync $ launchWith cfg
  waitFiltering_ EventTy "initialized"
  Response{responseBody = Just body} <- sync $ setLineBreakpoints test_dir "lib/src/Lib.hs" [5]
  -- Check the response first: without the fix, the program runs to the end and the test only times out.
  liftIO $ (map breakpointVerified <$> parseMaybe (withObject "body" (.: "breakpoints")) body) @?= Just [True]
  _ <- sync configurationDone
  assertStoppedLocation StoppedEventReasonBreakpoint 5
  ) "T422"
