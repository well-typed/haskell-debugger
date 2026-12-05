module Main (main) where

import Control.Monad (replicateM_)
import Data.IORef
import System.IO.Unsafe (unsafePerformIO)

main :: IO ()
main = do
  replicateM_ 3 $ do
    putStrLn "tick"
  putStrLn "done"
  ns <- sequence [nextId, nextId, nextId]
  print ns
  loopWhere
  putStrLn "end"

-- A loop that runs a where-bound action of a top-level binding.
loopWhere :: IO ()
loopWhere = replicateM_ 3 act
  where
    act =
      putStrLn "where"

-- An IO action that hides a counter, so each run returns the next number.
{-# NOINLINE nextId #-}
nextId :: IO Int
nextId = unsafePerformIO $ do
  r <- newIORef 0
  pure (atomicModifyIORef' r (\n -> (n + 1, n)))
