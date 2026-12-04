module Main where

import Control.Concurrent
import GHC.Conc (labelThread)

main :: IO ()
main = do
  done <- newEmptyMVar
  worker <- forkIO (takeMVar done)
  labelThread worker "worker"
  putMVar done ()
  putStrLn "done"
