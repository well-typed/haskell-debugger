module Main (main) where

import Control.Monad (replicateM_)

main :: IO ()
main = do
  replicateM_ 3 $ do
    putStrLn "tick"
  putStrLn "done"
