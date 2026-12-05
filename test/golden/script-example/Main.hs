module Main where

import Data.List (foldl')
import System.Environment (getArgs)

-- | Each argument is a transaction: "+N" deposits N, "-N" withdraws N,
-- "%N" charges an N percent fee.
apply :: Int -> String -> Int
apply bal ('+':n) = bal + read n
apply bal ('-':n) = bal - read n
apply bal ('%':n) = bal - bal * read n `div` 10
apply _   t       = error ("bad transaction: " ++ t)

checked :: Int -> Int
checked bal
  | bal < 0   = error ("negative balance: " ++ show bal)
  | otherwise = bal

step :: Int -> String -> Int
step bal t = checked (apply bal t)

main :: IO ()
main = do
  txs <- getArgs
  print (foldl' step 100 txs)
