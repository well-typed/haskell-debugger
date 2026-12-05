{-# LANGUAGE Haskell2010 #-}
{-# LANGUAGE Safe #-}
module Main (main) where

import Utils (fib)

main :: IO ()
main = print (fib 10)
