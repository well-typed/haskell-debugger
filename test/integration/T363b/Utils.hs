-- No Safe pragma: GHC must infer that this module is safe. Haskell2010 turns
-- off GeneralizedNewtypeDeriving (on in GHC2021), which stops the inference.
{-# LANGUAGE Haskell2010 #-}
module Utils (fib) where

fib :: Int -> Int
fib n = if n < 2 then n else fib (n - 1) + fib (n - 2)
