module Main where

main :: IO ()
main = print (answer (error "boom"))

answer :: Int -> Int
answer x = const 42 x
