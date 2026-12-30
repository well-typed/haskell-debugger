module Main where

import Control.Exception

main :: IO ()
main = print (answer (toException (ErrorCall (error "boom"))))

answer :: SomeException -> Int
answer e = const 42 e
