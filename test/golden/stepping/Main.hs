module Main where

main :: IO ()
main = do
  putStrLn "start"
  case foo False undefined of
    1 ->  putStrLn "one"
    2 ->  putStrLn "two"
  putStrLn "end"

foo :: Bool -> Int -> Int
foo = \b x -> if b then 1 else 2
