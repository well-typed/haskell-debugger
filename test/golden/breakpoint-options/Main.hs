module Main where

main :: IO ()
main = mapM_ step [1 .. 5 :: Int]

step :: Int -> IO Int
step i = do
  putStrLn ("step " ++ show i)
  putStrLn ("done " ++ show i)
  pure (i * 10)
