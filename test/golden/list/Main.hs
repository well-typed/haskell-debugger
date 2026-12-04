import GHC.Stack.Annotation.Experimental
main :: IO ()
main = annotateStackStringIO "foo" (foo 1)

foo :: Int -> IO ()
foo n = do
  case n of
    1 -> putStrLn "one"
    _ -> putStrLn "other"
  print (n + 1)
