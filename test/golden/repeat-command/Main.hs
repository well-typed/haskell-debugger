import GHC.Stack.Annotation.Experimental

main :: IO ()
main =
  annotateStackStringIO "outer" $
    annotateStackStringIO "inner" $
      foo 1

foo :: Int -> IO ()
foo n = do
  print n
  print (n + 1)
  print (n + 2)
