import System.Environment (getArgs)
import System.Exit

main :: IO ()
main = do
  [code] <- map read <$> getArgs
  exitWith (if code == 0 then ExitSuccess else ExitFailure code)
