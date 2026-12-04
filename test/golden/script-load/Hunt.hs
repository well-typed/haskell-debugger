{-# LANGUAGE LambdaCase #-}
module Hunt where

import Prelude hiding (break, print)
import Data.Char (toUpper)
import GHC.Debugger.Script

data Outcome = Finished | Crashed
  deriving Show

instance REPLShow Outcome

outcome :: Script Outcome
outcome = run >>= \case
  ExceptionThrown _ -> pure Crashed
  _ -> pure Finished

-- | Needs the @REPLShow [a]@ instance from "GHC.Debugger.Script".
outcomes :: Int -> Script ()
outcomes n = replPrint =<< sequence (replicate n outcome)

shout :: String -> String
shout = map toUpper
