{-# LANGUAGE TemplateHaskell #-}
module Helper where

import Control.Concurrent
import Data.Function
import Language.Haskell.TH
import System.Directory

-- Block in TH waiting for the stdout handle to be closed by the test driver
-- before we start compiling
fmap (const []) $ runIO $ fix $ \wait -> do
  closed <- doesFileExist "closed"
  if closed then writeFile "waited" "" else threadDelay 10000 >> wait

greet :: String -> IO ()
greet name = putStrLn ("Hello, " ++ name ++ "!")
