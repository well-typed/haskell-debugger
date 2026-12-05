module Unlinkable where

foreign import ccall "hdb_no_such_symbol" missing :: IO ()
