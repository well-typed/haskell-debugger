module Main where

import GHC.Debugger.View.Class

data V = V VarValue (Program VarFields)

instance DebugView V where
  debugValue (V v _) = v
  debugFields (V _ fs) = fs

value :: Program String -> V
value p = V (VarValue p True) (fields [])

withFields :: Program VarFields -> V
withFields = V (simpleValue "ok" True)

fields :: [(String, VarFieldValue)] -> Program VarFields
fields = pure . VarFields

one :: VarFieldValue
one = VarFieldValue (1 :: Int)

valueMethod, valueProgram, valuePure, valueAp, valueCond, valueThunk, valueUntaken :: V
valueMethod  = V (error "valueMethod") (fields [])
valueProgram = value (error "valueProgram")
valuePure    = value (pure (error "valuePure"))
valueAp      = value (pure (error "valueAp") <*> pure "x")
valueCond    = value (ifP (pure (error "valueCond")) (pure "yes") (pure "no"))
valueThunk   = value (ifP (isThunk (error "valueThunk" :: Int)) (pure "thunk") (pure "evaluated"))
valueUntaken = value (ifP (pure True) (pure "taken") (error "valueUntaken"))

fieldsMethod, fieldsPure, fieldsAp, fieldsThunk, fieldsTail, fieldsLabel, fieldsValue :: V
fieldsMethod = withFields (error "fieldsMethod")
fieldsPure   = withFields (pure (error "fieldsPure"))
fieldsAp     = withFields (pure (error "fieldsAp") <*> pure ())
fieldsThunk  = withFields (ifP (isThunk (error "fieldsThunk" :: Int)) (fields [("thunk", one)]) (fields []))
fieldsTail   = withFields (fields (("x", one) : error "fieldsTail"))
fieldsLabel  = withFields (fields [(error "fieldsLabel", one)])
fieldsValue  = withFields (fields [("x", VarFieldValue (Just (error "fieldsValue" :: Int)))])

main :: IO ()
main = putStrLn "done"
