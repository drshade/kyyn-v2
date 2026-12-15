{-# LANGUAGE RankNTypes, OverloadedStrings, DataKinds, TypeApplications, DeriveGeneric #-}
module EditTests (main) where

import GHC.Generics (Generic)
import Kyyn.Evolution
import Kyyn.Edit.Internal (execStateT)
import Kyyn.Types.Diagnostic (errorDiagnostic)

data Todo = Todo { title :: String, priority :: Integer } deriving (Eq, Show, Generic)
priorityLens :: Lens' Todo Integer
priorityLens = field @"priority"

main :: IO ()
main = do
  let refusal = [errorDiagnostic "test" "Refused"]
      input = Todo "Draft" 1
      action = assigning priorityLens 2
  assert "failure discards earlier changes and stops" $
    execStateT (do action; _ <- refuse refusal; error "ran after refusal") input == Left (EvolutionFailure refusal)
  let t = Todo "Test" 3
  assert "get-put" (set priorityLens (view priorityLens t) t == t)
  assert "put-get" (view priorityLens (set priorityLens 7 t) == 7)
  assert "put-put" (set priorityLens 8 (set priorityLens 7 t) == set priorityLens 8 t)
  let nested :: Lens' (Todo,Bool) Todo
      nested = lens fst (\(_,flag) value -> (value,flag))
  assert "zoom and composition" (execStateT (zoom nested (modifying priorityLens (+ 1))) (t,True) ==
    execStateT (modifying (nested . priorityLens) (+ 1)) (t,True))
  assert "type-changing optics" (over pairFirst show ((7 :: Integer),True) == ("7",True))
  putStrLn "State edits and composable optics passed."

pairFirst :: Lens (a,c) (b,c) a b
pairFirst = lens fst (\(_,other) value -> (value,other))

assert :: String -> Bool -> IO ()
assert _ True = pure ()
assert message False = fail message
