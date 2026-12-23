{-# LANGUAGE OverloadedStrings #-}
module RecipeTests (main) where

import Kyyn.Mandate (Caller(..))
import Control.Monad (unless)
import Kyyn.Recipe
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Schema (entityLiteral)

main :: IO ()
main = do
  let request = RecipeInput Operator ("root" :: String) True (3 :: Int)
      check label ok = unless ok (fail label)
  case request of
    RecipeInput who root input state -> do
      check "caller is supplied separately" (who == Operator)
      check "caller input stays separate from state" (root == "root" && input && state == 3)
      let result = RecipeProposal [] (state + 1) :: RecipeProposal (AssertionEdit String) Int
      check "state-only proposals need no assertion edits" (result == RecipeProposal [] 4)
  let rationale = Rationale "Record the result" []
      assertion = Assert (entityLiteral "one") ("done" :: String)
      proposal = RecipeProposal [ProposedStep rationale [assertion]] ()
  check "stateless recipes carry unit state"
    (proposal == RecipeProposal [ProposedStep rationale [assertion]] ())
