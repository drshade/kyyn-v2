-- Pure recipe/assertion state focusing and common evolution observation/failure laws.
-- Pure recipe edits; no persistence or generated workspace API.
{-# LANGUAGE OverloadedStrings #-}
module RecipeEditTests (main) where

import Kyyn.Evolution
import Kyyn.Recipe (RecipeEdit, editAssertions, getRecipeState,
  putRecipeState, modifyRecipeState)
import Kyyn.Edit.Internal (execStateT)
import Kyyn.Types.Diagnostic (errorDiagnostic)

data Root = Root String deriving (Eq, Show)
data ReviewState = ReviewState [String] deriving (Eq, Show)


main :: IO ()
main = do
  let before = Root "Draft"
      state = ReviewState ["email-1"]
      action :: RecipeEdit Root ReviewState ()
      action = do
        ReviewState seen <- getRecipeState
        editAssertions $ put (Root "Ready")
        putRecipeState (ReviewState (seen ++ ["email-2"]))
        modifyRecipeState (\(ReviewState ids) -> ReviewState (ids ++ ["email-3"]))
      after = Root "Ready"
      next = ReviewState ["email-1", "email-2", "email-3"]
      pair = (before, state)
  assert "assertion and recipe edits compose" (execStateT action pair == Right (after, next))
  assert "state read preserves both values" (execStateT getRecipeState pair == Right pair)
  assert "state-only edit preserves assertions"
    (execStateT (putRecipeState next) pair == Right (before, next))
  assert "assertion-only edit preserves state"
    (execStateT (editAssertions (put after)) pair == Right (after, state))
  assert "stateless recipe uses unit"
    (execStateT (editAssertions (put after) >> putRecipeState ()) (before, ()) == Right (after, ()))
  assert "focused edit returns its result" $
    execStateT (do
      old <- editAssertions get
      editAssertions (put after)
      editAssertions (put old)) pair == Right pair
  let refusal = [errorDiagnostic "recipe.test-refused" "Refused"]
      failure = EvolutionFailure refusal
  assert "assertion refusal discards earlier state edit" $
    execStateT (putRecipeState next >> editAssertions (refuse refusal)) pair == Left failure
  assert "state refusal discards earlier assertion edit" $
    execStateT (editAssertions (put after) >> refuse refusal) pair == Left failure
  putStrLn "Recipe state focusing and shared evolution semantics passed."

assert :: String -> Bool -> IO ()
assert _ True = pure ()
assert label False = fail label
