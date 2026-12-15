-- Recipe state preparation preserves the independent assertion payload.
{-# LANGUAGE ScopedTypeVariables, DeriveGeneric, DeriveAnyClass, DerivingStrategies, OverloadedStrings #-}
module Main (main) where

import Kyyn.Types.KnowledgeBase (Lifetime(..))
import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Aeson (Value(..))
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.KnowledgeBase (Recipe(..), RecipeId(..))
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import Kyyn.Types.Vocabulary (checkVocabulary)
import Kyyn.Types.StoredShape
import Kyyn.Evolution.Stored
import Kyyn.Evolution.Preparation
import Kyyn.Recipe.Internal (RecipeDefinition(..), RecipeType(..))

main :: IO ()
main = do
  state <- right (encodeStored False)
  vocabulary <- right (checkVocabulary (SchemaMetadata [] []) [])
  let working = Working vocabulary K.empty
      initial = Snapshot working
        [Fact (FactId "weekly") (StoredRecipe (OpenAgent Ordinary "old") (Just "Old.State") state)]
      reason = Rationale "Migrate weekly" []
      recipe = RecipeDefinition (OpenAgent Ordinary "new")
        (RecipeType "New.State" StoredBool Bool
          (\value -> case value of Bool result -> Right result; _ -> Left "expected boolean"))
      action = do
        migrateRecipe reason (RecipeId "weekly") recipe (Right . not)
        remembered <- readRecipeState (RecipeId "weekly")
        retireRecipe reason (RecipeId "weekly")
        pure remembered
  (remembered,removed,observations) <- right (runPlan action initial)
  assert "state change not visible" remembered
  assert "retirement changed assertions" (removed == Snapshot working [])
  assert "reads fabricate observations" (length observations == 2)
  assert "discontinuous steps" (case observations of
    [Observation _ _ _ a b,Observation _ _ _ c d] -> a == initial && b == c && d == removed
    _ -> False)
  assert "missing recipe accepted" (isLeft (runPlan action removed))
  assert "wrong state type accepted" (isLeft (runPlan
    (readRecipeState (RecipeId "weekly") :: Preparation () Integer) initial))

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
