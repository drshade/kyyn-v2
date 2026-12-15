{-# LANGUAGE OverloadedStrings #-}
-- Private structural snapshot transport for the pure evolution adapter.
module Kyyn.Runtime.Snapshot (encodeRecipes, decodeRecipes) where

import qualified Data.Text as Text
import Data.List (nub)
import Control.Monad (unless)
import Kyyn.Evolution.Stored
import Kyyn.Types.SnapshotWire
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..), parseRecipeId, Recipe(..), FlowEntryRef(..))

encodeRecipes :: [NamedRecipe StoredRecipe] -> Either String [(Text.Text,RecipeWire)]
encodeRecipes recipes = traverse (\(NamedRecipe (RecipeId name) (StoredRecipe method selected value)) -> do
    definition <- case (method,selected) of
      (OpenAgent lifetime instructions,Just stateType) -> Right (OpenWire lifetime instructions stateType)
      (ClosedAgent lifetime (FlowEntryRef flow),Nothing) -> Right (ClosedWire lifetime flow)
      _ -> Left "Invalid recipe definition in snapshot"
    pure (name,RecipeWire definition (encode value))) recipes
  where encode (RecordedValue shape value) = ValueWire shape value

decodeRecipes :: [(Text.Text,RecipeWire)] -> Either String [NamedRecipe StoredRecipe]
decodeRecipes recipes = do
  unique "recipes" (map fst recipes)
  traverse (\(identity,RecipeWire definition value) -> do
    ident <- either (Left . Text.unpack) Right (parseRecipeId identity)
    let recipe = case definition of
          OpenWire lifetime instructions name -> StoredRecipe (OpenAgent lifetime instructions) (Just name) (decode value)
          ClosedWire lifetime name -> StoredRecipe (ClosedAgent lifetime (FlowEntryRef name)) Nothing (decode value)
    pure (NamedRecipe ident recipe)) recipes
  where decode (ValueWire shape value) = RecordedValue shape value

unique :: Eq a => String -> [a] -> Either String ()
unique label values = unless (length values == length (nub values)) (Left ("Duplicate " ++ label))
