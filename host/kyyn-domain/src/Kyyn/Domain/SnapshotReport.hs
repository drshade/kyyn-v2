-- | Reports retain inferred stored types and values, without an old Root contract.
module Kyyn.Domain.SnapshotReport
  ( StepOrigin(..), SnapshotStep(..), SnapshotChange(..)
  , AssertionChange(..), assertionChanges, changesFor, snapshotChanges, recipeChanges
  ) where

import Data.List (nub, sort)
import Kyyn.Domain.StoredSnapshot
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Evolution (Rationale)
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..))

data StepOrigin = Authored | TargetProjection deriving (Eq, Show)
data SnapshotStep = SnapshotStep StepOrigin Rationale [SnapshotChange] deriving (Eq, Show)
data SnapshotChange
  = KnowledgeChange AssertionChange
  | SnapshotRecipeChange RecipeId (Maybe RecordedRecipe) (Maybe RecordedRecipe)
  deriving (Eq, Show)

data AssertionChange = Withdrawn K.Assertion | Asserted K.Assertion deriving (Eq,Show)

assertionChanges :: K.Knowledge -> K.Knowledge -> [SnapshotChange]
assertionChanges before after = map (KnowledgeChange . Withdrawn) removed ++ map (KnowledgeChange . Asserted) added
  where K.Changes removed added = K.difference before after

-- Preserve every step position. An absent observation never supplies a reason.
changesFor :: K.EntityId -> K.AttributeId -> [SnapshotStep] -> [(Int,Rationale,[AssertionChange])]
changesFor e a steps =
  [(position,why,selected) | (position,SnapshotStep _ why changes) <- zip [1..] steps,
    let selected = [c | KnowledgeChange c <- changes, matches c], not (null selected)]
  where
    matches (Withdrawn row) = same row
    matches (Asserted row) = same row
    same (K.Assertion s p _) = (s,p) == (e,a)

snapshotChanges :: StoredSnapshot -> StoredSnapshot -> [SnapshotChange]
snapshotChanges (StoredSnapshot old before) (StoredSnapshot new after) =
  assertionChanges old new ++ recipeChanges before after

recipeChanges :: [NamedRecipe RecordedRecipe] -> [NamedRecipe RecordedRecipe] -> [SnapshotChange]
recipeChanges oldRecipes newRecipes =
  [SnapshotRecipeChange name old new | name <- keys earlierRecipes laterRecipes,
    let old = lookup name earlierRecipes, let new = lookup name laterRecipes, not (sameRecipe old new)]
  where
    earlierRecipes = [(name,value) | NamedRecipe name value <- oldRecipes]
    laterRecipes = [(name,value) | NamedRecipe name value <- newRecipes]

keys :: Ord key => [(key,a)] -> [(key,b)] -> [key]
keys before after = sort (nub (map fst before ++ map fst after))

sameValue :: Maybe RecordedValue -> Maybe RecordedValue -> Bool
sameValue (Just (RecordedValue oldShape old)) (Just (RecordedValue newShape new)) =
  case (storageShape oldShape,storageShape newShape) of
    (Right before,Right after) -> before == after && old == new
    _ -> False
sameValue before after = before == after

sameRecipe :: Maybe RecordedRecipe -> Maybe RecordedRecipe -> Bool
sameRecipe (Just (RecordedRecipe before old)) (Just (RecordedRecipe after new)) =
  before == after && sameValue (Just old) (Just new)
sameRecipe before after = before == after
