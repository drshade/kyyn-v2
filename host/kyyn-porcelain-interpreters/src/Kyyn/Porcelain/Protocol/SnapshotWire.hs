module Kyyn.Porcelain.Protocol.SnapshotWire (encodeSnapshotWire) where

import Data.List (sortOn)
import qualified Data.Text as Text
import Kyyn.Domain.StoredSnapshot
import Kyyn.Domain.Recipe (RecipeDefinition(..))
import Kyyn.Types.SnapshotWire
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.KnowledgeBase (FlowEntryRef(..))

encodeSnapshotWire :: StoredSnapshot -> Either String EvolutionSnapshot
encodeSnapshotWire (StoredSnapshot k recipes) = EvolutionSnapshot k . sortOn fst
  <$> traverse (\(Fact (FactId identity) (RecordedRecipe definition state)) -> do
    value <- encode state
    pure (identity,RecipeWire (case definition of
      OpenRecipe lifetime instructions name -> OpenWire lifetime instructions (Text.pack name)
      ClosedRecipe lifetime (FlowEntryRef flow) -> ClosedWire lifetime flow) value)) recipes
  where encode (RecordedValue shape value) = ValueWire <$> storageShape shape <*> pure value
