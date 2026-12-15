{-# LANGUAGE OverloadedStrings #-}
-- | Private evolution transport. Stored values are structural, not contracts.
module Kyyn.Types.SnapshotWire
  ( EvolutionSnapshot(..), evolutionValue, parseEvolutionSnapshot, SnapshotWire(..), ValueWire(..), RecipeWire(..), DefinitionWire(..) ) where

import Data.Aeson
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import qualified Data.Text as T
import Data.List (nub, sortOn)
import Control.Monad (unless)
import Kyyn.Types.Assertion (Knowledge)
import Kyyn.Types.Assertion.Snapshot (snapshotValue,parseSnapshot)
import Kyyn.Types.Fact (parseFactId)
import Kyyn.Types.KnowledgeBase (Lifetime)
import Kyyn.Types.StoredShape (StoredShape)
import Kyyn.Types.Json (exactObject)

data ValueWire = ValueWire StoredShape Value deriving (Eq, Show)
data DefinitionWire = OpenWire Lifetime Text Text | ClosedWire Lifetime Text deriving (Eq, Show)
data RecipeWire = RecipeWire DefinitionWire ValueWire deriving (Eq, Show)
data SnapshotWire = SnapshotWire
  [(Text,ValueWire)] [(Text,[(Text,ValueWire)])] [(Text,RecipeWire)]
  deriving (Eq, Show)

instance ToJSON ValueWire where
  toJSON (ValueWire shape value) = object ["shape" .= shape,"value" .= value]
instance FromJSON ValueWire where
  parseJSON = withObject "Stored value" $ \o -> do
    exactObject "Stored value" ["shape","value"] (const (pure ())) (Object o)
    ValueWire <$> o .: "shape" <*> o .: "value"
instance ToJSON DefinitionWire where
  toJSON (OpenWire lifetime instructions stateType) = object
    ["kind" .= String "open","lifetime" .= lifetime,"instructions" .= instructions,"stateType" .= stateType]
  toJSON (ClosedWire lifetime flow) = object ["kind" .= String "closed","lifetime" .= lifetime,"flow" .= flow]
instance FromJSON DefinitionWire where
  parseJSON = withObject "Stored definition" $ \o -> do
    kind <- o .: "kind" :: Parser Text
    case kind of
      "open" -> exactObject "Open definition" ["kind","lifetime","instructions","stateType"] (const (pure ())) (Object o) >>
        (OpenWire <$> o .: "lifetime" <*> o .: "instructions" <*> o .: "stateType")
      "closed" -> exactObject "Closed definition" ["kind","lifetime","flow"] (const (pure ())) (Object o) >> (ClosedWire <$> o .: "lifetime" <*> o .: "flow")
      _ -> fail "Unknown stored definition kind"
instance ToJSON RecipeWire where
  toJSON (RecipeWire definition state) = object ["definition" .= definition,"state" .= state]
instance FromJSON RecipeWire where
  parseJSON = withObject "Stored recipe" $ \o -> do
    exactObject "Stored recipe" ["definition","state"] (const (pure ())) (Object o)
    RecipeWire <$> o .: "definition" <*> o .: "state"
instance ToJSON SnapshotWire where
  toJSON (SnapshotWire fields collections recipes) = object
    ["fields" .= fields,"collections" .= collections,"recipes" .= recipes]
instance FromJSON SnapshotWire where
  parseJSON = withObject "Stored snapshot" $ \o -> do
    exactObject "Stored snapshot" ["fields","collections","recipes"] (const (pure ())) (Object o)
    SnapshotWire <$> o .: "fields" <*> o .: "collections" <*> o .: "recipes"

-- Recipes have identity, but their enumeration order is not a change.
data EvolutionSnapshot = EvolutionSnapshot Knowledge [(Text,RecipeWire)] deriving (Eq,Show)

evolutionValue :: EvolutionSnapshot -> Either String Value
evolutionValue (EvolutionSnapshot k recipes) = do
  rows <- snapshotValue k
  pure (object ["assertions" .= rows, "recipes" .= sortOn fst recipes])

parseEvolutionSnapshot :: Value -> Parser EvolutionSnapshot
parseEvolutionSnapshot = exactObject "Evolution snapshot" ["assertions","recipes"] $ \o -> do
  k <- o .: "assertions" >>= either (fail . T.unpack) pure . parseSnapshot
  recipes <- o .: "recipes"
  let names = map fst recipes
  unless (nub names == names) (fail "Duplicate recipe")
  mapM_ (either (fail . T.unpack) pure . parseFactId) names
  pure (EvolutionSnapshot k (sortOn fst recipes))
