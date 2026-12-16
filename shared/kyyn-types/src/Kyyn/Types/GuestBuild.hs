{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Types.GuestBuild (GuestSelection(..), DiscoverySelection(..), RecipeReference(..), EvolutionSelection(..), canonicalSelection) where

import Data.Aeson (ToJSON(..), FromJSON(..), Value(..), object, (.=), (.:), withObject)
import Data.Text (Text)
import Data.List (nub, sort)
import Kyyn.Types.Json (exactObject, optionalValue, parseOptionalValue)

-- Private build input captured with the KB, rather than an environment override.
data GuestSelection = RootEntries | PluginEntries | RecipeEntries [RecipeReference] | EvolutionEntries EvolutionSelection | DiscoveryEntries DiscoverySelection deriving (Eq, Show)
data DiscoverySelection = RootSchema | RootProjections | RootApi (Maybe Text) | ModuleExports [Text] deriving (Eq, Show)

-- Target and .kyyn-change/ are the only source namespaces.
-- No assertion or recipe state values are build inputs.
-- Nothing selects execution; Just modules selects discovery without the body.
data EvolutionSelection = EvolutionSelection [RecipeReference] (Maybe RecipeReference) (Maybe [Text]) deriving (Eq, Show)
instance ToJSON EvolutionSelection where
  toJSON (EvolutionSelection references recipe modules) = object
    ["recipes" .= sort (nub references),"recipe" .= optionalValue recipe,"modules" .= optionalValue modules]
instance FromJSON EvolutionSelection where
  parseJSON = exactObject "evolution selection details" ["recipes","recipe","modules"] $ \fields ->
    EvolutionSelection <$> fields .: "recipes"
      <*> (fields .: "recipe" >>= parseOptionalValue) <*> (fields .: "modules" >>= parseOptionalValue)

-- Recipe data stays on the host. Only referenced code belongs to the build.
data RecipeReference = OpenState Text | ClosedFlow Text | InteractiveFlow Text deriving (Eq, Ord, Show)
canonicalSelection :: GuestSelection -> GuestSelection
canonicalSelection (RecipeEntries references) = RecipeEntries (sort (nub references))
canonicalSelection (EvolutionEntries (EvolutionSelection references recipe modules)) =
  EvolutionEntries (EvolutionSelection (sort (nub references)) recipe (sort . nub <$> modules))
canonicalSelection selected = selected

instance ToJSON RecipeReference where
  toJSON (OpenState name) = object ["kind" .= String "state","name" .= name]
  toJSON (InteractiveFlow name) = object ["kind" .= String "interactive","name" .= name]
  toJSON (ClosedFlow name) = object ["kind" .= String "flow","name" .= name]
instance FromJSON RecipeReference where
  parseJSON = exactObject "recipe reference" ["kind","name"] $ \fields -> do
    kind <- fields .: "kind"
    case kind :: Text of
      "state" -> OpenState <$> fields .: "name"
      "interactive" -> InteractiveFlow <$> fields .: "name"
      "flow" -> ClosedFlow <$> fields .: "name"
      _ -> fail "Unknown recipe reference kind"

instance ToJSON GuestSelection where
  toJSON RootEntries = object ["selection" .= String "root"]
  toJSON PluginEntries = object ["selection" .= String "plugins"]
  toJSON (RecipeEntries references) = object ["selection" .= String "recipes","references" .= sort (nub references)]
  toJSON (EvolutionEntries details) = object ["selection" .= String "evolution","details" .= details]
  toJSON (DiscoveryEntries (RootApi selected)) = object ["selection" .= String "rootApi","selected" .= optionalValue selected]
  toJSON (DiscoveryEntries RootProjections) = object ["selection" .= String "projections"]
  toJSON (DiscoveryEntries RootSchema) = object ["selection" .= String "schema"]
  toJSON (DiscoveryEntries (ModuleExports modules)) = object ["selection" .= String "modules","modules" .= modules]
instance FromJSON GuestSelection where
  parseJSON value = withObject "guest build selection" (\fields -> do
    selection <- fields .: "selection"
    case selection :: Text of
      "root" -> exactObject "root selection" ["selection"] (const (pure RootEntries)) value
      "plugins" -> exactObject "plugin selection" ["selection"] (const (pure PluginEntries)) value
      "recipes" -> exactObject "recipe selection" ["selection","references"]
        (\selected -> canonicalSelection . RecipeEntries <$> selected .: "references") value
      "evolution" -> exactObject "evolution selection" ["selection","details"]
        (\selected -> canonicalSelection . EvolutionEntries <$> selected .: "details") value
      "rootApi" -> exactObject "root API selection" ["selection","selected"]
        (\selected -> DiscoveryEntries . RootApi <$> (selected .: "selected" >>= parseOptionalValue)) value
      "projections" -> exactObject "projection selection" ["selection"] (const (pure (DiscoveryEntries RootProjections))) value
      "schema" -> exactObject "schema selection" ["selection"] (const (pure (DiscoveryEntries RootSchema))) value
      "modules" -> exactObject "module selection" ["selection","modules"]
        (\selected -> DiscoveryEntries . ModuleExports <$> selected .: "modules") value
      _ -> fail "Unsupported guest build selection") value
