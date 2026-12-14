{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..)) where

import Data.Text (Text)

import Kyyn.Types.Diagnostic (Diagnostic)
import Kyyn.Types.Evidence (EvidenceRef)

-- | Explain why an evolution step is needed and cite the evidence supporting it.
data Rationale = Rationale
  { explanation :: Text
  , evidence :: [EvidenceRef]
  } deriving (Eq, Show)

-- | Diagnostics explaining why an evolution could not produce its output.
newtype EvolutionFailure = EvolutionFailure [Diagnostic] deriving (Eq, Show)

-- | A claim about the complete target relative to its base. Guest paths are
-- authored text. The host checks them before using them as relative paths.
data Declaration path = Add (Subject path) | Modify (Subject path) | Remove (Subject path)
  deriving (Eq, Ord, Show)

data Subject path
  = Query Text | Tool Text | View Text | Output Text
  | SchemaBinding | MetadataBinding | ValidatorBinding | ModelConfiguration
  | PluginPackage Text | PluginConfiguration Text
  | Module Text | Page path | Example Text
  | BuildDefinition | DependencyLock | SupportingFile path
  | DefinitionSource
  deriving (Eq, Ord, Show)
