{-# LANGUAGE DeriveFoldable, DeriveFunctor, OverloadedStrings #-}
module Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..), declarationValue) where

import Data.Aeson (Value(..), object, (.=))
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
  deriving (Eq, Ord, Show, Foldable, Functor)

data Subject path
  = Query Text | Tool Text | View Text | Output Text
  | AttributeBinding Text | ProjectionBinding Text | MetadataBinding | ValidatorBinding | ModelConfiguration
  | PluginPackage Text | PluginConfiguration Text
  | Module Text | Page path | Example Text
  | BuildDefinition | DependencyLock | SupportingFile path
  | DefinitionSource | MandateBinding | Manifesto
  deriving (Eq, Ord, Show, Foldable, Functor)

-- | The guest observation and typed archive use the same tagged value.
declarationValue :: (path -> Text) -> Declaration path -> Value
declarationValue render declaration = case declaration of
  Add subject -> encode "Add" subject
  Modify subject -> encode "Modify" subject
  Remove subject -> encode "Remove" subject
  where
    encode operation subject = object ["operation" .= String operation, "subject" .= value subject]
    named kind name = object ["tag" .= String kind, "value" .= String name]
    single kind = object ["tag" .= String kind]
    value subject = case subject of
      Query name -> named "Query" name
      Tool name -> named "Tool" name
      View name -> named "View" name
      Output name -> named "Output" name
      ProjectionBinding name -> named "ProjectionBinding" name
      AttributeBinding name -> named "AttributeBinding" name
      MetadataBinding -> single "MetadataBinding"
      ValidatorBinding -> single "ValidatorBinding"
      ModelConfiguration -> single "ModelConfiguration"
      PluginPackage name -> named "PluginPackage" name
      PluginConfiguration name -> named "PluginConfiguration" name
      Module name -> named "Module" name
      Page path -> named "Page" (render path)
      Example name -> named "Example" name
      BuildDefinition -> single "BuildDefinition"
      DependencyLock -> single "DependencyLock"
      SupportingFile path -> named "SupportingFile" (render path)
      Manifesto -> single "Manifesto"
      MandateBinding -> single "MandateBinding"
      DefinitionSource -> single "DefinitionSource"
