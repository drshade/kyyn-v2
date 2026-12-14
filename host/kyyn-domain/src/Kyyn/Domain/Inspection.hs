{-# LANGUAGE DuplicateRecordFields #-}
module Kyyn.Domain.Inspection
  ( SnapshotInspection(..), EvolutionInspection(..), RecordHistoryEntry(..), SourceOrigin(..)
  , DeclarationRequest(..), DeclarationInspection(..), ImplementationSource(..)
  , ConfigurationInspection(..), ConnectorDeclarationInspection(..), ConnectorKind(..), CatalogueInspection(..)
  , ConnectorInspection(..), EvidenceItemInspection(..), LocalInspection(..) ) where

import Kyyn.Domain.Contract (CheckedContract)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evidence (Evidence, EvidenceId)
import Kyyn.Domain.EvidenceIndex (EvidenceIndex)
import Kyyn.Domain.Plugin (PluginName, PackageIdentity, ConnectorName, ConnectorTypeName, BindingName, PluginOrigin, MethodName)
import Kyyn.Domain.Value (CheckedValue)
import Kyyn.Domain.Output (OutputDefinition)
import Kyyn.Domain.Blob (BlobRef)
import Kyyn.Types.Evidence (EvidenceRef)
import Data.Aeson (Value)
import Data.Text (Text)
import Kyyn.Domain.Model (ModelConfiguration)
import Kyyn.Domain.Query (QueryDefinition, QueryDescriptor)
import Kyyn.Domain.Tool (ToolDefinition, ToolDescriptor)
import Kyyn.Domain.Recipe (StoredRecipe)
import Kyyn.Domain.Root (Root, RootDefinition)
import Kyyn.Domain.Evolution (EvolutionId, EvolutionSummary)
import Kyyn.Domain.EvolutionReport (EvolutionReport, SourceDelta)
import Kyyn.Domain.SnapshotReport (StepOrigin)
import Kyyn.Domain.StoredSnapshot (RecordedValue)
import Kyyn.Types.Evolution (Rationale)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.Path (RelativePath)
import Kyyn.Domain.Workspace (WorkspaceManifest)

-- Read-only structural data, not a freshly validated root.
data SnapshotInspection = SnapshotInspection GitRevision (Maybe EvolutionId) Root Value RootDefinition

-- The collection and record identity are fixed by the lookup.
data RecordHistoryEntry = RecordHistoryEntry EvolutionId Int StepOrigin Rationale
  (Maybe RecordedValue) (Maybe RecordedValue) deriving (Eq, Show)

data SourceOrigin = SavedCapture | RejectedScope | RetainedCapture (Maybe [RelativePath]) | LiveWorkspace deriving (Eq, Show)

data EvolutionInspection
  = EvolutionInspection WorkspaceManifest SourceOrigin (Maybe EvolutionReport) [SourceDelta]
  | UnreadableReport EvolutionSummary [Diagnostic]

-- Requests describe entries; only QueryRequest with an input executes a query.
data DeclarationRequest = QueryRequest String (Maybe Text) | ToolRequest String | RecipeRequest Text | PluginRequest Text | OutputRequest String

data ImplementationSource = ImplementationSource Text (Maybe Text)

data DeclarationInspection
  = QueryInspection QueryDefinition QueryDescriptor ImplementationSource (Maybe Value)
  | ToolInspection ToolDefinition ToolDescriptor (Maybe ModelConfiguration) ImplementationSource
  | RecipeInspection Text StoredRecipe (Maybe Text)
  | PluginInspection PluginName PackageIdentity PluginOrigin [ConnectorDeclarationInspection]
  | OutputInspection OutputDefinition QueryDescriptor

data ConnectorInspection = ConnectorInspection
  { plugin :: PluginName, package :: PackageIdentity, name :: ConnectorName
  , binding :: BindingName, kind :: ConnectorTypeName
  , configurationContract :: CheckedContract, configuration :: CheckedValue
  , payloadContract :: CheckedContract
  , capture :: Either [Diagnostic] EvidenceIndex
  }

data EvidenceItemInspection = EvidenceItemInspection EvidenceId (Evidence CheckedValue) [BlobRef]

data LocalInspection = LocalInspection
  (Either [Diagnostic] [ConnectorInspection]) (Maybe EvidenceItemInspection)
  [(EvidenceRef, Either [Diagnostic] ())]

-- Snapshot configuration and machine-local discovery are deliberately separate.
data ConfigurationInspection = ConfigurationInspection [(PluginName, PluginOrigin)]
data CatalogueInspection = CatalogueInspection
  (Either [Diagnostic] ConfigurationInspection)
data ConnectorKind = SourceKind | SinkKind | EventKind | LiveKind deriving (Eq, Show)
data ConnectorDeclarationInspection = ConnectorDeclarationInspection
  ConnectorTypeName ConnectorKind [(String, CheckedContract)] [(MethodName, String)]
  [(ConnectorName, BindingName, CheckedValue)]
