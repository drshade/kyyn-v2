{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.RootOpening (RootOpening(..), inspectProjections, openCapturedRoot, loadRootAt, loadRootMaterialAt, loadRootMaterialWithContracts, openCapturedSource, loadSourceAt) where

import Data.Text (Text)
import Kyyn.Types.Projection (CheckedProjection)
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Types.KnowledgeBase (NamedRecipe)
import Kyyn.Domain.Recipe (RecipeDefinition)
import Kyyn.Domain.Contract (CheckedContract)
import Kyyn.Domain.Root (Root, SourceRoot, RootDefinition)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.Git (Repository, GitRevision, TreePath)

data RootOpening :: Effect where
  InspectProjections :: CheckedVocabulary -> FileTree -> RootDefinition
    -> RootOpening m (Either [Diagnostic] [(Text,Text,CheckedProjection)])
  OpenCapturedSource :: FileTree -> RootOpening m (Either [Diagnostic] SourceRoot)
  LoadSourceAt :: Repository -> GitRevision -> TreePath -> RootOpening m (Either [Diagnostic] SourceRoot)
  OpenCapturedRoot :: FileTree -> RootOpening m (Either [Diagnostic] Root)
  LoadRootAt :: Repository -> GitRevision -> TreePath -> RootOpening m (Either [Diagnostic] Root)
  LoadRootMaterialAt :: Repository -> GitRevision -> TreePath -> SourceRoot -> RootOpening m (Either [Diagnostic] Root)
  LoadRootMaterialWithContracts :: Repository -> GitRevision -> TreePath -> SourceRoot
    -> [(NamedRecipe RecipeDefinition,String,CheckedContract)] -> RootOpening m (Either [Diagnostic] Root)

type instance DispatchOf RootOpening = Dynamic

inspectProjections :: RootOpening :> es => CheckedVocabulary -> FileTree -> RootDefinition
  -> Eff es (Either [Diagnostic] [(Text,Text,CheckedProjection)])
inspectProjections schema code = send . InspectProjections schema code

openCapturedSource :: RootOpening :> es => FileTree -> Eff es (Either [Diagnostic] SourceRoot)
openCapturedSource = send . OpenCapturedSource

loadSourceAt :: RootOpening :> es => Repository -> GitRevision -> TreePath -> Eff es (Either [Diagnostic] SourceRoot)
loadSourceAt repository revision = send . LoadSourceAt repository revision

openCapturedRoot :: RootOpening :> es => FileTree -> Eff es (Either [Diagnostic] Root)
openCapturedRoot = send . OpenCapturedRoot

loadRootAt :: RootOpening :> es => Repository -> GitRevision -> TreePath -> Eff es (Either [Diagnostic] Root)
loadRootAt repository revision = send . LoadRootAt repository revision

loadRootMaterialAt :: RootOpening :> es => Repository -> GitRevision -> TreePath -> SourceRoot
  -> Eff es (Either [Diagnostic] Root)
loadRootMaterialAt repository revision location = send . LoadRootMaterialAt repository revision location

-- Evolution preparation already checked these contracts in its target build.
loadRootMaterialWithContracts :: RootOpening :> es => Repository -> GitRevision -> TreePath -> SourceRoot
  -> [(NamedRecipe RecipeDefinition,String,CheckedContract)] -> Eff es (Either [Diagnostic] Root)
loadRootMaterialWithContracts repository revision location source = send . LoadRootMaterialWithContracts repository revision location source
