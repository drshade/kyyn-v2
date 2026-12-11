{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.KnowledgeBaseInspection
  ( KnowledgeBaseInspection(..), inspectConfiguration, inspectSnapshot, inspectEvolutionSource, inspectDeclaration, inspectConnectors, inspectEvidenceItem, inspectEvidenceReferences ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Evidence (EvidenceId)
import Kyyn.Types.Evidence (EvidenceRef)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (EvolutionId, EvolutionWorkspace)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.Inspection
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)

data KnowledgeBaseInspection :: Effect where
  InspectConfiguration :: SnapshotInspection -> KnowledgeBaseInspection m (Either [Diagnostic] ConfigurationInspection)
  InspectConnectors :: SnapshotInspection -> KnowledgeBaseInspection m (Either [Diagnostic] [ConnectorInspection])
  InspectEvidenceItem :: ConnectorInspection -> EvidenceId -> KnowledgeBaseInspection m (Either [Diagnostic] EvidenceItemInspection)
  InspectEvidenceReferences :: KnowledgeBase -> GitRevision -> [EvidenceRef]
    -> KnowledgeBaseInspection m [(EvidenceRef, Either [Diagnostic] ())]
  InspectDeclaration :: SnapshotInspection -> DeclarationRequest
    -> KnowledgeBaseInspection m (Either [Diagnostic] DeclarationInspection)
  InspectSnapshot :: KnowledgeBase -> GitRevision -> Maybe EvolutionId
    -> KnowledgeBaseInspection m (Either [Diagnostic] SnapshotInspection)
  InspectEvolutionSource :: EvolutionWorkspace
    -> KnowledgeBaseInspection m (Either [Diagnostic] EvolutionInspection)

type instance DispatchOf KnowledgeBaseInspection = Dynamic

inspectSnapshot :: KnowledgeBaseInspection :> es => KnowledgeBase -> GitRevision -> Maybe EvolutionId
  -> Eff es (Either [Diagnostic] SnapshotInspection)
inspectSnapshot kb revision = send . InspectSnapshot kb revision

inspectEvolutionSource :: KnowledgeBaseInspection :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] EvolutionInspection)
inspectEvolutionSource = send . InspectEvolutionSource

inspectDeclaration :: KnowledgeBaseInspection :> es => SnapshotInspection -> DeclarationRequest
  -> Eff es (Either [Diagnostic] DeclarationInspection)
inspectDeclaration snapshot = send . InspectDeclaration snapshot

inspectConnectors :: KnowledgeBaseInspection :> es => SnapshotInspection -> Eff es (Either [Diagnostic] [ConnectorInspection])
inspectConnectors = send . InspectConnectors

inspectEvidenceItem :: KnowledgeBaseInspection :> es => ConnectorInspection -> EvidenceId -> Eff es (Either [Diagnostic] EvidenceItemInspection)
inspectEvidenceItem connector = send . InspectEvidenceItem connector

inspectEvidenceReferences :: KnowledgeBaseInspection :> es => KnowledgeBase -> GitRevision -> [EvidenceRef]
  -> Eff es [(EvidenceRef, Either [Diagnostic] ())]
inspectEvidenceReferences kb revision = send . InspectEvidenceReferences kb revision

inspectConfiguration :: KnowledgeBaseInspection :> es => SnapshotInspection -> Eff es (Either [Diagnostic] ConfigurationInspection)
inspectConfiguration = send . InspectConfiguration
