{-# LANGUAGE DataKinds, TypeFamilies, OverloadedStrings #-}
module Kyyn.Porcelain.Capability.KnowledgeBaseInitialization
  ( KnowledgeBaseInitialization(..), prepareKnowledgeBase, publishInitialRoot ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Path (DirectoryScope)
import Kyyn.Domain.Git (CommitMetadata)
import Kyyn.Domain.Publication (InitializationTarget, InitializationResult)
import Kyyn.Domain.Root (Root)
import Kyyn.Porcelain.Validated (Validated)

data KnowledgeBaseInitialization :: Effect where
  PrepareKnowledgeBase :: DirectoryScope -> KnowledgeBaseInitialization m (Either [Diagnostic] InitializationTarget)
  PublishInitialRoot :: InitializationTarget -> CommitMetadata -> Validated Root
    -> KnowledgeBaseInitialization m (Either [Diagnostic] InitializationResult)

type instance DispatchOf KnowledgeBaseInitialization = Dynamic

prepareKnowledgeBase :: KnowledgeBaseInitialization :> es => DirectoryScope -> Eff es (Either [Diagnostic] InitializationTarget)
prepareKnowledgeBase = send . PrepareKnowledgeBase

publishInitialRoot :: KnowledgeBaseInitialization :> es => InitializationTarget -> CommitMetadata -> Validated Root
  -> Eff es (Either [Diagnostic] InitializationResult)
publishInitialRoot target metadata = send . PublishInitialRoot target metadata
