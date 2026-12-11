{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.RecipeCatalogue
  ( RecipeCatalogue(..), loadRecipesAt ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Recipe (RecipeDefinition)
import Kyyn.Types.Fact (Fact)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)

data RecipeCatalogue :: Effect where
  LoadRecipesAt :: KnowledgeBase -> GitRevision -> RecipeCatalogue m (Either [Diagnostic] [Fact RecipeDefinition])

type instance DispatchOf RecipeCatalogue = Dynamic

loadRecipesAt :: RecipeCatalogue :> es => KnowledgeBase -> GitRevision -> Eff es (Either [Diagnostic] [Fact RecipeDefinition])
loadRecipesAt kb = send . LoadRecipesAt kb
