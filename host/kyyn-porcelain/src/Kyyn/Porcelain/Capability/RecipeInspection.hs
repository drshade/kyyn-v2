{-# LANGUAGE DataKinds, GADTs, TypeFamilies #-}
module Kyyn.Porcelain.Capability.RecipeInspection
  ( RecipeInspection(..), describeRecipe ) where

import Data.Text (Text)
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Recipe (DescriptionFormat)
import Kyyn.Domain.Root (SourceRoot)
import Kyyn.Types.KnowledgeBase (Lifetime, FlowEntryRef)

data RecipeInspection :: Effect where
  DescribeRecipe :: SourceRoot -> Lifetime -> FlowEntryRef -> DescriptionFormat
    -> RecipeInspection m (Either [Diagnostic] Text)
type instance DispatchOf RecipeInspection = Dynamic

describeRecipe :: RecipeInspection :> es => SourceRoot -> Lifetime -> FlowEntryRef -> DescriptionFormat
  -> Eff es (Either [Diagnostic] Text)
describeRecipe source lifetime entry = send . DescribeRecipe source lifetime entry
