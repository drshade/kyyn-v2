{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.InstalledPlugins
  ( InstalledPlugins(..), PluginLocation(..), listPlugins, describePlugin, readPluginGuide ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (EvolutionWorkspace)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Plugin

data PluginLocation
  = AcceptedPlugins KnowledgeBase GitRevision
  | EvolutionPlugins EvolutionWorkspace
  deriving (Eq, Show)

data InstalledPlugins :: Effect where
  ListPlugins :: PluginLocation -> InstalledPlugins m (Either [Diagnostic] [PluginName])
  DescribePlugin :: PluginLocation -> PluginName -> InstalledPlugins m (Either [Diagnostic] PluginDescription)
  ReadPluginGuide :: PluginLocation -> PluginName -> InstalledPlugins m (Either [Diagnostic] PluginGuide)

type instance DispatchOf InstalledPlugins = Dynamic

listPlugins :: InstalledPlugins :> es => PluginLocation -> Eff es (Either [Diagnostic] [PluginName])
listPlugins = send . ListPlugins

describePlugin :: InstalledPlugins :> es => PluginLocation -> PluginName -> Eff es (Either [Diagnostic] PluginDescription)
describePlugin location = send . DescribePlugin location

readPluginGuide :: InstalledPlugins :> es => PluginLocation -> PluginName -> Eff es (Either [Diagnostic] PluginGuide)
readPluginGuide location = send . ReadPluginGuide location
