{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.AvailablePlugins
  ( AvailablePlugins(..), listTaps, addTap, removeTap, updateTaps, searchPlugins, resolvePlugin, readAvailableGuide ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Plugin (PluginName, PluginGuide)
import Kyyn.Domain.Tap

data AvailablePlugins :: Effect where
  ListTaps :: KnowledgeBase -> AvailablePlugins m (Either [Diagnostic] [(Tap, Maybe GitRevision)])
  AddTap :: KnowledgeBase -> Tap -> AvailablePlugins m (Either [Diagnostic] ())
  RemoveTap :: KnowledgeBase -> TapName -> AvailablePlugins m (Either [Diagnostic] ())
  UpdateTaps :: KnowledgeBase -> Maybe TapName -> AvailablePlugins m (Either [Diagnostic] [(Tap,GitRevision)])
  SearchPlugins :: KnowledgeBase -> String -> AvailablePlugins m (Either [Diagnostic] [AvailablePlugin])
  ResolvePlugin :: KnowledgeBase -> TapName -> PluginName -> AvailablePlugins m (Either [Diagnostic] AvailablePlugin)
  ReadAvailableGuide :: KnowledgeBase -> TapName -> PluginName -> AvailablePlugins m (Either [Diagnostic] PluginGuide)

type instance DispatchOf AvailablePlugins = Dynamic

listTaps :: AvailablePlugins :> es => KnowledgeBase -> Eff es (Either [Diagnostic] [(Tap, Maybe GitRevision)])
listTaps = send . ListTaps
addTap :: AvailablePlugins :> es => KnowledgeBase -> Tap -> Eff es (Either [Diagnostic] ())
addTap kb = send . AddTap kb
removeTap :: AvailablePlugins :> es => KnowledgeBase -> TapName -> Eff es (Either [Diagnostic] ())
removeTap kb = send . RemoveTap kb
updateTaps :: AvailablePlugins :> es => KnowledgeBase -> Maybe TapName -> Eff es (Either [Diagnostic] [(Tap,GitRevision)])
updateTaps kb = send . UpdateTaps kb
searchPlugins :: AvailablePlugins :> es => KnowledgeBase -> String -> Eff es (Either [Diagnostic] [AvailablePlugin])
searchPlugins kb = send . SearchPlugins kb
resolvePlugin :: AvailablePlugins :> es => KnowledgeBase -> TapName -> PluginName -> Eff es (Either [Diagnostic] AvailablePlugin)
resolvePlugin kb tap = send . ResolvePlugin kb tap
readAvailableGuide :: AvailablePlugins :> es => KnowledgeBase -> TapName -> PluginName -> Eff es (Either [Diagnostic] PluginGuide)
readAvailableGuide kb tap = send . ReadAvailableGuide kb tap
