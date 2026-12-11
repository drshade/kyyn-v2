{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.PluginInstallation
  ( PluginInstallation(..), installPlugin, installNamedPlugin ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (EvolutionWorkspace)
import Kyyn.Domain.Plugin

data PluginInstallation :: Effect where
  InstallPlugin :: EvolutionWorkspace -> PluginSource -> Maybe PluginName
    -> PluginInstallation m (Either [Diagnostic] InstalledPlugin)

type instance DispatchOf PluginInstallation = Dynamic

installPlugin :: PluginInstallation :> es => EvolutionWorkspace -> PluginSource
  -> Eff es (Either [Diagnostic] InstalledPlugin)
installPlugin workspace source = send (InstallPlugin workspace source Nothing)

installNamedPlugin :: PluginInstallation :> es => EvolutionWorkspace -> PluginName -> PluginSource
  -> Eff es (Either [Diagnostic] InstalledPlugin)
installNamedPlugin workspace name source = send (InstallPlugin workspace source (Just name))
