{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.PluginPreparation
  ( PluginPreparation(..), preparePackages, preparePluginsFromGuest, preparePlugins, validatePlugins ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.CompiledProgram (CompiledProgram)
import Kyyn.Domain.Guest (CheckedGuest)
import Kyyn.Domain.Diagnostic (Diagnostic, ValidationReport)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.PreparedPlugin (PreparedPackage, PreparedPlugin)

data PluginPreparation :: Effect where
  PreparePackages :: FileTree -> PluginPreparation m (Either [Diagnostic] [PreparedPackage])
  PreparePlugins :: FileTree -> PluginPreparation m (Either [Diagnostic] [PreparedPlugin])
  PreparePluginsFromGuest :: FileTree -> CompiledProgram -> CheckedGuest -> PluginPreparation m (Either [Diagnostic] [PreparedPlugin])
  ValidatePlugins :: [PreparedPlugin] -> PluginPreparation m (Either [Diagnostic] ValidationReport)
type instance DispatchOf PluginPreparation = Dynamic

preparePackages :: PluginPreparation :> es => FileTree -> Eff es (Either [Diagnostic] [PreparedPackage])
preparePackages = send . PreparePackages

preparePlugins :: PluginPreparation :> es => FileTree -> Eff es (Either [Diagnostic] [PreparedPlugin])
preparePlugins = send . PreparePlugins
-- Root tools and their plugin methods share this already built executable.
preparePluginsFromGuest :: PluginPreparation :> es => FileTree -> CompiledProgram -> CheckedGuest
  -> Eff es (Either [Diagnostic] [PreparedPlugin])
preparePluginsFromGuest code program description = send (PreparePluginsFromGuest code program description)
validatePlugins :: PluginPreparation :> es => [PreparedPlugin] -> Eff es (Either [Diagnostic] ValidationReport)
validatePlugins = send . ValidatePlugins
