module Kyyn.Domain.EvolutionReport (EvolutionReport(..), PluginChange(..), SourceDelta(..), sourceDeltas, effectPaths, effectPlugin, deltaPath, checkReportStructure) where

import Control.Monad (unless)
import Data.Foldable (toList)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Kyyn.Types.Evolution (Declaration(..), Subject(..))
import Data.ByteString (ByteString)
import qualified Data.Map.Strict as Map
import Kyyn.Domain.EvolutionScope
import Kyyn.Domain.FileTree (FileTree, files)
import Kyyn.Domain.Root (isRootMaterial)
import Kyyn.Domain.SnapshotReport (SnapshotStep(..), StepOrigin(..))
import Kyyn.Domain.Plugin (PluginName, PluginOrigin, pluginNameText)
import Kyyn.Domain.Path (RelativePath, relativeName)
data EvolutionReport = EvolutionReport [PluginChange] [SnapshotStep] ScopeReport [SourceDelta] deriving (Eq, Show)
data PluginChange = PluginChange PluginName (Maybe PluginOrigin) (Maybe PluginOrigin) [RelativePath]
  deriving (Eq, Show)

effectPlugin :: [PluginChange] -> SourceEffect -> Maybe PluginChange
effectPlugin plugins (PackageEffect claim) = lookup (subjectOf claim)
  [(PluginPackage (Text.pack (pluginNameText name)),plugin) | plugin@(PluginChange name _ _ _) <- plugins]
effectPlugin _ _ = Nothing

effectPaths :: [PluginChange] -> SourceEffect -> [FilePath]
effectPaths _ (SourceEffect _ paths) = map relativeName (toList paths)
effectPaths plugins effect = case effectPlugin plugins effect of
  Just (PluginChange name _ _ paths) ->
    ["plugins/packages/" ++ pluginNameText name ++ "/" ++ relativeName path | path <- paths]
  Nothing -> []

data SourceDelta = Added RelativePath ByteString | Modified RelativePath ByteString ByteString
  | Removed RelativePath ByteString deriving (Eq, Show)

deltaPath :: SourceDelta -> RelativePath
deltaPath (Added path _) = path
deltaPath (Modified path _ _) = path
deltaPath (Removed path _) = path

sourceDeltas :: FileTree -> FileTree -> [SourceDelta]
sourceDeltas before after = Map.elems (Map.mergeWithKey changed
  (Map.mapWithKey Removed) (Map.mapWithKey Added) (code before) (code after))
  where
    code = Map.fromList . filter (not . isRootMaterial . fst) . files
    changed path old new
      | old == new = Nothing
      | otherwise = Just (Modified path old new)

-- Structural integrity is required even for a saved scope mismatch. Do not
-- demand agreement between claims and observations here.
checkReportStructure :: EvolutionReport -> Either String ()
checkReportStructure (EvolutionReport plugins steps (ScopeReport claims effects) deltas) = do
  ensure (length claims == length steps) "Claims must align with every step"
  ensure (and [null ds | (SnapshotStep TargetProjection _ _,ds) <- zip steps claims]) "Projection cannot claim sources"
  ensure (unique (map (subjectOf . effectClaim) effects)) "Duplicate observed subject"
  ensure (unique (map deltaPath deltas)) "Duplicate source delta"
  ensure (all (not . isRootMaterial . deltaPath) deltas) "Materialised data in source delta"
  ensure (all validDelta deltas) "Unchanged source delta"
  ensure (unique [pluginNameText name | PluginChange name _ _ _ <- plugins]) "Duplicate plugin change"
  packages <- traverse package plugins
  let refs = [claim | PackageEffect claim <- effects]
  ensure (Set.fromList refs == Set.fromList packages) "Inconsistent plugin references"
  let ordinary = [(claim,toList paths) | SourceEffect claim paths <- effects]
  mapM_ checkPaths ordinary
  let paths = [relativeName p | (_,ps) <- ordinary, p <- ps] ++
        ["plugins/packages/" ++ pluginNameText name ++ "/" ++ relativeName path |
          PluginChange name _ _ ps <- plugins, path <- ps]
  ensure (Set.fromList paths == Set.fromList (map (relativeName . deltaPath) deltas)) "Source paths differ from deltas"
  where
    ensure condition reason = unless condition (Left reason)
    unique xs = length xs == Set.size (Set.fromList xs)
    validDelta (Modified _ old new) = old /= new
    validDelta _ = True
    package (PluginChange name old new paths) = do
      ensure (not (null paths) && unique paths) "Missing or duplicate package paths"
      let subject = PluginPackage (Text.pack (pluginNameText name))
      case (old,new) of
        (Nothing,Just _) -> pure (Add subject)
        (Just _,Nothing) -> pure (Remove subject)
        (Just _,Just _) -> pure (Modify subject)
        _ -> Left "Plugin has no origin"
    checkPaths (claim,paths) = do
      ensure (unique paths) "Duplicate effect paths"
      let subject = subjectOf claim
          owner = case subject of
            Query _ -> DefinitionSource
            Tool _ -> DefinitionSource
            View _ -> DefinitionSource
            Output _ -> DefinitionSource
            ProjectionBinding _ -> DefinitionSource
            AttributeBinding _ -> DefinitionSource
            MetadataBinding -> DefinitionSource
            ValidatorBinding -> DefinitionSource
            Manifesto -> DefinitionSource
            MandateBinding -> DefinitionSource
            ModelConfiguration -> DefinitionSource
            _ -> subject
      ensure (all ((== Just owner) . classify) paths) "Effect path does not belong to subject"
