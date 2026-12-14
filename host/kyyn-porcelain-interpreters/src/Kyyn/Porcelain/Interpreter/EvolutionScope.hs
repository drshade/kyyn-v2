{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Porcelain.Interpreter.EvolutionScope (checkScope, pluginChanges) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE, withExceptT)
import Data.List (nub, sort, stripPrefix, isSuffixOf)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Kyyn.Domain.Diagnostic (Diagnostic(Diagnostic), errorDiagnostic)
import Kyyn.Domain.EvolutionReport (PluginChange(..))
import Kyyn.Domain.EvolutionScope
import Kyyn.Domain.FileTree (FileTree, files, treeChanges)
import qualified Kyyn.Domain.Model as Model
import Kyyn.Domain.Output (OutputDefinition(..))
import Kyyn.Domain.Path (RelativePath, relativeName, relativePath)
import Kyyn.Domain.Plugin (MethodName(..), pluginName, pluginNameText)
import Kyyn.Domain.Query (QueryDefinition(..))
import Kyyn.Domain.Root (RootDefinition(..), isRootMaterial, pluginPackagesLocation, pluginOriginLocation)
import Kyyn.Domain.StoragePath (decodeComponent)
import Kyyn.Domain.Tool (ToolDefinition(..))
import Kyyn.Domain.View (ViewDefinition(..), isViewPath)
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling)
import qualified Kyyn.Plumbing.Protocol.Plugin as Plugin
import Kyyn.Porcelain.Interpreter.RootStore (readDefinition)
import Kyyn.Types.Evolution (Declaration(..), Subject(..))

-- Claims never select the paths to compare. Return mismatches as evidence
-- in the report. Only failures to construct the comparison belong in Left.
checkScope :: DhallHandling :> es => FileTree -> FileTree -> [[Claim]]
  -> Eff es (Either [Diagnostic] (ScopeReport,[PluginChange]))
checkScope before after claims = runExceptT $ do
  old <- withExceptT (map (context "base")) (readDefinition before)
  new <- withExceptT (map (context "target")) (readDefinition after)
  plugins <- ExceptT (pluginChanges before after)
  let changed = [p | (p,_) <- treeChanges before after, not (isRootMaterial p)]
      grouped = Map.fromListWith (<>) [(subject,p :| []) | p <- reverse changed,
        Just subject <- [classify p]]
      earlier = subjects before
      later = subjects after
      observe (subject,paths) = case subject of
        DefinitionSource -> [SourceEffect claim paths | claim <- definitionChanges old new]
        _ -> [SourceEffect operation paths]
        where
          operation = case (Set.member subject earlier,Set.member subject later) of
            (False,True) -> Add subject
            (True,False) -> Remove subject
            _ -> Modify subject
      -- The package report already owns presence, origins and paths.
      package (PluginChange name oldOrigin newOrigin _) =
        let subject = PluginPackage (Text.pack (pluginNameText name))
        in PackageEffect (case (oldOrigin,newOrigin) of
          (Nothing,Just _) -> Add subject
          (Just _,Nothing) -> Remove subject
          _ -> Modify subject)
  pure (ScopeReport claims (concatMap observe (Map.toAscList grouped) ++ map package plugins),plugins)
  where
    subjects tree = Set.fromList [subject | (p,_) <- files tree, not (isRootMaterial p), Just subject <- [classify p]]
    context side (Diagnostic level code message location) =
      Diagnostic level code (side <> " kb.dhall: " <> message) location

type Definition = (RootDefinition, [ViewDefinition], Maybe Model.ModelConfiguration)

definitionChanges :: Definition -> Definition -> [Claim]
definitionChanges (RootDefinition s m v qs ts _ os,vs,model)
                  (RootDefinition s' m' v' qs' ts' _ os',vs',model') =
  case changes of
    [] -> [Modify DefinitionSource]
    _ -> changes
  where
    changes = [Modify SchemaBinding | s /= s'] ++ [Modify MetadataBinding | m /= m'] ++
      [Modify ValidatorBinding | v /= v'] ++
      difference ModelConfiguration model model' ++
      named (\(QueryDefinition name _ _ _ _ _ _) -> Query (Text.pack name)) qs qs' ++
      named (\(ToolDefinition (MethodName name) _ _ _ _) -> Tool (Text.pack name)) ts ts' ++
      named (\(OutputDefinition name _ _ _) -> Output (Text.pack name)) os os' ++
      named (\(ViewDefinition name _ _) -> View (Text.pack name)) vs vs'
    named key before after =
      let index xs = Map.fromList [(key x,x) | x <- xs]
          old = index before
          new = index after
      in concat [difference subject (Map.lookup subject old) (Map.lookup subject new) |
        subject <- Map.keys (Map.union old new)]
    difference subject old new = case (old,new) of
      (Nothing,Just _) -> [Add subject]
      (Just _,Nothing) -> [Remove subject]
      _ -> [Modify subject | old /= new]

-- Package paths are compared once by pluginChanges.
classify :: RelativePath -> Maybe (Subject RelativePath)
classify path
  | Just rest <- stripPrefix (relativeName pluginPackagesLocation ++ "/") name
  , '/' `elem` rest = Nothing
  | otherwise = Just subject
  where
    name = relativeName path
    subject
      | name == "kb.dhall" = DefinitionSource
      | name == "flake.nix" = BuildDefinition
      | name == "flake.lock" = DependencyLock
      | isViewPath path = Page path
      | Just source <- stripPrefix "src/" name
      , let ext = if ".lhs" `isSuffixOf` source then ".lhs" else ".hs"
      , Just stem <- Text.stripSuffix ext (Text.pack source) = Module (Text.replace "/" "." stem)
      | Just rest <- stripPrefix "examples/" name, (directory,'/':_) <- break (== '/') rest
      , Right logical <- decodeComponent directory = Example logical
      | Just file <- stripPrefix "plugins/config/" name, '/' `notElem` file
      , Just plugin <- Text.stripSuffix ".dhall" (Text.pack file) = PluginConfiguration plugin
      | otherwise = SupportingFile path

pluginChanges :: DhallHandling :> es => FileTree -> FileTree -> Eff es (Either [Diagnostic] [PluginChange])
pluginChanges before after = runExceptT $ traverse change changed
  where
    packages tree = [(name,(path,bytes)) | (file,bytes) <- files tree,
      Just rest <- [stripPrefix (relativeName pluginPackagesLocation ++ "/") (relativeName file)],
      (name,'/':path) <- [break (== '/') rest]]
    old = packages before
    new = packages after
    package name = map snd . filter ((== name) . fst)
    changed = [name | name <- sort (nub (map fst old ++ map fst new)), package name old /= package name new]
    change name = do
      identity <- either (bad . show) pure (pluginName name)
      let earlier = package name old
          later = package name new
      b <- origin name earlier
      a <- origin name later
      paths <- traverse (either bad pure . relativePath)
        [path | path <- sort (nub (map fst earlier ++ map fst later)), lookup path earlier /= lookup path later]
      pure (PluginChange identity b a paths)
    origin _ [] = pure Nothing
    origin name entries = case lookup (relativeName pluginOriginLocation) entries of
      Nothing -> bad ("Changed plugin " ++ name ++ " has no origin.dhall")
      Just bytes -> Just <$> ExceptT (Plugin.decodeOrigin bytes)
    bad = throwE . pure . errorDiagnostic "plugin.report-invalid"
