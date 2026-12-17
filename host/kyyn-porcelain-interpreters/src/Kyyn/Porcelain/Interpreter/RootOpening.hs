{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening) where

import Kyyn.Domain.Guest (ProjectionDescriptor(..))
import Control.Monad (unless)
import qualified Data.Text as Text
import Kyyn.Domain.Vocabulary (vocabularyId)
import Kyyn.Domain.Root (RootDefinition(RootDefinition))
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.List (partition, isPrefixOf)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Contract (CheckedContract)
import Kyyn.Domain.Root (Root(..), SourceRoot(..), assertionsLocation, isAssertionPath, isRootMaterial, recipesLocation, recipeStatesLocation)
import Kyyn.Domain.Recipe (StoredRecipe, RecipeDefinition)
import Kyyn.Types.KnowledgeBase (NamedRecipe)
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Domain.Path (RelativePath, relativePath, relativeName)
import Kyyn.Domain.Git (TreePath(..), Repository, GitRevision)
import qualified Kyyn.Plumbing.Capability.Git as Git
import qualified Kyyn.Plumbing.Capability.SchemaInspection as Schema
import Kyyn.Porcelain.Capability.RootOpening (RootOpening(..))
import Kyyn.Porcelain.Capability.RootStore (RootStore, readRootDefinition, loadRootValueForChecking, readRootRecipes, readRecipeStates)
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation)
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection)
import Kyyn.Porcelain.Protocol.AssertionStore (legacyLayout)
import Kyyn.Porcelain.Protocol.RecipeContracts (inspectRecipeContracts)

runRootOpening
  :: (Schema.SchemaInspection :> es, Git.Git :> es, RootStore :> es, GuestCompilation :> es, GuestInspection :> es)
  => Eff (RootOpening : es) a -> Eff es a
runRootOpening = interpret $ \_ -> \case
  InspectProjections contract code (RootDefinition _ _ _ _ _ _ _ registrations _)
    | null registrations -> pure (Right [])
    | otherwise -> runExceptT $ do
        source <- either (throwE . pure . errorDiagnostic "projection.source") pure (Schema.projectionSource (files code))
        Schema.InspectedVocabulary actual _ entries <- ExceptT (Schema.inspectSchema source)
        unless (vocabularyId actual == vocabularyId contract &&
                [(Text.unpack n,Text.unpack b) | ProjectionDescriptor n b _ _ <- entries] == registrations)
          (throwE [errorDiagnostic "projection.description" "Projection catalogue disagrees with the selected source"])
        pure entries

  OpenCapturedSource tree -> openSource tree
  LoadSourceAt repository revision prefix -> do
    captured <- Git.readTreeExcluding repository revision prefix [assertionsLocation, recipesLocation, recipeStatesLocation]
    either (pure . Left) openSource captured
  OpenCapturedRoot tree -> openTree tree
  LoadRootAt repository revision prefix -> do
    captured <- Git.readTreeAt repository revision prefix
    either (pure . Left) (openTree) captured
  LoadRootMaterialAt repository revision prefix source -> loadMaterial repository revision prefix source Nothing
  LoadRootMaterialWithContracts repository revision prefix source contracts -> loadMaterial repository revision prefix source (Just contracts)

loadMaterial :: (Git.Git :> es, RootStore :> es, GuestCompilation :> es, GuestInspection :> es)
  => Repository -> GitRevision -> TreePath -> SourceRoot -> Maybe [(NamedRecipe RecipeDefinition,String,CheckedContract)]
  -> Eff es (Either [Diagnostic] Root)
loadMaterial repository revision prefix source@(SourceRoot contract code _ _) knownContracts = runExceptT $ do
  location <- checked (relativePath (case prefix of
    WholeTree -> relativeName assertionsLocation
    Subtree path -> relativeName path ++ "/" ++ relativeName assertionsLocation))
  bytesAtRoot <- ExceptT (Git.readFileAt repository revision location)
  assertionBytes <- maybe (throwE [errorDiagnostic "assertion.missing" "Missing root/assertions.jsonl. An empty KB requires an empty file."]) pure bytesAtRoot
  assertionFiles <- checked (fileTree [(assertionsLocation,assertionBytes)])
  recipePath <- checked (relativePath (case prefix of
    WholeTree -> relativeName recipesLocation
    Subtree path -> relativeName path ++ "/" ++ relativeName recipesLocation))
  recipeBytes <- ExceptT (Git.readFileAt repository revision recipePath)
  statePath <- checked (relativePath (case prefix of
    WholeTree -> relativeName recipeStatesLocation
    Subtree path -> relativeName path ++ "/" ++ relativeName recipeStatesLocation))
  presentStates <- ExceptT (Git.readDirectoryAt repository revision (Subtree statePath))
  stateEntries <- case presentStates of
    Nothing -> pure []
    Just _ -> do
      tree <- ExceptT (Git.readTreeAt repository revision (Subtree statePath))
      traverse (\(p,b) -> do
        path <- checked (relativePath (relativeName recipeStatesLocation ++ "/" ++ relativeName p))
        pure (path,b)) (files tree)
  recipeTree <- checked (fileTree (maybe [] (\bytes -> [(recipesLocation,bytes)]) recipeBytes ++ stateEntries))
  recipes <- case knownContracts of
    Nothing -> ExceptT (loadRecipes source recipeTree)
    Just contracts -> do
      definitions <- ExceptT (readRootRecipes recipeTree)
      unless (definitions == [definition | (definition,_,_) <- contracts])
        (throwE [errorDiagnostic "recipe.definition-changed" "Recipe definitions differ from the prepared target-build contracts"])
      ExceptT (readRecipeStates contracts recipeTree)
  pure (Root contract assertionFiles code recipes)
openTree
  :: (Schema.SchemaInspection :> es, RootStore :> es, GuestCompilation :> es, GuestInspection :> es)
  => FileTree -> Eff es (Either [Diagnostic] Root)
openTree tree = runExceptT $ do
  (root,_) <- ExceptT (openInput tree)
  _ <- ExceptT (loadRootValueForChecking root)
  pure root

openInput
  :: (Schema.SchemaInspection :> es, RootStore :> es, GuestCompilation :> es, GuestInspection :> es)
  => FileTree -> Eff es (Either [Diagnostic] (Root, [RelativePath]))
openInput tree = runExceptT $ do
  source@(SourceRoot contract code _ closure) <- ExceptT (openSource tree)
  assertionFiles <- checked (fileTree [(p,b) | (p,b) <- files tree, isAssertionPath p])
  recipes <- ExceptT (loadRecipes source tree)
  pure (Root contract assertionFiles code recipes, closure)

loadRecipes :: (RootStore :> es, GuestCompilation :> es, GuestInspection :> es)
  => SourceRoot -> FileTree -> Eff es (Either [Diagnostic] [NamedRecipe StoredRecipe])
loadRecipes source tree = runExceptT $ do
  definitions <- ExceptT (readRootRecipes tree)
  contracts <- ExceptT (inspectRecipeContracts source definitions)
  ExceptT (readRecipeStates contracts tree)

openSource
  :: (Schema.SchemaInspection :> es, RootStore :> es)
  => FileTree -> Eff es (Either [Diagnostic] SourceRoot)
openSource tree = runExceptT $ do
  definition <- ExceptT (readRootDefinition tree)
  unless (all (\(p,_) -> relativeName p /= "facts" && not ("facts/" `isPrefixOf` relativeName p)) (files tree))
    (throwE [errorDiagnostic "assertion.layout" legacyLayout])
  source <- checked (Schema.schemaSource (files tree))
  Schema.InspectedVocabulary contract closure _ <- ExceptT (Schema.inspectSchema source)
  let (_, codeEntries) = partition (isRootMaterial . fst) (files tree)
  code <- checked (fileTree codeEntries)
  pure (SourceRoot contract code definition closure)

checked :: Either String a -> ExceptT [Diagnostic] (Eff es) a
checked = either (throwE . pure . errorDiagnostic "root.opening") pure
