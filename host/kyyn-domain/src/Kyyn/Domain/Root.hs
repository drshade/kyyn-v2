{-# LANGUAGE DuplicateRecordFields #-}
module Kyyn.Domain.Root (Root(..), SourceRoot(..), RootDefinition(..), CheckedValue(..), assertionsLocation, isAssertionPath, recipesLocation, recipeStatesLocation, isRootMaterial
  , pluginPackagesLocation, pluginSourceLocation, pluginOriginLocation, pluginManifestLocation, pluginPackageExclusions) where

import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import Kyyn.Domain.Recipe (StoredRecipe)
import Kyyn.Types.KnowledgeBase (NamedRecipe)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.Query (QueryDefinition)
import Kyyn.Domain.Output (OutputDefinition)
import Kyyn.Domain.Tool (ToolDefinition)
import Kyyn.Domain.Value (CheckedValue(..))
import Data.Text (Text)
import Data.List (isPrefixOf)
import Kyyn.Domain.Path (RelativePath, relativePath, relativeName)

-- Root-owned files outside this location are code, examples or auxiliary material.
assertionsLocation :: RelativePath
assertionsLocation = either error id (relativePath "assertions.jsonl")

recipesLocation :: RelativePath
recipesLocation = either error id (relativePath "recipes.dhall")

recipeStatesLocation :: RelativePath
recipeStatesLocation = either error id (relativePath "recipes")

isRootMaterial :: RelativePath -> Bool
isRootMaterial path = isAssertionPath path || path == recipesLocation
  || path == recipeStatesLocation || "recipes/" `isPrefixOf` relativeName path

pluginPackagesLocation, pluginSourceLocation, pluginOriginLocation, pluginManifestLocation :: RelativePath
pluginPackagesLocation = either error id (relativePath "plugins/packages")
pluginSourceLocation = either error id (relativePath "source")
pluginOriginLocation = either error id (relativePath "origin.dhall")
pluginManifestLocation = either error id (relativePath "kyyn-plugin.dhall")

pluginPackageExclusions :: [RelativePath]
pluginPackageExclusions = map (either error id . relativePath) [".git", ".kyyn", "dist-newstyle", ".stack-work"]

isAssertionPath :: RelativePath -> Bool
isAssertionPath path = path == assertionsLocation

data Root = Root { schema :: CheckedVocabulary, assertionFiles :: FileTree, code :: FileTree, recipes :: [NamedRecipe StoredRecipe] } deriving (Eq, Show)
data SourceRoot = SourceRoot
  { schema :: CheckedVocabulary, code :: FileTree, definition :: RootDefinition
  , loadedSources :: [RelativePath] } deriving (Eq, Show)
data RootDefinition = RootDefinition
  { attributes :: [String], schemaMetadata :: String, validator :: String
  , queries :: [QueryDefinition], tools :: [ToolDefinition], sources :: FileTree, outputs :: [OutputDefinition]
  , projections :: [(String,String)], mandateBinding :: Maybe Text, manifesto :: Maybe Text }
  deriving (Eq, Show)
