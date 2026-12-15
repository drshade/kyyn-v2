{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.RootStore
  ( RootStore(..), readRootDefinition, checkRootValue, materializeRoot, loadRootValueForChecking
  , readViews, readExamples, encodeExample, exportRootFiles, candidateRootFiles, sameDocumentValue, readRootRecipes
  , readRecipeStates, encodeRootRecipes, checkRecipeValue, readEntity, readAttribute, rootLocation ) where

import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Contract (CheckedContract)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import Kyyn.Types.KnowledgeBase (NamedRecipe)
import qualified Kyyn.Domain.Recipe as Value
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.View (ViewDefinition)
import Kyyn.Domain.Root (Root(..), RootDefinition, CheckedValue)
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Domain.Example (Example)
import Kyyn.Domain.Query (QueryDescriptor)
import Kyyn.Porcelain.Validated (Validated)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase, knowledgeBasePath)
import Kyyn.Domain.Path (RelativePath, relativePath)

rootLocation :: KnowledgeBase -> Either String RelativePath
rootLocation kb = relativePath "root" >>= knowledgeBasePath kb

data RootStore :: Effect where
  ReadViews :: FileTree -> RootStore m (Either [Diagnostic] [ViewDefinition])
  ReadRootDefinition :: FileTree -> RootStore m (Either [Diagnostic] RootDefinition)
  ReadRootRecipes :: FileTree -> RootStore m (Either [Diagnostic] [NamedRecipe Value.RecipeDefinition])
  ReadRecipeStates :: [(NamedRecipe Value.RecipeDefinition, String, CheckedContract)] -> FileTree
    -> RootStore m (Either [Diagnostic] [NamedRecipe Value.StoredRecipe])
  EncodeRootRecipes :: [NamedRecipe Value.StoredRecipe] -> RootStore m (Either [Diagnostic] FileTree)
  CheckRecipeValue :: CheckedContract -> Value -> RootStore m (Either [Diagnostic] CheckedValue)
  CheckRootValue :: CheckedVocabulary -> Value -> RootStore m (Either [Diagnostic] CheckedValue)
  MaterializeRoot :: CheckedVocabulary -> FileTree -> Value.KnowledgeBase CheckedValue Value.StoredRecipe -> RootStore m (Either [Diagnostic] Root)
  LoadRootValueForChecking :: Root -> RootStore m (Either [Diagnostic] CheckedValue)
  ReadAttribute :: Validated Root -> K.AttributeId -> RootStore m (Either [Diagnostic] [(K.EntityId,K.Value)])
  ReadEntity :: Validated Root -> K.EntityId -> RootStore m (Either [Diagnostic] [(K.AttributeId,K.Value)])
  ReadExamples :: Root -> [QueryDescriptor] -> RootStore m (Either [Diagnostic] [Example])
  EncodeExample :: Example -> RootStore m (Either [Diagnostic] FileTree)
  ExportRootFiles :: Validated Root -> RootStore m (Either [Diagnostic] FileTree)
  SameDocumentValue :: RelativePath -> ByteString -> ByteString -> RootStore m Bool

type instance DispatchOf RootStore = Dynamic

readRootDefinition :: RootStore :> es => FileTree -> Eff es (Either [Diagnostic] RootDefinition)
readRootDefinition = send . ReadRootDefinition

readRootRecipes :: RootStore :> es => FileTree -> Eff es (Either [Diagnostic] [NamedRecipe Value.RecipeDefinition])
readRootRecipes = send . ReadRootRecipes

readRecipeStates :: RootStore :> es => [(NamedRecipe Value.RecipeDefinition, String, CheckedContract)] -> FileTree
  -> Eff es (Either [Diagnostic] [NamedRecipe Value.StoredRecipe])
readRecipeStates definitions = send . ReadRecipeStates definitions

encodeRootRecipes :: RootStore :> es => [NamedRecipe Value.StoredRecipe] -> Eff es (Either [Diagnostic] FileTree)
encodeRootRecipes = send . EncodeRootRecipes

checkRecipeValue :: RootStore :> es => CheckedContract -> Value -> Eff es (Either [Diagnostic] CheckedValue)
checkRecipeValue contract = send . CheckRecipeValue contract

checkRootValue :: RootStore :> es => CheckedVocabulary -> Value -> Eff es (Either [Diagnostic] CheckedValue)
checkRootValue contract = send . CheckRootValue contract

materializeRoot :: RootStore :> es => CheckedVocabulary -> FileTree -> Value.KnowledgeBase CheckedValue Value.StoredRecipe -> Eff es (Either [Diagnostic] Root)
materializeRoot contract code = send . MaterializeRoot contract code

loadRootValueForChecking :: RootStore :> es => Root -> Eff es (Either [Diagnostic] CheckedValue)
loadRootValueForChecking = send . LoadRootValueForChecking

readAttribute :: RootStore :> es => Validated Root -> K.AttributeId -> Eff es (Either [Diagnostic] [(K.EntityId,K.Value)])
readAttribute root = send . ReadAttribute root

readEntity :: RootStore :> es => Validated Root -> K.EntityId -> Eff es (Either [Diagnostic] [(K.AttributeId,K.Value)])
readEntity root = send . ReadEntity root

readExamples :: RootStore :> es => Root -> [QueryDescriptor] -> Eff es (Either [Diagnostic] [Example])
readExamples root = send . ReadExamples root

encodeExample :: RootStore :> es => Example -> Eff es (Either [Diagnostic] FileTree)
encodeExample = send . EncodeExample

exportRootFiles :: RootStore :> es => Validated Root -> Eff es (Either [Diagnostic] FileTree)
exportRootFiles = send . ExportRootFiles

-- Whether two versions of a stored Dhall document hold the same value, so that
-- replacing one with the other changes only its text. False when either cannot be read.
sameDocumentValue :: RootStore :> es => RelativePath -> ByteString -> ByteString -> Eff es Bool
sameDocumentValue path before = send . SameDocumentValue path before

-- The files exportRootFiles would write, for a candidate that has not been validated.
candidateRootFiles :: RootStore :> es => Root -> Eff es (Either [Diagnostic] FileTree)
candidateRootFiles (Root _ assertionFiles code recipes) = do
  encoded <- encodeRootRecipes recipes
  pure (encoded >>= \recipeFiles -> either (Left . pure . errorDiagnostic "root.storage") Right
    (fileTree (files recipeFiles ++ files assertionFiles ++ files code)))

readViews :: RootStore :> es => FileTree -> Eff es (Either [Diagnostic] [ViewDefinition])
readViews = send . ReadViews
