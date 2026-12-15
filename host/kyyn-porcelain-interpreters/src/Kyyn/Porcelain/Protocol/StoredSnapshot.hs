{-# LANGUAGE OverloadedStrings #-}
-- | Read accepted storage without inspecting or running its application.
module Kyyn.Porcelain.Protocol.StoredSnapshot (readStoredSnapshot) where

import Control.Monad (unless, forM)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Kyyn.Porcelain.Protocol.AssertionStore (loadStored)
import qualified Data.ByteString as Bytes
import Data.List (sort, isPrefixOf)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Effectful (Eff, (:>))
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FileTree (FileTree, files)
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.StoredSnapshot
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..))
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, inferValue)
import Kyyn.Porcelain.Protocol.RecipePersistence (decodeRecipes)

readStoredSnapshot :: DhallHandling :> es
  => FileTree -> Eff es (Either [Diagnostic] StoredSnapshot)
readStoredSnapshot tree = runExceptT $ do
  knowledge <- ExceptT (pure (loadStored tree))
  definitions <- ExceptT (decodeRecipes (lookup "recipes.dhall" entries))
  let statePaths = ["recipes/" ++ Text.unpack name ++ "/state.dhall" | NamedRecipe (RecipeId name) _ <- definitions]
      actualStates = [name | (name,_) <- entries, under "recipes" name]
  unless (sort statePaths == sort actualStates) (bad "Each recipe must have exactly one recipes/<id>/state.dhall file")
  states <- forM (zip definitions statePaths) $ \(NamedRecipe identity definition,path) ->
    NamedRecipe identity . RecordedRecipe definition <$> inferFile path
  pure (StoredSnapshot knowledge states)
  where
    entries = [(relativeName path,bytes) | (path,bytes) <- files tree]
    under prefix name = name == prefix || (prefix ++ "/") `isPrefixOf` name
    inferFile name = do
      bytes <- maybe (bad ("Missing file: " ++ name)) pure (lookup name entries)
      source <- checkedUtf8 bytes
      (shape,value) <- ExceptT (inferValue source)
      pure (RecordedValue shape value)

checkedUtf8 :: Bytes.ByteString -> ExceptT [Diagnostic] (Eff es) Text.Text
checkedUtf8 = checked . either (Left . show) Right . Text.decodeUtf8'

checked :: Either String a -> ExceptT [Diagnostic] (Eff es) a
checked = either bad pure

bad :: String -> ExceptT [Diagnostic] (Eff es) a
bad = throwE . pure . errorDiagnostic "evolution.snapshot"
