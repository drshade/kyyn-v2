{-# LANGUAGE GADTs #-}
module Kyyn.Porcelain.Interpreter.RecipeCatalogue (runRecipeCatalogue) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FileTree (FileTree, fileTree)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..), knowledgeBasePath)
import Kyyn.Domain.Path (relativePath)
import Kyyn.Plumbing.Capability.Git (Git, readFileAt)
import Kyyn.Porcelain.Capability.RecipeCatalogue
import Kyyn.Porcelain.Capability.RootStore (RootStore, readRootRecipes)

runRecipeCatalogue :: (Git :> es, RootStore :> es) => Eff (RecipeCatalogue : es) a -> Eff es a
runRecipeCatalogue = interpret $ \_ request -> case request of
  LoadRecipesAt kb revision -> runExceptT $ do
    material <- readDocument kb revision "recipes.dhall"
    ExceptT (readRootRecipes material)

readDocument :: Git :> es => KnowledgeBase -> GitRevision -> String
  -> ExceptT [Diagnostic] (Eff es) FileTree
readDocument kb@(KnowledgeBase repository _) revision name = do
  local <- checked (relativePath name)
  path <- checked (relativePath ("root/" ++ name) >>= knowledgeBasePath kb)
  bytes <- ExceptT (readFileAt repository revision path)
  checked (fileTree (maybe [] (\value -> [(local,value)]) bytes))

checked :: Either String a -> ExceptT [Diagnostic] (Eff es) a
checked = either (throwE . pure . errorDiagnostic "kb.path") pure
