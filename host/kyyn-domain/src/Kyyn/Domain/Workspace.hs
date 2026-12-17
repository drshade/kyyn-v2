module Kyyn.Domain.Workspace
  ( EvolutionState(..), EvolutionKind(..), WorkspaceManifest(..), WorkspaceSnapshot(..)
  , originator, projectWorkspace, matchesCapturedInputs, matchesQueryInputs
  ) where

import Data.List (isPrefixOf, stripPrefix)
import Kyyn.Domain.FileTree (FileTree, files, fileTree)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.Path (relativeName, relativePath)
import Kyyn.Domain.Root (assertionsLocation, recipesLocation)
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Types.Mandate (Principal)
import Kyyn.Types.KnowledgeBase (RecipeId)

data EvolutionState = Draft | Ready | Accepted deriving (Eq, Show)
data EvolutionKind = AdHoc | AssertionOnly Principal | RecipeBased RecipeId deriving (Eq, Show)

data WorkspaceManifest = WorkspaceManifest
  { proposedBy :: Maybe LocalCaller
  , acceptedBy :: Maybe LocalCaller
  , beforeRevision :: GitRevision
  , name :: String
  , explanation :: String
  , state :: EvolutionState
  , kind :: EvolutionKind
  } deriving (Eq, Show)

-- Assertion-only proposals carry the submitting principal in their kind.
originator :: WorkspaceManifest -> Maybe LocalCaller
originator (WorkspaceManifest _ _ _ _ _ _ (AssertionOnly who)) = Just (Impersonate who)
originator (WorkspaceManifest author _ _ _ _ _ _) = author

data WorkspaceSnapshot = WorkspaceSnapshot
  { manifest :: WorkspaceManifest
  , targetCode :: FileTree
  , changeSource :: FileTree
  , notes :: FileTree
  } deriving (Eq, Show)

projectWorkspace :: WorkspaceManifest -> FileTree -> Either String WorkspaceSnapshot
projectWorkspace manifest tree
  | any (not . allowed . relativeName . fst) (files tree) = Left "Unexpected file outside workspace layout"
  | any (\(p,_) -> relativeName p == targetAssertions || (targetAssertions ++ "/") `isPrefixOf` relativeName p) (files tree) =
      Left "Target assertions must be produced by the evolution"
  | any (\(p,_) -> relativeName p == "target/" ++ relativeName recipesLocation) (files tree) =
      Left "Target recipes must be produced by the evolution"
  | any (\(p,_) -> "target/recipes/" `isPrefixOf` relativeName p) (files tree) =
      Left "Target recipe state must be produced by the evolution"
  | otherwise = WorkspaceSnapshot manifest <$> subtree "target/" <*>
      subtree "change/" <*> subtree "notes/"
  where
    targetAssertions = "target/" ++ relativeName assertionsLocation
    allowed p = p `elem` ["manifest.dhall", "result.dhall"] || any (`isPrefixOf` p) ["target/", "change/", "notes/"]
    subtree prefix = traverse (\(p,b) -> (,b) <$> relativePath p)
      [(p,b) | (path,b) <- files tree, Just p <- [stripPrefix prefix (relativeName path)]] >>= fileTree

matchesCapturedInputs :: WorkspaceSnapshot -> WorkspaceSnapshot -> Bool
matchesCapturedInputs left right = inputs left == inputs right
  where
    inputs (WorkspaceSnapshot (WorkspaceManifest author _ revision name explanation _ kind) target change _) =
      (author, revision, name, explanation, kind, target, change)

-- Draft query execution ignores domain view files: they are served live, not evaluated (ADR 0018).
matchesQueryInputs :: WorkspaceSnapshot -> WorkspaceSnapshot -> Bool
matchesQueryInputs left right = inputs left == inputs right
  where
    inputs (WorkspaceSnapshot (WorkspaceManifest author _ revision name explanation _ kind) target change _) =
      (author, revision, name, explanation, kind, [file | file@(path,_) <- files target, not ("views/" `isPrefixOf` relativeName path)], change)
