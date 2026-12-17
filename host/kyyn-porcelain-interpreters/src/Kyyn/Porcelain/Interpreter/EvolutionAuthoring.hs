{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.EvolutionAuthoring (runEvolutionAuthoring) where

import Control.Monad (unless, forM_)
import Kyyn.Porcelain.Interpreter.EvolutionScope (checkScope)
import Kyyn.Domain.SourceProposal (sourceSteps)
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.EvolutionScope (ScopeReport(..), effectClaim)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.ByteString.Char8 as Bytes
import Kyyn.Porcelain.Protocol.AssertionOnly (planAssertions)
import Kyyn.Porcelain.Protocol.InputTypes (scaffoldInputTypes)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Evolution
import Kyyn.Domain.Mandate (LocalCaller)
import Kyyn.Domain.AssertionProposal (AssertionProposal)
import Kyyn.Domain.Recipe (StoredRecipe(..))
import Kyyn.Domain.FileTree (fileTree, files)
import Kyyn.Domain.Git (Repository(..), TreePath(..), GitRevision, revisionName)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..), knowledgeBasePath)
import Kyyn.Domain.Path (relativePath, relativeName, scopedPath, directoryScope)
import Kyyn.Domain.Root (Root(..), SourceRoot(..), isRootMaterial)
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), WorkspaceManifest(..), EvolutionState(Draft), EvolutionKind(..))
import Kyyn.Types.KnowledgeBase (RecipeId(..), NamedRecipe(..))
import qualified Kyyn.Plumbing.Capability.FileSystem as FileSystem
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling)
import Kyyn.Plumbing.Protocol.AssertionProposal (proposalChange)
import Kyyn.Plumbing.Protocol.Evolution (identityEvolutionSource)
import Kyyn.Plumbing.Protocol.RecipeEvolution (identityRecipeEvolutionSource)
import Kyyn.Porcelain.Capability.EvolutionAuthoring (EvolutionAuthoring(..))
import qualified Kyyn.Porcelain.Capability.EvolutionStore as EvolutionStore
import qualified Kyyn.Porcelain.Capability.RootOpening as RootOpening
import Kyyn.Porcelain.Capability.RootStore (RootStore, rootLocation, readRootDefinition)
import Kyyn.Plumbing.Capability.Git (Git)
import qualified Kyyn.Plumbing.Capability.Git as Git
import Kyyn.Porcelain.Protocol.StoredSnapshot (readStoredSnapshot)
import qualified Kyyn.Porcelain.Capability.WorkspaceSnapshotCodec as WorkspaceSnapshotCodec

runEvolutionAuthoring
  :: (RootStore :> es, Git :> es,
      EvolutionStore.EvolutionStore :> es, RootOpening.RootOpening :> es,
      WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, FileSystem.FileSystem :> es, DhallHandling :> es)
  => Eff (EvolutionAuthoring : es) a -> Eff es a
runEvolutionAuthoring = interpret $ \_ -> \case
  ObserveSource (CapturedEvolution (EvolutionContext _ _ _ (WorkspaceSnapshot _ target _ _)) _ before) -> runExceptT $ do
    (ScopeReport _ effects,_,_) <- ExceptT (checkScope before target [])
    pure (map effectClaim effects)
  VerifySource before after report@(EvolutionReport plugins _ scope@(ScopeReport claims _) deltas) -> runExceptT $ do
    let refused = [errorDiagnostic "proposal.invalid" "Source report differs from the checked proposal"]
    observed <- ExceptT (checkScope before after claims)
    unless (observed == (scope,plugins,deltas)) (throwE refused)
    initial <- ExceptT (readStoredSnapshot before)
    target <- ExceptT (readStoredSnapshot after)
    maybe (throwE refused) pure (sourceSteps initial target report)
  PlanAssertions base source -> planAssertions base source
  WriteProposal kb snapshot -> runExceptT (allocate kb snapshot)
  CreateEvolution author kb name revision kind inputTypes -> create author kb name revision kind Nothing inputTypes
  CreateAssertionProposal author kb name revision recipe proposal -> create author kb name revision (RecipeBased recipe) (Just proposal) False
  CaptureEvolution location@(EvolutionWorkspace kb@(KnowledgeBase repository _) identity) -> runExceptT $ do
    snapshot@(WorkspaceSnapshot (WorkspaceManifest _ _ revision _ _ _ kind) target _ _) <- ExceptT (EvolutionStore.readWorkspace location)
    rootPath <- checked (rootLocation kb)
    material <- ExceptT (Git.readTreeAt repository revision (Subtree rootPath))
    stored <- ExceptT (readStoredSnapshot material)
    code <- checked (fileTree [(path,bytes) | (path,bytes) <- files material, not (isRootMaterial path)])
    case kind of
      AssertionOnly _ -> throwE [errorDiagnostic "proposal.source" "Assertion-only proposals carry no executable change"]
      AdHoc -> pure ()
      RecipeBased _ -> unless (target == code) (throwE [errorDiagnostic "recipe.artifacts-changed"
        "Recipe-based evolutions preserve source and configuration; use an ad hoc evolution to change them"])
    pure (CapturedEvolution (EvolutionContext kb identity (Before revision) snapshot) stored code)

create :: (RootOpening.RootOpening :> es, RootStore :> es, Git :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es,
    FileSystem.FileSystem :> es, DhallHandling :> es)
  => Maybe LocalCaller -> KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind -> Maybe AssertionProposal -> Bool
  -> Eff es (Either [Diagnostic] EvolutionWorkspace)
create author kb@(KnowledgeBase repository _) (EvolutionName name) revision kind proposal inputTypes = runExceptT $ do
    rootPath <- checked (rootLocation kb)
    empty <- checked (fileTree [])
    entryPath <- checked (relativePath "Evolution.hs")
    (code,change) <- case kind of
      AssertionOnly _ -> throwE [errorDiagnostic "proposal.required" "Use evolution propose to supply assertion data"]
      AdHoc -> do
        material <- ExceptT (Git.readTreeAt repository revision (Subtree rootPath))
        stored <- ExceptT (readStoredSnapshot material)
        code <- checked (fileTree [(path,bytes) | (path,bytes) <- files material, not (isRootMaterial path)])
        _ <- ExceptT (readRootDefinition code)
        (helpers,notes) <- if inputTypes then ExceptT (pure (scaffoldInputTypes (revisionName revision) stored)) else pure (empty,[])
        notePath <- checked (relativePath "Input/README.md")
        let note = [(notePath,Bytes.pack (unlines ("# Stored input types" : "" : notes))) | inputTypes]
        change <- checked (fileTree ((entryPath,identityEvolutionSource) : files helpers ++ note))
        pure (code,change)
      RecipeBased (RecipeId ident) -> do
        unless (not inputTypes) (throwE [errorDiagnostic "evolution.input-types" "--input-types applies to ad hoc evolutions"] )
        source@(SourceRoot contract code _ _) <-
          ExceptT (RootOpening.loadSourceAt repository revision (Subtree rootPath))
        Root _ _ _ recipes <- ExceptT (RootOpening.loadRootMaterialAt repository revision (Subtree rootPath) source)
        state <- case [state | NamedRecipe (RecipeId actual) (StoredRecipe _ _ state _) <- recipes, actual == ident] of
          [state] -> pure state
          _ -> throwE [errorDiagnostic "recipe.unknown" "The selected recipe must exist in Before"]
        change <- case proposal of
          Nothing -> checked (fileTree [(entryPath,identityRecipeEvolutionSource)])
          Just value -> ExceptT (proposalChange contract state value)
        pure (code,change)
    allocate kb (WorkspaceSnapshot (WorkspaceManifest author Nothing revision name "" Draft kind) code change empty)

allocate :: (WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, FileSystem.FileSystem :> es)
  => KnowledgeBase -> WorkspaceSnapshot -> ExceptT [Diagnostic] (Eff es) EvolutionWorkspace
allocate kb@(KnowledgeBase (Repository scope) _) snapshot@(WorkspaceSnapshot (WorkspaceManifest _ _ _ name _ _ _) _ _ _) = do
    tree <- ExceptT (WorkspaceSnapshotCodec.encodeWorkspaceSnapshot snapshot)
    parentPath <- checked (relativePath "evolutions" >>= knowledgeBasePath kb)
    parent <- checked (directoryScope (scopedPath scope parentPath))
    entries <- ExceptT (Right <$> FileSystem.listDirectory parent)
    identity <- checked (nextEvolutionId
      [known | path <- maybe [] id entries, Right known <- [evolutionId (relativeName path)]] (EvolutionName name))
    allocated <- checked (relativePath (evolutionIdName identity))
    location <- checked (directoryScope (scopedPath parent allocated))
    ExceptT (Right <$> FileSystem.ensureDirectory parent)
    created <- ExceptT (Right <$> FileSystem.createDirectory location)
    unless created (throwE [errorDiagnostic "evolution.exists"
      (evolutionIdName identity ++ " already exists; create the evolution again with a new local sequence")])
    forM_ (files tree) $ \(path,bytes) -> ExceptT (Right <$> FileSystem.writeBytes location path bytes)
    pure (EvolutionWorkspace kb identity)

checked :: Either String a -> ExceptT [Diagnostic] (Eff es) a
checked = either (throwE . pure . errorDiagnostic "evolution.capture") pure
