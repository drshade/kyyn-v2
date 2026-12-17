{-# LANGUAGE GADTs, LambdaCase, TupleSections #-}
module Kyyn.Porcelain.Interpreter.RootPublication (runRootPublication) where

import Control.Monad (unless)
import Data.List (sortOn)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret, send)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Evolution
import Kyyn.Domain.FileTree (FileChange(..), fileTree, files, treeChanges)
import Kyyn.Domain.Git
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Path (RelativePath, scopePath, relativeName, relativePath)
import Kyyn.Domain.Root (Root, isRootMaterial)
import Kyyn.Domain.Publication
import Kyyn.Domain.Workspace (EvolutionState(..))
import qualified Kyyn.Plumbing.Capability.Git as Git
import Kyyn.Porcelain.Capability.RootPublication (RootPublication(..))
import qualified Kyyn.Porcelain.Capability.EvolutionStore as EvolutionStore
import qualified Kyyn.Porcelain.Capability.RootStore as RootStore

runRootPublication
  :: (RootStore.RootStore :> es, EvolutionStore.EvolutionStore :> es, Git.Git :> es)
  => Eff (RootPublication : es) a -> Eff es a
runRootPublication = interpret $ \_ -> \case
  AcceptEvolution actor branch metadata candidate@(Candidate context@(EvolutionContext kb@(KnowledgeBase repository _)
      identity selectedBefore _) _ root) -> fmap (either id id) . runExceptT $ do
    let expected = beforeRevision selectedBefore
    state <- material (EvolutionStore.readEvolutionState (EvolutionWorkspace kb identity))
    unless (state == Ready) (refuse (NotReady state))
    requireBranch repository branch
    observed <- material (Git.resolveRevision repository "HEAD")
    unless (observed == expected) (refuse (BaseMismatch expected (Just observed)))
    rootPath <- material (pure (mapPath (RootStore.rootLocation kb)))
    overlaps <- liftEff (Git.checkoutChanges repository expected [rootPath])
    unless (null overlaps) (refuse (OverlappingEdits overlaps))
    matches <- material (EvolutionStore.matchesCapturedInputs context)
    unless matches (refuse (WorkspaceChanged identity))
    rootFiles <- material (RootStore.exportRootFiles root)
    archive@(archiveLocation, _) <- material (send (EvolutionStore.ExportAcceptedWorkspace actor candidate))
    archivePath <- case archiveLocation of
      Subtree path -> pure path
      WholeTree -> refuse (InvalidMaterial [errorDiagnostic "acceptance.archive-path" "Archive must occupy a subtree"])
    revision <- liftEff (Git.createCommit repository (GitTree [(Subtree rootPath, rootFiles), archive]) (Just expected) metadata)
    requireBranch repository branch
    update <- liftEff (Git.compareAndSwapRef repository branch (Just expected) revision)
    case update of
      RefUpdated -> do
        result <- liftEff (Git.synchronizeCheckout repository branch revision [rootPath, archivePath])
        pure (AcceptedCommit revision (syncOutcome repository revision [rootPath, archivePath] result))
      RefNotUpdated actual -> pure (NotAccepted (BaseMismatch expected actual))
  PreviewAcceptance candidate@(Candidate (EvolutionContext kb@(KnowledgeBase repository _) _ selectedBefore _) _ root) ->
    runExceptT (plannedPaths repository (beforeRevision selectedBefore) kb candidate root)

-- Mirrors AcceptEvolution's tree: the root and workspace subtrees are replaced whole.
plannedPaths :: (RootStore.RootStore :> es, EvolutionStore.EvolutionStore :> es, Git.Git :> es)
  => Repository -> GitRevision -> KnowledgeBase -> Candidate Root -> Root -> ExceptT [Diagnostic] (Eff es) [CommitPath]
plannedPaths repository before kb candidate root = do
  rootPath <- ExceptT (pure (mapPath (RootStore.rootLocation kb)))
  rootFiles <- ExceptT (RootStore.candidateRootFiles root)
  (archiveLocation, archive) <- ExceptT (EvolutionStore.previewAcceptedWorkspace candidate)
  archivePath <- case archiveLocation of
    Subtree path -> pure path
    WholeTree -> throwE [errorDiagnostic "acceptance.archive-path" "Archive must occupy a subtree"]
  (rootBefore, rootExecutable) <- committed rootPath
  (archiveBefore, archiveExecutable) <- committed archivePath
  let rootChanges = treeChanges rootBefore rootFiles
      archiveChanges = treeChanges archiveBefore archive
      -- An executable file kept with the same bytes is still rewritten: commits here store plain files.
      modeOnly executable planned changed = [local | local <- executable, local `elem` map fst (files planned), local `notElem` map fst changed]
  classified <- traverse (\(local, change) -> do
    path <- located rootPath local
    -- Only material Kyyn encodes can be a formatting-only rewrite; an authored file's edit is a source change.
    (kind, formattingOnly) <- case change of
      FileAdded -> pure (PathAdded, False)
      FileRemoved -> pure (PathDeleted, False)
      FileReplaced old new
        | isRootMaterial local -> (PathModified,) <$> liftEff (RootStore.sameDocumentValue local old new)
        | otherwise -> pure (PathModified, False)
    pure (CommitPath path kind (if formattingOnly then FormattingOnly
      else if isRootMaterial local then KnowledgeChange else SourceChange))) rootChanges
  rootModes <- traverse (\local -> (\path -> CommitPath path PathModified ModeOnly) <$> located rootPath local)
    (modeOnly rootExecutable rootFiles rootChanges)
  retained <- traverse (\(local, change) -> do
    path <- located archivePath local
    pure (CommitPath path (case change of FileAdded -> PathAdded; FileRemoved -> PathDeleted; FileReplaced _ _ -> PathModified)
      WorkspaceRecord)) archiveChanges
  archiveModes <- traverse (\local -> (\path -> CommitPath path PathModified ModeOnly) <$> located archivePath local)
    (modeOnly archiveExecutable archive archiveChanges)
  pure (ordered (classified ++ rootModes) ++ ordered (retained ++ archiveModes))
  where
    ordered = sortOn (\(CommitPath path _ _) -> relativeName path)
    committed prefix = do
      present <- ExceptT (Git.readDirectoryAt repository before (Subtree prefix))
      case present of
        Nothing -> (,[]) <$> either (throwE . pure . errorDiagnostic "acceptance.path") pure (fileTree [])
        Just _ -> (,) <$> ExceptT (Git.readTreeAt repository before (Subtree prefix))
          <*> ExceptT (Git.executableFilesAt repository before (Subtree prefix))
    located prefix local = either (throwE . pure . errorDiagnostic "acceptance.path") pure
      (relativePath (relativeName prefix ++ "/" ++ relativeName local))

requireBranch :: Git.Git :> es => Repository -> LocalBranch -> ExceptT AcceptanceResult (Eff es) ()
requireBranch repository selected = do
  actual <- liftEff (Git.checkedOutBranch repository)
  unless (actual == Just selected) (refuse (CheckoutMismatch selected actual))

syncOutcome :: Repository -> GitRevision -> [RelativePath] -> Either [Diagnostic] () -> WorkingTreeOutcome
syncOutcome (Repository scope) revision paths = either incomplete (const WorkingTreeUpdated)
  where
    incomplete diagnostics = WorkingTreeUpdateIncomplete (diagnostics ++
      [errorDiagnostic "acceptance.checkout-incomplete"
        ("Accepted at " ++ revisionName revision ++ ". Inspect git status first; this restores current HEAD " ++
         "and overwrites local edits to the root and this workspace. Inspect untracked files separately.\n" ++
         "git --literal-pathspecs -C " ++ quote (scopePath scope) ++ " restore --source=HEAD --staged --worktree -- " ++
         unwords (map (quote . relativeName) paths))])
    quote value = "'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) value ++ "'"

refuse :: AcceptanceProblem -> ExceptT AcceptanceResult (Eff es) a
refuse = throwE . NotAccepted

material :: Eff es (Either [Diagnostic] a) -> ExceptT AcceptanceResult (Eff es) a
material action = ExceptT (either (Left . NotAccepted . InvalidMaterial) Right <$> action)

mapPath :: Either String a -> Either [Diagnostic] a
mapPath = either (Left . pure . errorDiagnostic "acceptance.path") Right

liftEff :: Eff es a -> ExceptT e (Eff es) a
liftEff action = ExceptT (Right <$> action)
