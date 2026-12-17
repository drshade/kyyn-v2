{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore) where

import Control.Monad (unless, forM_, filterM)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE, withExceptT)
import qualified Data.ByteString.Char8 as Bytes
import Data.List (stripPrefix, sort)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic (Diagnostic(Diagnostic), errorDiagnostic)
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import Kyyn.Domain.Publication (AcceptanceMode(..))
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Domain.Evolution
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.EvolutionReport (EvolutionReport(..), SourceDelta(..), deltaPath)
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Domain.Failure (OperationalFailure(..), StorageDiagnostic(..), StorageOperation(..))
import Kyyn.Domain.Git (Repository(..), TreePath(..))
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..), knowledgeBasePath, cacheLocation)
import Kyyn.Domain.Path (DirectoryScope, RelativePath, relativePath, relativeName, scopedPath, directoryScope)
import Kyyn.Domain.Root (Root(..), assertionsLocation, isAssertionPath, isRootMaterial)
import Kyyn.Porcelain.Protocol.RecipePersistence (encodeRecipeContracts, decodeRecipeContracts)
import Kyyn.Domain.Recipe (recipeId)
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), WorkspaceManifest(..), EvolutionState(Draft, Ready, Accepted))
import qualified Kyyn.Domain.Workspace as Workspace
import qualified Kyyn.Plumbing.Capability.FileSystem as FileSystem
import Kyyn.Plumbing.Protocol.SnapshotArchive (encodeAssertionArchive, decodeAssertionArchive)
import Kyyn.Plumbing.Capability.Failure (Failure, raiseFailure)
import qualified Kyyn.Plumbing.Capability.DhallHandling as DhallHandling
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..))
import Kyyn.Porcelain.Capability.EvolutionStore (EvolutionStore(..), StoredCandidate(..), workspaceLocation)
import qualified Kyyn.Porcelain.Capability.WorkspaceSnapshotCodec as WorkspaceSnapshotCodec
import qualified Kyyn.Porcelain.Capability.RootStore as RootStore
import Kyyn.Porcelain.Validated (validatedValue)

runEvolutionStore
  :: (FileSystem.FileSystem :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es,
      RootStore.RootStore :> es, DhallHandling.DhallHandling :> es, Failure :> es)
  => Eff (EvolutionStore : es) a -> Eff es a
runEvolutionStore = interpret $ \_ -> \case
  ReadEvolutionDetails workspace -> runExceptT $ do
    manifest <- localManifest workspace >>= requireWorkspace
    pure (summaryOf workspace manifest,manifest)
  RetainedSource workspace@(EvolutionWorkspace (KnowledgeBase (Repository scope) _) _) deltas -> runExceptT $ do
    manifest <- localManifest workspace >>= requireWorkspace
    path <- checked (workspaceLocation workspace >>= \p -> relativePath (relativeName p ++ "/target"))
    target <- checked (directoryScope (scopedPath scope path))
    let after (Added _ bytes) = Just bytes
        after (Modified _ _ bytes) = Just bytes
        after (Removed _ _) = Nothing
        differs delta = (/= after delta) <$> FileSystem.readOptionalBytes target (deltaPath delta)
    available <- ExceptT (Right <$> FileSystem.directoryExists target)
    drift <- if available then ExceptT (Right . Just . map deltaPath <$> filterM differs deltas) else pure Nothing
    pure (manifest,drift)
  ReadArchivedReport workspace@(EvolutionWorkspace (KnowledgeBase (Repository scope) _) identity) -> runExceptT $ do
    path <- checked (workspaceLocation workspace >>= \p -> relativePath (relativeName p ++ "/result.dhall"))
    bytes <- ExceptT (Right <$> FileSystem.readOptionalBytes scope path)
    let locate (Diagnostic level code message location) =
          Diagnostic level code (Text.pack (relativeName path ++ ": ") <> message) location
    withExceptT (map locate) $ do
      source <- maybe (throwE [errorDiagnostic "evolution.missing-report" "Accepted evolution has no archived report"]) pure bytes
      (owner,_,report) <- ExceptT (decodeReport source)
      unless (owner == identity) (throwE [errorDiagnostic "evolution.invalid-report" "Archived report belongs to another evolution"])
      pure report
  ListEvolutionIds kb@(KnowledgeBase (Repository scope) _) -> runExceptT $ do
    path <- checked (relativePath "evolutions" >>= knowledgeBasePath kb)
    location <- checked (directoryScope (scopedPath scope path))
    local <- ExceptT (Right <$> FileSystem.listDirectory location)
    let names = sort [relativeName p | p <- maybe [] id local]
        identities = [identity | name <- names, Right identity <- [evolutionId name]]
    pure identities
  ResolveEvolution kb identity -> runExceptT $ do
    EvolutionSummary workspace _ _ <- workspaceSummary kb identity >>= requireWorkspace
    pure workspace
  ReadEvolutionState (EvolutionWorkspace kb identity) -> runExceptT $ do
    EvolutionSummary _ _ state <- workspaceSummary kb identity >>= requireWorkspace
    pure state
  MarkReady workspace -> runExceptT (setState workspace Ready)
  MarkDraft workspace -> runExceptT (setState workspace Draft)
  ExportAcceptedWorkspace actor candidate -> runExceptT (acceptedWorkspace actor (fmap validatedValue candidate))
  PreviewAcceptedWorkspace candidate -> runExceptT (acceptedWorkspace (Ungoverned Nothing) candidate)
  ReadWorkspace location -> runExceptT (readWorkspace location)
  MatchesCapturedInputs (EvolutionContext kb identity _ captured) -> runExceptT $ do
    current <- readWorkspace (EvolutionWorkspace kb identity)
    pure (Workspace.matchesCapturedInputs captured current)
  SaveCandidate candidate -> storeCandidate "latest" candidate
  SaveCheckedCandidate (StoredCandidate allocated) (Candidate (EvolutionContext kb identity _ _) _ _) -> do
    parent <- candidateScope kb
    pointer <- stored WriteFile "checked" (relativePath ("checked/" ++ evolutionIdName identity))
    -- Promote the exact directory saved by this check, not a potentially newer latest pointer.
    FileSystem.replaceBytes parent pointer (Bytes.pack (relativeName allocated))
  LoadCandidate workspace -> loadCandidateAt "latest" workspace
  LoadCheckedCandidate workspace -> loadCandidateAt "checked" workspace

-- The retained workspace an accepting commit stores, with the report archived as result.dhall.
acceptedWorkspace :: (FileSystem.FileSystem :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, DhallHandling.DhallHandling :> es)
  => AcceptanceMode -> Candidate Root -> ExceptT [Diagnostic] (Eff es) (TreePath, FileTree)
acceptedWorkspace mode (Candidate (EvolutionContext kb@(KnowledgeBase (Repository scope) _) identity selectedBefore
    (WorkspaceSnapshot (WorkspaceManifest author _ selected name explanation _ kind) target change _)) report root) = do
  let acceptor = case mode of
        Governed actor -> Just actor
        Ungoverned actor -> actor
      Root after _ code _ = root
      revision = beforeRevision selectedBefore
  unless (revision == selected && target == code) (throwE [errorDiagnostic "evolution.archive-context"
    "Checked root or Before revision disagrees with captured workspace inputs"])
  notesPath <- checked (workspaceLocation (EvolutionWorkspace kb identity) >>= \p -> relativePath (relativeName p ++ "/notes"))
  notesScope <- checked (directoryScope (scopedPath scope notesPath))
  present <- ExceptT (Right <$> FileSystem.listDirectory notesScope)
  notes <- case present of
    Nothing -> checked (fileTree [])
    Just _ -> ExceptT (Right <$> FileSystem.readTree notesScope)
  -- Notes are deliberately outside capture. A direct principal reviewing
  -- a proposal must not endorse additional, unseen archive files.
  case mode of
    Governed (Impersonate _) -> unless (null (files notes)) $
      throwE [errorDiagnostic "proposal.notes" "Principal acceptance requires a proposal without notes"]
    _ -> pure ()
  encoded <- ExceptT (WorkspaceSnapshotCodec.encodeWorkspaceSnapshot
    (WorkspaceSnapshot (WorkspaceManifest author acceptor revision name explanation Accepted kind) target change notes))
  resultPath <- checked (relativePath "result.dhall")
  document <- ExceptT (encodeReport identity selectedBefore after report)
  archive <- checked (fileTree ((resultPath,document) : files encoded))
  destination <- checked (workspaceLocation (EvolutionWorkspace kb identity))
  pure (Subtree destination, archive)

storeCandidate :: (FileSystem.FileSystem :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, RootStore.RootStore :> es, DhallHandling.DhallHandling :> es, Failure :> es) => String -> Candidate Root -> Eff es StoredCandidate
storeCandidate prefix (Candidate (EvolutionContext kb identity selectedBefore
      snapshot@(WorkspaceSnapshot (WorkspaceManifest _ _ selected _ _ _ _) target _ _)) report root@(Root after assertionFiles code recipes)) = do
    parent <- candidateScope kb
    let revision = beforeRevision selectedBefore
    unless (revision == selected && code == target)
      (storageFailure WriteFile "candidate.dhall" "Candidate disagrees with its captured Before or target")
    _ <- RootStore.loadRootValueForChecking root >>= stored WriteFile "root"
    checkSavedReport WriteFile report
    capture <- WorkspaceSnapshotCodec.encodeWorkspaceSnapshot snapshot >>= stored WriteFile "capture"
    recipeFiles <- RootStore.encodeRootRecipes recipes >>= stored WriteFile "recipes.dhall"
    tree <- stored WriteFile "root" (fileTree (files recipeFiles ++ files assertionFiles ++ files code))
    let KnowledgeBase (Repository repositoryScope) _ = kb
    cache <- stored WriteFile (relativeName cacheLocation) (knowledgeBasePath kb cacheLocation)
    FileSystem.ensureIgnoredDirectory repositoryScope cache
    allocated <- FileSystem.createUniqueDirectory parent
    location <- stored WriteFile "candidate" (directoryScope (scopedPath parent allocated))
    writeTree location "capture/" capture
    writeTree location "root/" tree
    metadata <- stored WriteFile "candidate.dhall" (relativePath "candidate.dhall")
    document <- encodeReport identity selectedBefore after report >>= stored WriteFile "candidate.dhall"
    FileSystem.writeBytes location metadata document
    stateContracts <- encodeRecipeContracts recipes >>= stored WriteFile "recipe-contracts.dhall"
    contractsPath <- stored WriteFile "recipe-contracts.dhall" (relativePath "recipe-contracts.dhall")
    FileSystem.writeBytes location contractsPath stateContracts
    pointer <- stored WriteFile "latest" (relativePath (prefix ++ "/" ++ evolutionIdName identity))
    FileSystem.replaceBytes parent pointer (Bytes.pack (relativeName allocated))
    pure (StoredCandidate allocated)

loadCandidateAt :: (FileSystem.FileSystem :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, RootStore.RootStore :> es, DhallHandling.DhallHandling :> es, Failure :> es) => String -> EvolutionWorkspace -> Eff es (Either [Diagnostic] (Maybe (Candidate Root)))
loadCandidateAt prefix (EvolutionWorkspace kb identity) = do
    parent <- candidateScope kb
    pointer <- stored ReadFile "latest" (relativePath (prefix ++ "/" ++ evolutionIdName identity))
    selected <- FileSystem.readOptionalBytes parent pointer
    case selected of
      Nothing -> pure (Right Nothing)
      Just bytes -> do
        key <- stored ReadFile "latest" (evolutionId (Bytes.unpack bytes))
        path <- stored ReadFile "latest" (relativePath (evolutionIdName key))
        location <- stored ReadFile "candidate" (directoryScope (scopedPath parent path))
        tree <- FileSystem.readTree location
        case lookup "candidate.dhall" [(relativeName p,b) | (p,b) <- files tree] of
          Just metadata -> do
            decoded <- decodeReport metadata
            case decoded of
              Left diagnostics -> do
                let retry (Diagnostic level code message location') = Diagnostic level code
                      (Text.pack (evolutionIdName identity ++ " candidate.dhall: ") <> message <>
                       Text.pack ("\nRun kyyn-v2 evolution check " ++ evolutionIdName identity ++ " to replace the unreadable candidate.")) location'
                pure (Left (map retry diagnostics))
              Right (owner,after,report) -> do
                capture <- stored ReadFile "capture" (subtree "capture/" tree)
                captured <- WorkspaceSnapshotCodec.readWorkspaceSnapshot capture
                case captured of
                  Right snapshot@(WorkspaceSnapshot (WorkspaceManifest _ _ revision _ _ _ _) target _ _) -> do
                    rootFiles <- stored ReadFile "root" (subtree "root/" tree)
                    assertionFiles <- stored ReadFile ("root/" ++ relativeName assertionsLocation) (fileTree [(p,b) | (p,b) <- files rootFiles, isAssertionPath p])
                    code <- stored ReadFile "root" (fileTree [(p,b) | (p,b) <- files rootFiles, not (isRootMaterial p)])
                    definitions <- RootStore.readRootRecipes rootFiles >>= stored ReadFile "root/recipes.dhall"
                    contractBytes <- maybe (storageFailure ReadFile "recipe-contracts.dhall" "Missing candidate recipe contracts") pure
                      (lookup "recipe-contracts.dhall" [(relativeName p,b) | (p,b) <- files tree])
                    contracts <- decodeRecipeContracts contractBytes >>= stored ReadFile "recipe-contracts.dhall"
                    unless (sort [recipeKey | NamedRecipe recipeKey _ <- definitions] == sort [recipeKey | (recipeKey,_,_) <- contracts])
                      (storageFailure ReadFile "recipe-contracts.dhall" "Candidate recipe membership differs from its contracts")
                    resolved <- traverse (\definition@(NamedRecipe ident _) -> case [(name,contract) | (actual,name,contract) <- contracts, actual == ident] of
                      [(name,contract)] -> pure (definition,name,contract)
                      _ -> storageFailure ReadFile "recipe-contracts.dhall" "Missing or ambiguous recipe contract") definitions
                    recipes <- RootStore.readRecipeStates resolved rootFiles >>= stored ReadFile "root/recipes"
                    unless (code == target) (storageFailure ReadFile "root" "Saved root code differs from the captured target")
                    unless (owner == identity) (storageFailure ReadFile "candidate.dhall" "Saved result belongs to another evolution")
                    let root = Root after assertionFiles code recipes
                    _ <- RootStore.loadRootValueForChecking root >>= stored ReadFile "root"
                    checkSavedReport ReadFile report
                    pure (Right (Just (Candidate (EvolutionContext kb identity (Before revision) snapshot) report root)))
                  Left diagnostics -> pure (Left diagnostics)
          Nothing -> storageFailure ReadFile "candidate.dhall" "Missing candidate record"

workspaceSummary :: (WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, FileSystem.FileSystem :> es)
  => KnowledgeBase -> EvolutionId -> ExceptT [Diagnostic] (Eff es) (Maybe EvolutionSummary)
workspaceSummary kb identity = do
  let workspace = EvolutionWorkspace kb identity
  manifest <- localManifest workspace
  pure (summaryOf workspace <$> manifest)

summaryOf :: EvolutionWorkspace -> WorkspaceManifest -> EvolutionSummary
summaryOf workspace (WorkspaceManifest _ _ _ name _ state _) = EvolutionSummary workspace (EvolutionName name) state

setState :: (WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es, FileSystem.FileSystem :> es)
  => EvolutionWorkspace -> Workspace.EvolutionState -> ExceptT [Diagnostic] (Eff es) ()
setState workspace@(EvolutionWorkspace (KnowledgeBase (Repository scope) _) _) state = do
  WorkspaceManifest author _ before name explanation current kind <- localManifest workspace >>= requireWorkspace
  unless (current /= Accepted) (throwE [errorDiagnostic "evolution.already-accepted" "This evolution is already Accepted"])
  empty <- checked (fileTree [])
  encoded <- ExceptT (WorkspaceSnapshotCodec.encodeWorkspaceSnapshot
    (WorkspaceSnapshot (WorkspaceManifest author Nothing before name explanation state kind) empty empty empty))
  path <- manifestPath workspace
  source <- checked $ maybe (Left "Missing encoded manifest") Right
    (lookup "manifest.dhall" [(relativeName p,b) | (p,b) <- files encoded])
  ExceptT (Right <$> FileSystem.replaceBytes scope path source)

manifestPath :: EvolutionWorkspace -> ExceptT [Diagnostic] (Eff es) RelativePath
manifestPath workspace = checked
  (workspaceLocation workspace >>= \p -> relativePath (relativeName p ++ "/manifest.dhall"))

localManifest :: (FileSystem.FileSystem :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es)
  => EvolutionWorkspace -> ExceptT [Diagnostic] (Eff es) (Maybe WorkspaceManifest)
localManifest workspace@(EvolutionWorkspace (KnowledgeBase (Repository scope) _) _) = do
  path <- manifestPath workspace
  bytes <- ExceptT (Right <$> FileSystem.readOptionalBytes scope path)
  traverse decodeManifest bytes

decodeManifest :: WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es
  => Bytes.ByteString -> ExceptT [Diagnostic] (Eff es) WorkspaceManifest
decodeManifest bytes = do
  path <- checked (relativePath "manifest.dhall")
  tree <- checked (fileTree [(path,bytes)])
  WorkspaceSnapshot manifest _ _ _ <- ExceptT (WorkspaceSnapshotCodec.readWorkspaceSnapshot tree)
  pure manifest

requireWorkspace :: Maybe a -> ExceptT [Diagnostic] (Eff es) a
requireWorkspace = maybe (throwE [errorDiagnostic "evolution.unknown" "No evolution workspace manifest was found"]) pure

checkSavedReport :: (DhallHandling.DhallHandling :> es, Failure :> es) => StorageOperation -> EvolutionReport -> Eff es ()
checkSavedReport operation (EvolutionReport _ steps _ _) = do
  unless (length [() | SnapshotStep TargetProjection _ _ <- steps] == 1)
    (storageFailure operation "candidate.dhall" "Stored report must contain one target projection")
  forM_ steps $ \(SnapshotStep _ _ changes) -> forM_ changes $ \change -> case change of
    SnapshotRecipeChange (RecipeId identity) before after -> do
      present before after
      _ <- stored operation "candidate.dhall" (recipeId (Text.unpack identity))
      pure ()
    KnowledgeChange _ -> pure ()
  where
    present :: Failure :> xs => Maybe a -> Maybe a -> Eff xs ()
    present before after = unless (maybe False (const True) before || maybe False (const True) after)
      (storageFailure operation "candidate.dhall" "Change has neither a before nor an after value")

candidateScope :: Failure :> es => KnowledgeBase -> Eff es DirectoryScope
candidateScope kb@(KnowledgeBase (Repository scope) _) = stored ReadDirectoryTree ".kyyn/candidates" $ do
  path <- relativePath (relativeName cacheLocation ++ "/candidates") >>= knowledgeBasePath kb
  directoryScope (scopedPath scope path)

writeTree :: (FileSystem.FileSystem :> es, Failure :> es) => DirectoryScope -> String -> FileTree -> Eff es ()
writeTree scope prefix tree = forM_ (files tree) $ \(path,bytes) -> do
  destination <- stored WriteFile prefix (relativePath (prefix ++ relativeName path))
  FileSystem.writeBytes scope destination bytes

subtree :: String -> FileTree -> Either String FileTree
subtree prefix tree = traverse (\(p,b) -> (,b) <$> relativePath p)
  [(p,b) | (path,b) <- files tree, Just p <- [stripPrefix prefix (relativeName path)]] >>= fileTree

stored :: (Show e, Failure :> es) => StorageOperation -> FilePath -> Either e a -> Eff es a
stored operation path = either (storageFailure operation path . show) pure

storageFailure :: Failure :> es => StorageOperation -> FilePath -> String -> Eff es a
storageFailure operation path = raiseFailure . StorageUnavailable . StorageDiagnostic operation path

readWorkspace
  :: (FileSystem.FileSystem :> es, WorkspaceSnapshotCodec.WorkspaceSnapshotCodec :> es)
  => EvolutionWorkspace -> ExceptT [Diagnostic] (Eff es) WorkspaceSnapshot
readWorkspace (EvolutionWorkspace kb@(KnowledgeBase (Repository scope) _) identity) = do
  path <- checked (workspaceLocation (EvolutionWorkspace kb identity))
  location <- checked (directoryScope (scopedPath scope path))
  tree <- ExceptT (Right <$> FileSystem.readTree location)
  ExceptT (WorkspaceSnapshotCodec.readWorkspaceSnapshot tree)

checked :: Either String a -> ExceptT [Diagnostic] (Eff es) a
checked = either (throwE . pure . errorDiagnostic "evolution.capture") pure

encodeReport :: DhallHandling.DhallHandling :> es => EvolutionId -> Before -> CheckedVocabulary -> EvolutionReport
  -> Eff es (Either [Diagnostic] Bytes.ByteString)
encodeReport identity _ = encodeAssertionArchive identity

decodeReport :: DhallHandling.DhallHandling :> es => Bytes.ByteString
  -> Eff es (Either [Diagnostic] (EvolutionId,CheckedVocabulary,EvolutionReport))
decodeReport = decodeAssertionArchive
