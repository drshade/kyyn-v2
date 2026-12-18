{-# LANGUAGE DataKinds, GADTs, LambdaCase, OverloadedStrings #-}
module RootExportTests (rootExportTests) where

import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import GuestFixture (noGuest)

import Kyyn.Porcelain.Protocol.RecipePersistence (encodeRecipes)
import Control.Monad (unless)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Char8
import Data.List (partition)
import Effectful (Eff, IOE, runEff, runPureEff)
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.FileTree
import Kyyn.Domain.Git
import Kyyn.Domain.Path
import Kyyn.Domain.Root
import Kyyn.Domain.Evolution
import Kyyn.Domain.SnapshotReport (SnapshotStep(..), StepOrigin(..))
import Kyyn.Domain.EvolutionScope (ScopeReport(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Workspace
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Plumbing.Capability.Git
import Kyyn.Plumbing.Capability.Failure (Failure)
import qualified Kyyn.Plumbing.Capability.SchemaInspection as Schema
import qualified Kyyn.Plumbing.Capability.ProcessExecution as Process
import Kyyn.Plumbing.Interpreter.DhallHandling
import Kyyn.Plumbing.Interpreter.Failure
import Kyyn.Plumbing.Interpreter.FileSystem (runFileSystemIO)
import Kyyn.Plumbing.Protocol.SnapshotArchive (decodeAssertionArchive)
import Kyyn.Plumbing.Interpreter.Git
import Kyyn.Plumbing.Interpreter.ProcessExecution
import Kyyn.Porcelain.Capability.RootExecution
import Kyyn.Porcelain.RootExecution.Types (PreparedRoot(..))
import Kyyn.Porcelain.Capability.RootOpening (openCapturedRoot)
import Kyyn.Porcelain.Capability.EvolutionStore (exportAcceptedWorkspace)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Porcelain.Capability.RootStore
import Kyyn.Porcelain.Operation.Validation (checkRoot)
import Kyyn.Porcelain.Interpreter.RootStore
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Validated (validatedValue)
import System.Directory (createDirectoryIfMissing, findExecutable)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

rootExportTests :: Root -> IO ()
rootExportTests original@(Root contract facts code _) = withSystemTempDirectory "kyyn-root-export" $ \directory -> do
  executable <- findExecutable "git" >>= maybe (fail "Git required for root export integration") pure
  scope <- either fail pure (directoryScope directory)
  let path = either error id . relativePath
      tree = either error id . fileTree
      repo = Repository scope
      manifest = "{ model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ \"Example.todos\" ], schemaMetadata = \"Example.schemaMetadata\", validator = \"Example.validate\", queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, inputMetadata : Text, resultType : Text, resultMetadata : Text }, tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text } }"
      completeCode = tree ([(p,if relativeName p == "kb.dhall" then manifest else b) | (p,b) <- files code] ++ [(path "plugins/config/example.dhall","{ enabled = True }"),
        (path "assets/template.bin",Bytes.pack [0..255])])
      root = Root contract facts completeCode []
      storage action = runPureEff (runDhallHandling (runRootStore action))
      outcome = runPureEff . checkingMock root . runDhallHandling . runRootStore $ checkRoot root
  checked <- case outcome of
    Passed value _ -> pure value
    _ -> fail (show outcome)
  exported <- either (fail . show) pure (storage (exportRootFiles checked))
  recipeBytes <- either (fail . show) pure (runPureEff (runDhallHandling (encodeRecipes [])))
  unless (exported == tree ((recipesLocation,recipeBytes) : files facts ++ files completeCode) && validatedValue checked == root)
    (fail "Export substituted or rerendered the validated root")
  let process args = do
        result <- runEff . runFailure . runProcessExecutionIO $ Process.withProcess
          (Process.ProcessSpec executable args directory [("PATH",""),("LC_ALL","C"),("GIT_CONFIG_NOSYSTEM","1")]) $ do
            Process.closeStdin
            bytes <- Process.collectStdout
            status <- Process.awaitExit
            pure (bytes,status)
        case result of Right (bytes,Process.ProcessExit 0 _) -> pure bytes; _ -> fail (show result)
      command args = () <$ process args
      git :: Eff [Git, Process.ProcessExecution, Failure, IOE] a -> IO a
      git action = runEff (runFailure (runProcessExecutionIO (runGit executable [] action))) >>= either (fail . show) pure
      readGit :: Eff [Git, Process.ProcessExecution, Failure, IOE] (Either [Diagnostic] a) -> IO a
      readGit action = git action >>= either (fail . show) pure
  command ["init","-q","--ref-format=files","-b","main"]
  createDirectoryIfMissing True (directory </> "kb/root")
  createDirectoryIfMissing True (directory </> "kb/evolutions/e001")
  Bytes.writeFile (directory </> "kb/evolutions/e001/obsolete") "remove with complete archive replacement"
  Bytes.writeFile (directory </> "kb/root/obsolete") "delete on replacement"
  Bytes.writeFile (directory </> "outside") "committed outside"
  command ["add","kb","outside"]
  command ["-c","user.name=Fixture","-c","user.email=fixture@example.invalid","commit","-qm","base"]
  parent <- readGit (resolveRevision repo "HEAD")
  workspaceId <- either fail pure (evolutionId "e001")
  let kb = KnowledgeBase repo (Subtree (path "kb"))
      changeSource = tree [(path "Evolution.hs","captured change source")]
      captured = WorkspaceSnapshot (WorkspaceManifest Nothing Nothing parent "Export" "Fixed proposal" Ready AdHoc) completeCode changeSource (tree [])
      report = EvolutionReport [] [SnapshotStep TargetProjection (Rationale "Retain this explanation" []) []] (ScopeReport [[]] []) []
      candidate = Candidate (EvolutionContext kb workspaceId (Before parent) captured) report checked
  createDirectoryIfMissing True (directory </> "kb/evolutions/e001/notes")
  Bytes.writeFile (directory </> "kb/evolutions/e001/notes/review.md") "later review note"
  archiveResult <- runEff . runFailure . runFileSystemIO scope . noGitExport
    . runDhallHandling . runRootStore . runWorkspaceSnapshotCodec . runEvolutionStore $
      exportAcceptedWorkspace candidate
  archiveReplacement@(archivePrefix,archiveFiles) <- either (fail . show) pure archiveResult >>= either (fail . show) pure
  unless (archivePrefix == Subtree (path "kb/evolutions/e001")) (fail "Archive export returned wrong replacement prefix")
  Bytes.writeFile (directory </> "outside") "staged outside"
  command ["add","outside"]
  Bytes.writeFile (directory </> "outside") "unstaged outside"
  indexBefore <- Bytes.readFile (directory </> ".git/index")
  reexported <- either (fail . show) pure (storage (exportRootFiles checked))
  unless (reexported == exported) (fail "Export read live files after validation")
  let metadata = CommitMetadata (CommitIdentity "Author" "author@example.invalid" "1700000000 +0000")
        (CommitIdentity "Committer" "committer@example.invalid" "1700000001 +0000") "Export exact checked root"
  revision <- git (createCommit repo (GitTree [(Subtree (path "kb/root"),exported),archiveReplacement]) (Just parent) metadata)
  beforePublication <- readGit (resolveRevision repo "HEAD")
  unless (beforePublication == parent) (fail "Constructing exported-root commit moved head")
  updated <- git (compareAndSwapRef repo (LocalBranch "main") (Just parent) revision)
  unless (updated == RefUpdated) (fail "Expected-parent publication failed")
  reopened <- readGit (readTreeAt repo revision (Subtree (path "kb/root")))
  unless (reopened == exported) (fail "Committed files differ from the validated root export")
  reopenedArchive <- readGit (readTreeAt repo revision archivePrefix)
  unless (reopenedArchive == archiveFiles) (fail "Committed archive differed from exported capture/report/notes")
  recordBytes <- maybe (fail "Committed archive lacks result.dhall") pure (lookup (path "result.dhall") (files reopenedArchive))
  decodedRecord <- either (fail . show) pure (runPureEff (runDhallHandling (decodeAssertionArchive recordBytes)))
  unless (decodedRecord == (workspaceId,contract,report)) (fail "Committed record changed contracts/report")
  opened <- runEff . runFailure . runProcessExecutionIO . runGit executable [] . schemaMock contract
    . runDhallHandling . runRootStore . noGuest . runRootOpening $ openCapturedRoot reopened
  unless (opened == Right (Right (validatedValue checked))) (fail "Reopened Root differs from the validated input")
  contents <- process ["show",revisionName revision ++ ":outside"]
  unless (contents == "committed outside") (fail "Commit included unrelated staged or working changes")
  parents <- process ["show","-s","--format=%P",revisionName revision]
  unless (Char8.strip parents == Char8.pack (revisionName parent)) (fail "Exported commit has a different parent")
  currentIndex <- Bytes.readFile (directory </> ".git/index")
  liveOutside <- Bytes.readFile (directory </> "outside")
  unless (currentIndex == indexBefore && liveOutside == "unstaged outside")
    (fail "Export/commit/ref primitives modified the checkout")
  let (factEntries,codeEntries) = partition (\(p,_) -> relativeName p == "assertions.jsonl") (files reopened)
  reopenedValue <- either (fail . show) pure (storage (loadRootValueForChecking (Root contract (tree factEntries) (tree codeEntries) [])))
  originalValue <- either (fail . show) pure (storage (loadRootValueForChecking original))
  unless (reopenedValue == originalValue) (fail "Reopened committed facts changed")
  putStrLn "Validated root export composes with real Git commit/CAS: exact files, deletion, parent and unrelated checkout preservation passed."

noGitExport :: Eff (Git : es) a -> Eff es a
noGitExport = interpret $ \_ _ -> error "Archive export used Git"

checkingMock :: Root -> Eff (RootExecution : es) a -> Eff es a
checkingMock expected = interpret $ \_ -> \case
  PrepareRoot root -> same root >> pure (Right (PreparedRoot root "validator" (error "Unexpected bytecode use") [] [] [] Nothing))
  ValidateRoot root -> same (preparedRoot root) >> pure (Right (ValidationReport []))
  ExecuteProjection {} -> error "Unexpected projection execution"
  ExecuteQuery _ _ _ -> error "Unexpected query in export fixture"
  where
    same :: Root -> Eff xs ()
    same root = unless (root == expected) (error "Validation switched roots")

schemaMock :: CheckedVocabulary -> Eff (Schema.SchemaInspection : es) a -> Eff es a
schemaMock contract = interpret $ \_ -> \case
  Schema.InspectSchema _ -> pure (Right (Schema.InspectedVocabulary contract [] []))
