-- Root/store/application integration using real Dhall/filesystem/Git and recording
-- schema/compiler/execution handlers. Includes capture, validation, candidate,
-- publication, checkout repair, recipes and discovery; not a real guest build journey.

{-# LANGUAGE DataKinds, GADTs, LambdaCase #-}
module Main (main) where

import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import qualified Kyyn.Domain.Vocabulary as V
import qualified Kyyn.Types.Vocabulary as TV
import qualified Kyyn.Types.Assertion as K
import GuestFixture (noGuest, fixtureText)
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation)
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection)

import qualified Kyyn.Domain.Recipe as KB

import Control.Monad (unless, forM_)
import Data.Aeson (Value, toJSON)
import qualified Data.ByteString as Bytes
import Data.List (sort)
import qualified Data.Text as T
import Data.Text (Text)
import Effectful (Eff, runPureEff)
import Effectful.Dispatch.Dynamic (interpret)
import ExecutionTests (executionTests)
import QueryExecutionTests (queryExecutionTests)
import ValidationTests (validationTests)
import RootExportTests (rootExportTests)
import WorkspaceTests (workspaceTests)
import EvolutionCaptureTests (evolutionCaptureTests)
import CandidateTests (candidateTests)
import EvolutionMetadataTests (evolutionMetadataTests)
import EvolutionScopeTests (evolutionScopeTests)
import Kyyn.Domain.Diagnostic (Diagnostic(..), errorDiagnostic)
import Kyyn.Domain.Git (Repository(..), TreePath(..), gitRevision)
import Kyyn.Domain.Path
import Kyyn.Domain.Root
import Kyyn.Domain.FileTree
import Kyyn.Types.SchemaMetadata
import Kyyn.Porcelain.Capability.RootStore
import Kyyn.Porcelain.Interpreter.RootStore
import Kyyn.Plumbing.Interpreter.DhallHandling
import Kyyn.Porcelain.Capability.RootOpening
import Kyyn.Porcelain.Interpreter.RootOpening
import qualified Kyyn.Plumbing.Capability.SchemaInspection as Schema
import qualified Kyyn.Plumbing.Capability.GuestCompilation.Types as Sources
import qualified Kyyn.Plumbing.Capability.Git as Git
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling)
import PublicationTests (publicationTests)
import InitializationTests (initializationTests)
import WorkspaceApiTests (workspaceApiTests)
import RecipeTests (recipeTests)
import RecipeInspectionTests (recipeInspectionTests)
import ToolBrokerTests (toolBrokerTests)
import DeliveryTests (deliveryTests)

main :: IO ()
main = do
  deliveryTests
  recipeTests
  toolBrokerTests
  initializationTests
  workspaceApiTests
  emptyContract <- right (TV.checkVocabulary (SchemaMetadata [] []) []) >>= right . V.checkElements
  emptyCode <- tree []
  emptyChecked <- right (runPureEff (runDhallHandling (runRootStore (checkRootValue emptyContract (rootValue [])))))
  emptyRoot@(Root _ emptySnapshot _ _) <- right
    (runPureEff (runDhallHandling (runRootStore (materializeRoot emptyContract emptyCode (KB.KnowledgeBase emptyChecked [])))))
  emptyReloaded <- right (runPureEff (runDhallHandling (runRootStore (loadRootValueForChecking emptyRoot))))
  unless (emptyReloaded == emptyChecked && map (relativeName . fst) (files emptySnapshot) == ["assertions.jsonl"])
    (fail "Empty root did not round-trip through a single JSONL file")
  key <- right (K.attributeIdFromText "todos")
  let selected = [("Example.todos",K.Descriptor key K.One fixtureText)]
  contract <- right (TV.checkVocabulary (SchemaMetadata [] []) selected) >>= right . V.checkElements
  recipeInspectionTests contract
  other <- right (TV.checkVocabulary (SchemaMetadata [RoleDecl "label" "Changed metadata" Title] []) selected) >>= right . V.checkElements
  code <- tree [("src/Schema.hs", "authored code"), ("kb.dhall", "selected schema"),("flake.nix","recorded fixture"),("flake.lock","recorded lock")]
  checked <- right (runPureEff (runDhallHandling (runRootStore (checkRootValue contract value))))
  root@(Root _ snapshot savedCode _) <- right (runPureEff (runDhallHandling (runRootStore (materializeRoot contract code (KB.KnowledgeBase checked [])))))
  unless (savedCode == code) (fail "Code snapshot changed")
  unless ("assertions.jsonl" `elem` map (relativeName . fst) (files snapshot)) (fail "Ordinary ID path is not readable")
  pathValue <- right (runPureEff (runDhallHandling (runRootStore (checkRootValue contract
    (rootValue [(name,"path test") | name <- ["todo-001", "A", "a", "index", "con", "com1", "~41", "../", "x.y", "🌍"]])))))
  pathsRoot <- right (runPureEff (runDhallHandling (runRootStore (materializeRoot contract code (KB.KnowledgeBase pathValue [])))))
  pathReloaded <- right (runPureEff (runDhallHandling (runRootStore (loadRootValueForChecking pathsRoot))))
  unless (pathReloaded == pathValue) (fail "Escaped names collided or changed IDs")
  rejected (runPureEff (runDhallHandling (runRootStore (checkRootValue contract (rootValue [("","invalid")])))))
  let reopen r = runPureEff (runDhallHandling (runRootStore (loadRootValueForChecking r)))
  reopenedFiles <- right (fileTree (files snapshot))
  reopened <- right (reopen (Root contract reopenedFiles code []))
  unless (reopened == checked) (fail "Reopening changed the root")
  rejected (runPureEff (runDhallHandling (runRootStore (materializeRoot other code (KB.KnowledgeBase checked [])))))
  forM_ [[("x","one"),("x","two")],[("x","one"),("x","one")]] $ \items ->
    rejected (runPureEff (runDhallHandling (runRootStore (checkRootValue contract (rootValue items)))))
  missing <- tree []
  rejected (reopen (Root contract missing code []))
  forM_ ["not json","[\"x\",\"missing\",true]\n","[\"x\",\"todos\",true]\n","[\"x\",\"todos\",\"one\"]"] $ \bytes -> do
    malformed <- tree [("assertions.jsonl",bytes)]
    rejected (reopen (Root contract malformed code []))
  overlap <- tree [("assertions.jsonl", "not code")]
  rejected (runPureEff (runDhallHandling (runRootStore (materializeRoot contract overlap (KB.KnowledgeBase checked [])))))
  a <- right (relativePath "a")
  ab <- right (relativePath "a/b")
  rejected (fileTree [(a,""),(a,"")])
  rejected (fileTree [(a,""),(ab,"")])
  unless (root == Root contract snapshot code []) (fail "Snapshot mutated")
  orderA <- tree [("a/c","one"),("a-b","two")]
  orderB <- tree [("a-b","two"),("a/c","one")]
  unless (orderA == orderB) (fail "FileTree depends on producer ordering")
  openingTests contract snapshot
  workspaceTests
  evolutionCaptureTests contract
  executionTests contract snapshot
  queryExecutionTests contract snapshot
  validationTests contract snapshot
  candidateTests contract snapshot
  evolutionMetadataTests contract
  rootExportTests root
  publicationTests root
  putStrLn "Root materialization/reopening, identities, membership and corruption checks passed."

openingTests :: CheckedVocabulary -> FileTree -> IO ()
openingTests contract factFiles = do
  evolutionScopeTests manifest
  authored <- tree [("src/Example.hs","authored source"),("kb.dhall",manifest),
    ("examples/retained.txt","required-example material"),("support.dhall","auxiliary code"),("flake.nix","recorded fixture"),("flake.lock","recorded lock")]
  captured <- right (fileTree (files authored ++ files factFiles))
  let execute :: Eff '[RootOpening, GuestCompilation, GuestInspection, RootStore, Git.Git, Schema.SchemaInspection, DhallHandling] a -> a
      execute action = runPureEff (runDhallHandling (schemaMock contract (gitMock captured
        (runRootStore (noGuest (runRootOpening action))))))
  opened <- right (execute (openCapturedRoot captured))
  unless (opened == Root contract factFiles authored []) (fail "Opening changed the selected files")
  definition <- right (runPureEff (runDhallHandling (runRootStore (readRootDefinition authored))))
  source <- right (execute (openCapturedSource captured))
  unless (source == SourceRoot contract authored definition []) (fail "Source opening changed schema/code/definition")
  let expectFailure term result = case result of
        Left (Diagnostic _ _ message _ : _) | term `T.isInfixOf` message && "by hand" `T.isInfixOf` message
          && not ("tools =" `T.isInfixOf` message) -> pure ()
        _ -> fail ("Missing conversion guidance for " ++ T.unpack term)
  legacy <- tree [("kb.dhall","{ schemaType = \"Schema.Root\" }")]
  expectFailure "schemaType" (execute (openCapturedSource legacy))
  oldFiles <- tree [("facts/root.dhall","{=}")]
  mixed <- right (fileTree (files authored ++ files oldFiles))
  expectFailure "root/facts" (execute (openCapturedSource mixed))
  sourceWithoutFacts <- right (execute (openCapturedSource authored))
  unless (sourceWithoutFacts == source) (fail "Source opening depends on facts")
  corrupt <- tree [("assertions.jsonl", Bytes.pack [255,0])]
  withCorruptFacts <- right (fileTree (files authored ++ files corrupt))
  corruptSource <- right (execute (openCapturedSource withCorruptFacts))
  unless (corruptSource == source) (fail "Source opening decoded corrupt facts")
  rejected (execute (openCapturedRoot withCorruptFacts))
  repo <- Repository <$> right (directoryScope "/unused-test-repository")
  revision <- right (gitRevision (replicate 40 'a'))
  prefix <- right (relativePath "root")
  fromGit <- right (execute (loadRootAt repo revision (Subtree prefix)))
  unless (fromGit == opened) (fail "Git opening differs from captured opening")
  sourceFromGit <- right (execute (loadSourceAt repo revision (Subtree prefix)))
  unless (sourceFromGit == source) (fail "Source loading differs from captured source opening")
  input <- right (execute (loadRootMaterialAt repo revision (Subtree prefix) sourceFromGit))
  unless (input == opened) (fail "Input capture changed prepared source or root bytes")
  let undecoded = runPureEff . runDhallHandling . schemaMock contract
        . gitMock withCorruptFacts . runRootStore . noGuest . runRootOpening $
          loadRootMaterialAt repo revision (Subtree prefix) sourceFromGit
  rejected (runPureEff . runDhallHandling . schemaMock contract
    . gitMock authored . runRootStore . noGuest . runRootOpening $
      loadRootMaterialAt repo revision (Subtree prefix) sourceFromGit)
  corruptInput <- right undecoded
  unless (corruptInput == Root contract corrupt authored []) (fail "Input capture decoded or changed malformed facts")
  otherRevision <- right (gitRevision (replicate 40 'b'))
  rejected (execute (loadSourceAt repo otherRevision (Subtree prefix)))
  rejected (execute (loadSourceAt repo revision WholeTree))
  forM_ ["kb.dhall", "src/Example.hs", "flake.nix", "flake.lock"] $ \missing -> do
    incomplete <- right (fileTree (filter ((/= missing) . relativeName . fst) (files authored)))
    rejected (execute (openCapturedSource incomplete))
  forM_ [filter ((/= "kb.dhall") . relativeName . fst) (files captured),
    [(p,if relativeName p == "kb.dhall" then "True" else b) | (p,b) <- files captured],
    [(p,if relativeName p == "kb.dhall" then "{ model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ \"Missing.todos\" ], schemaMetadata = \"Example.schemaMetadata\", validator = \"Example.validate\" , queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, inputMetadata : Text, resultType : Text, resultMetadata : Text }, tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text } }" else b) | (p,b) <- files captured],
    [(p,if relativeName p == "kb.dhall" then "{ model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ \"Example.todos\" ], schemaMetadata = \"Example.otherMetadata\", validator = \"Example.validate\" , queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, inputMetadata : Text, resultType : Text, resultMetadata : Text }, tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text } }" else b) | (p,b) <- files captured],
    filter ((/= "assertions.jsonl") . relativeName . fst) (files captured)] $ \entries -> do
      bad <- right (fileTree entries)
      rejected (execute (openCapturedRoot bad))
  rejected (execute (loadRootAt repo revision WholeTree))
  where
    manifest = "{ model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ \"Example.todos\" ], schemaMetadata = \"Example.schemaMetadata\", validator = \"Example.validate\" , queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, inputMetadata : Text, resultType : Text, resultMetadata : Text }, tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text } }"

schemaMock :: CheckedVocabulary -> Eff (Schema.SchemaInspection : es) a -> Eff es a
schemaMock contract = interpret $ \_ -> \case
  Schema.InspectSchema source ->
    let entries = [(relativeName p,b) | (p,b) <- Sources.sourceFiles (Schema.schemaSources source)]
    in pure $ if lookup "src/Example.hs" entries == Just "authored source" && lookup "flake.lock" entries == Just "recorded lock" &&
         maybe False (\bytes -> "Example.todos" `Bytes.isInfixOf` bytes && "Example.schemaMetadata" `Bytes.isInfixOf` bytes) (lookup "kb.dhall" entries)
       then Right (Schema.InspectedVocabulary contract [] []) else Left [errorDiagnostic "test.schema" "Incorrect source capture"]

gitMock :: FileTree -> Eff (Git.Git : es) a -> Eff es a
gitMock captured = interpret $ \_ -> \case
  Git.FetchRevision {} -> error "Root opening must not refresh remote packages"
  Git.CloneRepository {} -> error "Root opening must not acquire remote packages"
  Git.SourceChanges {} -> error "Root opening must not inspect plugin source changes"
  Git.ReadUserIdentity _ -> error "Root opening must not read commit identity"
  Git.DiscoverRepository _ -> error "Root opening unexpectedly discovered a repository"
  Git.InitializeRepository _ -> error "Root opening must not initialize a repository"
  Git.IndexPaths {} -> error "Root opening must not inspect the index"
  Git.ResolveRevision _ _ -> error "RootOpening must not resolve the revision again"
  Git.ReadTreeAt _ revision (Subtree prefix) []
    | Right revision == gitRevision (replicate 40 'a') && relativeName prefix == "root" -> pure (Right captured)
  Git.ReadTreeAt _ revision (Subtree prefix) excluded
    | Right revision == gitRevision (replicate 40 'a') && relativeName prefix == "root"
      && map relativeName excluded == ["assertions.jsonl", "recipes.dhall", "recipes"] ->
        pure (Right (either error id (fileTree [(p,b) | (p,b) <- files captured,
          not (isRootMaterial p)])))
  Git.ReadTreeAt {} -> pure (Left [errorDiagnostic "test.git" "Unusable source selection"])
  Git.ExecutableFilesAt {} -> error "RootOpening must not inspect file modes"
  Git.CreateCommit {} -> error "RootOpening must not create commits"
  Git.CompareAndSwapRef {} -> error "RootOpening must not publish refs"
  Git.ReadFileAt _ revision path
    | relativeName path == "root/assertions.jsonl" -> pure (Right (lookup assertionsLocation (files captured)))
    | Right revision == gitRevision (replicate 40 'a') && relativeName path == "root/recipes.dhall" ->
        pure (Right (lookup recipesLocation (files captured)))
  Git.ReadFileAt {} -> error "RootOpening read unexpected material"
  Git.ReadDirectoryAt _ _ (Subtree prefix) | relativeName prefix == "root/recipes" -> pure (Right Nothing)
  Git.ReadDirectoryAt {} -> error "RootOpening listed an unexpected directory"
  Git.CheckedOutBranch {} -> error "RootOpening must not inspect the checkout"
  Git.CheckoutChanges {} -> error "RootOpening must not inspect the checkout"
  Git.SynchronizeCheckout {} -> error "RootOpening must not synchronize the checkout"

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

rejected :: Show a => Either e a -> IO ()
rejected (Left _) = pure ()
rejected (Right value') = fail ("Unexpected success: " ++ show value')

tree :: [(FilePath, Bytes.ByteString)] -> IO FileTree
tree entries = do
  paths <- traverse (\(p,b) -> do path <- right (relativePath p); pure (path,b)) entries
  right (fileTree paths)

value :: Value
value = rootValue [("a", "one"), ("A/../🌍", "two")]

rootValue :: [(Text,Text)] -> Value
rootValue items = toJSON [[identity,"todos",title] | (identity,title) <- sort items]
