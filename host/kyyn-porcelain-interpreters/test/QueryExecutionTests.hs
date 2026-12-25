{-# LANGUAGE GADTs, OverloadedStrings, LambdaCase #-}
module QueryExecutionTests (queryExecutionTests) where

import qualified Kyyn.Types.Caller as C
import Kyyn.Domain.Mandate
import Kyyn.Domain.Git (Repository(..), TreePath(..), gitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Porcelain.Operation.VisibleRoot
import Kyyn.Porcelain.Capability.RootOpening (RootOpening(..))
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation(..))
import Kyyn.Porcelain.Validated (validatedValue)
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import qualified Kyyn.Domain.Vocabulary as V
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Types.Projection as P
import qualified Kyyn.Types.Vocabulary as TV
import Data.List.NonEmpty (NonEmpty(..))
import Kyyn.Porcelain.Operation.Root (projectionRecords, admittedTools)
import Kyyn.Porcelain.Capability.Tool (ToolPreparation(..), PreparedTool)
import qualified Kyyn.Types.Mandate as M
import ToolBrokerTests (toolBrokerTests)
import Kyyn.Porcelain.Operation.Validation (checkPreparedRoot)
import Control.Monad (unless, forM_)
import Data.Aeson (Value(..))
import Effectful (Eff, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.State.Static.Local (State, modify, runState)
import Kyyn.Domain.Contract
import qualified Kyyn.Types.Contract as D
import qualified Kyyn.Types.Guest as G
import Kyyn.Domain.Guest (checkGuest, CheckedGuest)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Failure
import Kyyn.Domain.FileTree
import Kyyn.Domain.Path
import Kyyn.Domain.Query
import Kyyn.Domain.Root
import Kyyn.Types.SchemaMetadata
import Kyyn.Types.Assertion.Snapshot (ReadAccess(..))
import Kyyn.Plumbing.Capability.GuestCompilation
import Kyyn.Plumbing.Capability.GuestExecution
import GuestFixture
import Kyyn.Plumbing.Capability.GuestInspection
import Kyyn.Plumbing.Interpreter.DhallHandling
import Kyyn.Plumbing.Interpreter.Failure
import Kyyn.Plumbing.Interpreter.FileSystem
import Kyyn.Plumbing.Interpreter.ProcessExecution
import Kyyn.Porcelain.Capability.RootExecution
import Kyyn.Porcelain.Capability.RootStore
import Kyyn.Porcelain.Interpreter.RootExecution
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.RootStore
import System.Directory (findExecutable)
import System.IO.Temp (withSystemTempDirectory)

queryExecutionTests :: CheckedVocabulary -> FileTree -> IO ()
queryExecutionTests rootContract facts = withSystemTempDirectory "kyyn-query-execution" $ \directory -> do
  scope <- either fail pure (directoryScope directory)
  shell <- findExecutable "sh" >>= maybe (fail "sh required for query reply fixtures") pure
  let path = either error id . relativePath
      tree = either error id . fileTree
      query = "{ name = \"summary\", description = \"Summary\", implementation = \"Queries.summary\", inputType = \"Queries.Input\", inputMetadata = \"Queries.inputMetadata\", resultType = \"Queries.Result\", resultMetadata = \"Queries.resultMetadata\" }"
      manifestWith names declarations = "{ projections = [{ name = \"summary\", implementation = \"Queries.flag\" }], model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [ " <> names <> " ], schemaMetadata = \"Example.schemaMetadata\", validator = \"Checks.validate\", queries = " <> declarations <> ", tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text } }"
      manifest = manifestWith "\"Example.todos\""
      code = tree [(path "src/Queries.hs", "captured query"), (path "kb.dhall", manifest ("[" <> query <> "]")), (path "flake.nix","recorded fixture"), (path "flake.lock","recorded lock")]
      root = Root rootContract facts code []
      input = either (error . show) id (checkContract fixtureText (SchemaMetadata [] []))
      output = either (error . show) id (checkContract (D.ScalarDescription (D.TypeIdentity "base" "GHC.Types" "Bool" []) D.BoolScalar "bool" []) (SchemaMetadata [] []))
      descriptor = QueryDescriptor "summary" "Summary" input output
      args = CheckedValue (contractId input) (String "hello")
      describe c = G.describeContract (descriptionOf c) (metadataOf c) []
      description = either (error . show) id (checkGuest (G.GuestDescription
        [G.ValidatorEntry "validate" (G.DescribedRoot (V.vocabulary rootContract) []
          [("summary","Queries.flag",P.ProjectionDescription P.AllSubjects [P.Subject],descriptionOf output)]),
         G.QueryEntry "summary" (G.QueryContracts (G.DescribedRoot (V.vocabulary rootContract) [] []) (describe input) (describe output))] []))
      entry = fixtureProgram
      execute compilation queryDescriptor arguments = runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
        . runFixtureExecution shell . gateCompiler compilation . descriptionMock description . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution $ do
          prepared <- prepareRoot root
          either (pure . Left) (\value -> queryRoot C.Anonymous value queryDescriptor arguments) prepared
      unused = Right (entry "exit 99")
  discovered <- runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
    . runFixtureExecution shell . gateCompiler (Right (entry "exit 97")) . descriptionMock description
    . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution $ fmap preparedQueries <$> prepareRoot root
  unless (discovered == Right (Right [descriptor])) (fail "Prepared query discovery mismatch")
  success <- execute (Right (entry "printf '{\"result\":true,\"trace\":[{\"tag\":\"Attribute\",\"attribute\":\"todos\"}]}'")) descriptor args
  unless (success == Right (Right (QueryResult (CheckedValue (contractId output) (Bool True)) [AttributeRead (either (error . show) id (K.attributeIdFromText "todos"))])))
    (fail (show success))
  forM_ [(QueryDescriptor "absent" "" input output,args),
      (QueryDescriptor "summary" "" output output,args),
      (QueryDescriptor "summary" "" input input,args),
      (descriptor,CheckedValue (contractId output) (Bool True)),
      (descriptor,CheckedValue (contractId input) (Bool True))] $ \(d,a) -> do
    response <- execute unused d a
    case response of Right (Left _) -> pure (); _ -> fail "Invalid query/arguments reached compilation"
  -- Same public name as the ordinary query. Validate ordered keys,
  -- values and trace before exposing any row to the caller.
  let keys = map (either (error . show) id . K.entityId) ["one","two"]
      projectReply reply = runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
        . runFixtureExecution shell . gateCompiler (Right (entry ("printf '%s' '" ++ reply ++ "'")))
        . descriptionMock description . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution $ do
          prepared <- prepareRoot root
          either (pure . Left) (\value -> executeProjection value "summary" keys) prepared
      good = "[[\"one\",true],[\"two\",true]]"
      batch rows = "{\"trace\":[],\"result\":" ++ rows ++ "}"
  validBatch <- projectReply (batch good)
  unless (validBatch == Right (Right [(key,CheckedValue (contractId output) (Bool True)) | key <- keys]))
    (fail ("Projected subjects collapsed: " ++ show validBatch))
  forM_ [batch "[]",batch "[[\"two\",true],[\"one\",true]]",batch "[[\"one\",true],[\"one\",true]]",
         batch "[[\"one\",true],[\"two\",123]]",batch "[[\"one\",true],[\"two\",true],[\"extra\",true]]",
         "{\"trace\":[{}],\"result\":" ++ good ++ "}"] $ \bad -> do
    rejectedBatch <- projectReply bad
    case rejectedBatch of
      Right (Left [Diagnostic Error "runtime.unavailable" _ _]) -> pure ()
      _ -> fail ("Invalid projection reply accepted: " ++ show rejectedBatch)
  let attr = either (error . show) id . K.attributeIdFromText
      vocab = either (error . show) id (TV.checkVocabulary (SchemaMetadata [] [])
        [("Example.todos",K.Descriptor (attr "todos") K.One fixtureText),
         ("Example.label",K.Descriptor (attr "label") K.One fixtureText)])
      schema = either (error . show) id (V.checkElements vocab)
      projection = P.ProjectionDescription P.AllSubjects [P.Required (attr "label"),P.Computed]
      catalogue = either (error . show) id (checkGuest (G.GuestDescription
        [G.ValidatorEntry "validate" (G.DescribedRoot vocab [] [("summary","Queries.flag",projection,descriptionOf output)]),
         G.QueryEntry "summary" (G.QueryContracts (G.DescribedRoot vocab [] []) (describe input) (describe output))] []))
      source = tree [(p,if relativeName p == "kb.dhall" then expanded else bytes) | (p,bytes) <- files code]
      expanded = manifestWith "\"Example.todos\", \"Example.label\"" ("[" <> query <> "]")
      snapshot raw = Root schema (tree [(path "assertions.jsonl",raw)]) source []
      gap = "[\"b\",\"todos\",\"task\"]\n"
      mixed = snapshot ("[\"a\",\"label\",\"A\"]\n" <> gap <> "[\"c\",\"label\",\"C\"]\n")
      entity = either (error . show) id . K.entityId
      missing = [(entity "b",P.Missing (entity "b") (attr "label") :| [])]
      readProjection selected reply = runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
        . runFixtureExecution shell . gateCompiler (Right (entry
          ("case \"$input\" in *'\"entry\":\"validate\"'*) printf '[]';; *) " ++ reply ++ ";; esac")))
        . descriptionMock catalogue . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution $ do
          current <- prepareRoot selected >>= either (error . show) pure
          different <- prepareRoot (snapshot "") >>= either (error . show) pure
          checked <- checkPreparedRoot current
          case checked of
            Passed valid _ -> do
              wrong <- projectionRecords different valid "summary"
              absent <- projectionRecords current valid "unknown"
              case (wrong,absent) of
                (Left [Diagnostic _ "projection.snapshot" _ _],Left [Diagnostic _ "projection.unknown" _ _]) -> pure ()
                _ -> error "Mismatched root or unknown projection was accepted"
              projectionRecords current valid "summary"
            Rejected issues -> error (show issues)
  projected <- readProjection mixed ("printf '%s' '" ++ batch "[[\"a\",true],[\"c\",true]]" ++ "'")
  let expected = [(entity key,CheckedValue (contractId output) (Bool True)) | key <- ["a","c"]]
  unless (projected == Right (Right (ProjectionReport (Right expected) missing 1))) (fail (show projected))
  skipped <- readProjection (snapshot gap) "exit 97"
  unless (skipped == Right (Right (ProjectionReport (Right []) missing 1))) (fail (show skipped))
  failed <- readProjection mixed "exit 97"
  case failed of
    Right (Right (ProjectionReport (Left [_]) pairs 1)) | pairs == missing -> pure ()
    _ -> fail ("Failed batch dropped missing inputs: " ++ show failed)
  -- Validation must see c. Both readers must get a and b only, including
  -- the computed input path. Only b should appear as incomplete.
  let repo = Repository scope
      kb = KnowledgeBase repo (Subtree (path "sales"))
      rev = either error id (gitRevision (replicate 40 'a'))
      opening :: Eff (RootOpening : es) a -> Eff es a
      opening = interpret $ \_ -> \case
        LoadRootAt r v p | (r,v,p) == (repo,rev,Subtree (path "sales/root")) -> pure (Right mixed)
        _ -> error "Visible read did not load the selected accepted root"
      grant :: Eff (MandateEvaluation : es) a -> Eff es a
      grant = interpret $ \_ -> \case
        AuthoriseTools {} -> error "Visible read requested a tool check"
        AuthoriseSource {} -> error "Visible read requested a source check"
        AuthoriseAssertions {} -> error "Visible read requested a write check"
        AuthoriseRead caller valid -> do
          unless (caller == LocalRead Unspecified && validatedValue valid == mixed) (error "Wrong authorised snapshot")
          let rows = either (error . show) id (traverse K.parseRow
                ["[\"a\",\"label\",\"A\"]","[\"b\",\"todos\",\"task\"]"] >>= K.knowledge)
          pure (Right (ReadDecision rows [] False False False))
      reader = "case \"$input\" in " ++
        "*'\"entry\":\"validate\"'*) case \"$input\" in *'\"C\"'*) printf '[]';; *) exit 91;; esac;; " ++
        "*'\"C\"'*) exit 92;; " ++
        "*'\"task\"'*) case \"$input\" in *'\"subjects\":[\"a\"]'*) printf '" ++ batch "[[\"a\",true]]" ++
        "';; *'\"entry\":\"summary\"'*) printf '" ++ batch "true" ++ "';; *) exit 93;; esac;; *) exit 94;; esac"
  scoped <- runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
    . runFixtureExecution shell . gateCompiler (Right (entry reader)) . descriptionMock catalogue
    . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution . opening . grant $ do
      view <- openVisibleRoot kb rev (LocalRead Unspecified) >>= either (error . show) pure
      unless (visibleContext view == (kb,rev,LocalRead Unspecified)) (error "Lost visible context")
      (,) <$> projectVisible view "summary" <*> queryVisible view descriptor args
  unless (scoped == Right (Right (ProjectionReport (Right (take 1 expected)) missing 1),
    Right (CheckedValue (contractId output) (Bool True)))) (fail (show scoped))
  -- Reuse the accepted snapshot and validator. No assertion reads are granted.
  let registry :: PreparedTool -> Eff (ToolPreparation : es) a -> Eff es a
      registry tool = interpret $ \_ -> \case
        PrepareTools _ -> pure (Right [tool])
        _ -> error "Unexpected preparation"
      policy :: Eff (MandateEvaluation : es) a -> Eff es a
      policy = interpret $ \_ -> \case
        AuthoriseTools (PolicyRequired who) valid ["disclose"] | validatedValue valid == mixed -> do
          let mandate = if M.principalKey who == "alice"
                then mempty { M.invokeTools = M.namedTools ["disclose"] } else mempty
          pure (Right ["disclose" | M.permits (M.invokeTools mandate) "disclose" == Right True])
        _ -> error "Unexpected tool authorisation"
  toolBrokerTests $ \tool caller -> do
    result <- runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
      . runFixtureExecution shell . gateCompiler (Right (entry reader)) . descriptionMock catalogue
      . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution . opening . policy . registry tool $
        admittedTools kb rev caller (const True)
    either (fail . show) (either (fail . show) pure) result
  let rejected = [errorDiagnostic "guest.compiler-rejected" "bad query"]
  rejection <- execute (Left rejected) descriptor args
  unless (rejection == Right (Left rejected)) (fail "Compiler rejection lost diagnostics")
  let checkCode compilation = runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
        . runFixtureExecution shell . gateCompiler compilation . descriptionMock description
        . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution $ fmap preparedQueries <$> prepareRoot root
  unusedQuery <- checkCode (Left rejected)
  unless (unusedQuery == Right (Left rejected)) (fail "Unused registered query escaped compilation checking")
  checkedCode <- checkCode (Right (entry "exit 97"))
  unless (checkedCode == Right (Right [descriptor])) (fail "Code checking executed a validator/query or failed to check it")
  (reused, calls) <- runEff . runState ([] :: [String]) . runFailure . runProcessExecutionIO . runFileSystemIO scope
    . runFixtureExecution shell . gateCompiler (Right (entry "case \"$input\" in *'\"entry\":\"validate\"'*) printf '[]';; *) printf '{\"result\":true,\"trace\":[]}';; esac"))
    . recordExecution . recordCompiler . descriptionMock description . recordInspection
    . runDhallHandling . runRootStore . runPluginPreparation . runRootExecution $ do
      prepared <- prepareRoot root >>= either (error . show) pure
      unless (preparedRoot prepared == root && preparedQueries prepared == [descriptor])
        (error "Preparation changed the root or its descriptors")
      forM_ [1 :: Int, 2] $ \_ -> do
        report <- validateRoot prepared
        unless (report == Right (ValidationReport [])) (error "Prepared validator changed its result")
        result <- queryRoot C.Anonymous prepared descriptor args
        unless (result == Right (QueryResult (CheckedValue (contractId output) (Bool True)) []))
          (error "Prepared query changed its result")
      _ <- prepareRoot root >>= either (error . show) pure
      pure ()
  let preparation = ["compile", "describe"]
  unless (reused == Right () && calls == preparation ++ replicate 4 "execute" ++ preparation)
    (fail ("Prepared execution rebuilt code or a separate preparation reused hidden state: " ++ show calls))
  forM_ ["printf '{}'", "printf '{\"result\":\"wrong type\",\"trace\":[]}'"] $ \script -> do
    response <- execute (Right (entry script)) descriptor args
    case response of
      Left (RuntimeUnavailable (ProcessDiagnostic ReadOutput _)) -> pure ()
      _ -> fail ("Bad query reply did not remain Failure: " ++ show response)
  crashed <- execute (Right (entry "exit 17")) descriptor args
  case crashed of
    Left (RuntimeUnavailable (ProcessDiagnostic WaitForExit _)) -> pure ()
    _ -> fail "Query process failure misclassified"
  forM_ ["[" <> query <> ", " <> query <> "]", "[] : List Text"] $ \declarations -> do
    let badCode = tree [(path "kb.dhall", manifest declarations)]
    bad <- runEff . runDhallHandling . runRootStore $ readRootDefinition badCode
    case bad of Left _ -> pure (); _ -> fail "Malformed query registration accepted"
  putStrLn "Query discovery, contract/argument rejection, captured code and operational failure checks passed."

descriptionMock :: CheckedGuest -> Eff (GuestInspection : es) a -> Eff es a
descriptionMock description = interpret $ \_ (DescribeGuest _) -> pure (Right description)

gateCompiler :: Either [Diagnostic] CompiledProgram -> Eff (GuestCompilation : es) a -> Eff es a
gateCompiler result = interpret $ \_ (CompileGuest captured) -> do
  let entries = [(relativeName path,bytes) | (path,bytes) <- sourceFiles captured]
  unless (selectedBuild captured == RootEntries && lookup "src/Queries.hs" entries == Just "captured query"
    && lookup "flake.lock" entries == Just "recorded lock") (error "Query preparation changed KB source or lock selection")
  pure result

recordCompiler :: (State [String] :> es, GuestCompilation :> es)
  => Eff (GuestCompilation : es) a -> Eff es a
recordCompiler = interpret $ \_ (CompileGuest sources) -> do
  modify (++ ["compile" :: String])
  compileGuest sources
recordExecution :: (State [String] :> es, GuestExecution :> es)
  => Eff (GuestExecution : es) a -> Eff es a
recordExecution = interpret $ \_ -> \case
  ExecuteGuest {} -> error "Query attempted conversational execution"
  ExecuteCompiled program input -> do
    modify (++ ["execute" :: String])
    executeCompiled program input

recordInspection :: (State [String] :> es, GuestInspection :> es)
  => Eff (GuestInspection : es) a -> Eff es a
recordInspection = interpret $ \_ (DescribeGuest program) -> do
  modify (++ ["describe" :: String])
  describeGuest program
