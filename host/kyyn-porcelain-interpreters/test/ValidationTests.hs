{-# LANGUAGE GADTs, LambdaCase, OverloadedStrings #-}
module ValidationTests (validationTests) where

import qualified Kyyn.Types.Caller as C
import GuestFixture (fixtureProgram)
import Kyyn.Domain.Mandate
import Kyyn.Domain.Guest (checkGuest)
import qualified Kyyn.Types.Guest as G
import Kyyn.Types.Mandate (Acting(..), principal, Purpose(..))
import Kyyn.Plumbing.Protocol.Mandate (changeRequest)
import qualified Data.ByteString.Lazy as Lazy
import qualified Data.Text.Encoding as UTF8
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution(..))
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection(..))
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation(..))
import Kyyn.Plumbing.Capability.ProcessExecution (ProcessExit(..))
import Kyyn.Porcelain.Capability.MandateEvaluation (authoriseRead, authoriseAssertions)
import Kyyn.Porcelain.Interpreter.MandateEvaluation (runMandateEvaluation)
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import qualified Kyyn.Domain.Vocabulary as V
import qualified Kyyn.Types.Vocabulary as TV
import qualified Kyyn.Types.Assertion as K
import Control.Monad (unless, forM_)
import Data.Aeson (Value(..), encode)
import qualified Data.Text as Text
import Data.List (isPrefixOf, isSuffixOf)
import Effectful (Eff, runPureEff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Contract
import qualified Kyyn.Types.Contract as D
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Example
import Kyyn.Domain.Failure
import Kyyn.Domain.FileTree
import Kyyn.Domain.Path
import Kyyn.Domain.Query
import Kyyn.Domain.Root
import Kyyn.Types.SchemaMetadata
import Kyyn.Plumbing.Interpreter.DhallHandling
import Kyyn.Plumbing.Capability.Failure (Failure, raiseFailure)
import Kyyn.Plumbing.Interpreter.Failure (runFailure)
import Kyyn.Porcelain.Capability.RootExecution
import Kyyn.Porcelain.RootExecution.Types (PreparedRoot(..), PreparedQuery(..))
import Kyyn.Porcelain.Capability.RootStore
import Kyyn.Porcelain.Operation.Validation
import Kyyn.Porcelain.Validated (validatedValue)
import Kyyn.Porcelain.Interpreter.RootStore

validationTests :: CheckedVocabulary -> FileTree -> IO ()
validationTests contract facts = do
  let tree = either error id . fileTree
      input = either (error . show) id (checkContract (scalar "Text" D.TextScalar) (SchemaMetadata [] []))
      result = either (error . show) id (checkContract (scalar "Bool" D.BoolScalar) (SchemaMetadata [] []))
      descriptor = QueryDescriptor "isDone" "Done?" input result
      expectation name requirement expected = Example name descriptor C.Anonymous
        (CheckedValue (contractId input) (String "todo-001")) (CheckedValue (contractId result) (Bool expected)) requirement "A completed todo"
      example = expectation "Done 🦋" Required True
      storage operation = runPureEff (runDhallHandling (runRootStore operation))
  encoded <- either (fail . show) pure (storage (encodeExample example))
  let root = Root contract facts encoded []
  unless (all (\(p,_) -> "examples/~" `isPrefixOf` relativeName p) (files encoded))
    (fail "Non-ASCII example name was not escaped")
  unless (storage (readExamples root [descriptor]) == Right [example]) (fail "Example round trip changed values or contracts")
  let who = either (error . show) id . principal
  forM_ [C.Operator, C.Identified (Direct (who "alice")),
         C.Identified (OnBehalfOf (who "agent") (who "alice"))] $ \identity -> do
    let sample = example { caller = identity }
    saved <- either (fail . show) pure (storage (encodeExample sample))
    unless (storage (readExamples (Root contract facts saved []) [descriptor]) == Right [sample])
      (fail "Example caller lost on disk")
  forM_ ["index", "CON", "a/b", "example", "other"] $ \name -> do
    let sample = expectation name Required True
    saved <- either (fail . show) pure (storage (encodeExample sample))
    unless (storage (readExamples (Root contract facts saved []) [descriptor]) == Right [sample])
      (fail ("Example path round trip failed: " ++ name))
  let run codeResult semantic actual selected = runPureEff . executionMock selected descriptor codeResult semantic actual
        . runDhallHandling . runRootStore $ checkRoot selected
      semanticWarning = Diagnostic Warning "uncertain" "Check interpretation" Nothing
      semanticError = errorDiagnostic "invalid" "Broken root"
      valid = run (Right ()) (ValidationReport [semanticWarning]) True root
  case valid of
    Passed checked (ValidationReport diagnostics) -> do
      unless (validatedValue checked == root && diagnostics == [semanticWarning]) (fail "Validation changed the snapshot/report")
      let key = either (error . show) id . K.attributeIdFromText
      case storage (readAttribute checked (key "todos")) of
        Right members -> unless (map (K.entityKey . fst) members == ["A/../🌍","a"])
          (fail ("Attribute read changed IDs or ordering: " ++ show members))
        Left errors -> fail (show errors)
      case storage (readAttribute checked (key "missing")) of
        Left [Diagnostic Error "attribute.unknown" _ _] -> pure ()
        other -> fail ("Missing attribute was not refused: " ++ show other)
      unless (fmap (filter ((/= "recipes.dhall") . relativeName . fst) . files) (storage (exportRootFiles checked)) == Right (files (tree (files facts ++ files encoded))))
        (fail "Root export dropped saved examples or changed their bytes")
    _ -> fail (show valid)
  case run (Right ()) (ValidationReport []) False root of
    Rejected (ValidationReport [Diagnostic Error "example.mismatch" _ (Just (ExampleLocation "Done 🦋"))]) -> pure ()
    _ -> fail "Required mismatch did not reject validation with its location"
  illustrative <- either (fail . show) pure (storage (encodeExample (expectation "illustration" Illustrative True)))
  case run (Right ()) (ValidationReport [semanticWarning]) False (Root contract facts illustrative []) of
    Passed _ (ValidationReport [_, Diagnostic Warning "example.mismatch" _ _]) -> pure ()
    _ -> fail "Illustrative mismatch lost its warning or rejected the root"
  case run (Right ()) (ValidationReport [semanticError]) True root of
    Rejected (ValidationReport [d]) | d == semanticError -> pure ()
    _ -> fail "Semantic error minted validation"
  case run (Left [semanticError]) (error "Compile failure reached validation") (error "Compile failure executed example") root of
    Rejected (ValidationReport [d]) | d == semanticError -> pure ()
    _ -> fail "Compile failure did not reject before checks"
  let incompatible = QueryDescriptor "isDone" "" input input
  case storage (readExamples root [incompatible]) of
    Left [Diagnostic Error _ _ (Just (ExampleLocation "Done 🦋"))] -> pure ()
    _ -> fail "Changed query contract silently rebound the saved example"
  presentationChanged <- either (fail . show) pure
    (checkContract (scalar "Bool" D.BoolScalar) (SchemaMetadata [RoleDecl "badge" "Changed presentation" Badge] []))
  case storage (readExamples root [QueryDescriptor "isDone" "" input presentationChanged]) of
    Right [Example _ (QueryDescriptor _ _ _ current) _ _ (CheckedValue identity (Bool True)) _ _]
      | current == presentationChanged && identity == contractId presentationChanged -> pure ()
    other -> fail ("Current query metadata prevented decoding a readable example: " ++ show other)
  let missingCaller = tree [(p,if "/example.dhall" `isSuffixOf` relativeName p
          then UTF8.encodeUtf8 "{ name = \"Done 🦋\", query = \"isDone\", explanation = \"\", requirement = < Required | Illustrative >.Required }"
          else b) | (p,b) <- files encoded]
  case storage (readExamples (Root contract facts missingCaller []) [descriptor]) of
    Left (Diagnostic Error _ _ (Just (ExampleLocation "Done 🦋")) : _) -> pure ()
    _ -> fail "Missing example caller must be rejected at the named example"
  let original = V.vocabulary contract
      SchemaMetadata roles assignments = TV.metadata original
  changedRoot <- either (fail . show) pure (TV.checkVocabulary
    (SchemaMetadata (RoleDecl "root-extra" "Unrelated root change" Title : roles) assignments) (TV.attributes original))
    >>= either (fail . show) pure . V.checkElements
  unless (storage (readExamples (Root changedRoot facts encoded []) [descriptor]) == Right [example])
    (fail "Unchanged query contracts were incorrectly pinned to the whole root")
  let equivalent = tree [(p,if "/expected.dhall" `isSuffixOf` relativeName p then "let answer = True in answer" else b) | (p,b) <- files encoded]
  unless (storage (readExamples (Root contract facts equivalent []) [descriptor]) == Right [example])
    (fail "Example comparison retained Dhall source spelling rather than values")
  case storage (readExamples root []) of Left _ -> pure (); _ -> fail "Unknown query accepted"
  forM_ [tree (drop 1 (files encoded)), tree ((either error id (relativePath "examples/stray"),"bad") : files encoded),
      tree [(p,if "/expected.dhall" `isSuffixOf` relativeName p then "\"wrong type\"" else b) | (p,b) <- files encoded]] $ \bad ->
    case storage (readExamples (Root contract facts bad []) [descriptor]) of
      Left _ -> pure ()
      _ -> fail "Malformed example files accepted"
  let wrong = Example "wrong" descriptor C.Anonymous (CheckedValue (contractId result) (Bool True))
        (CheckedValue (contractId result) (Bool True)) Required ""
  case storage (encodeExample wrong) of Left _ -> pure (); _ -> fail "Wrong value contract persisted"
  let noExamples = Root contract facts (tree []) []
  case run (Right ()) (ValidationReport []) True noExamples of
    Passed checked _ | validatedValue checked == noExamples -> pure ()
    _ -> fail "Root without examples could not validate"
  -- Mint a validated fixture using the recording validator above. The real
  -- manifest admission path remains closed until ordinary readers are scoped.
  let path = either error id . relativePath
      check source caller bindings status = runPolicy source caller bindings status Nothing
      runPolicy source caller bindings status batch =
        let code = tree [(path "kb.dhall",source),(path "flake.nix",""),(path "flake.lock","")]
            selected = Root contract facts code []
            guest = either (error . show) id (checkGuest (G.GuestDescription
              [G.MandateEntry G.mandateEntryName binding (G.DescribedRoot (V.vocabulary contract) [] [])
                | binding <- bindings] []))
            compile :: Eff (GuestCompilation : es) a -> Eff es a
            compile = interpret $ \_ (CompileGuest _) -> pure (Right (fixtureProgram "unused"))
            inspect :: Eff (GuestInspection : es) a -> Eff es a
            inspect = interpret $ \_ (DescribeGuest _) -> pure (Right guest)
            execute :: Eff (GuestExecution : es) a -> Eff es a
            execute = interpret $ \_ -> \case
              ExecuteCompiled _ _ -> pure
                (maybe "{\"assertions\":[],\"structure\":[],\"manageMandates\":false,\"createEvolutions\":true,\"acceptEvolutions\":false}" fst batch,
                 ProcessExit status "private salary")
              ExecuteGuest {} -> error "Policy requested a callback"
        in case run (Right ()) (ValidationReport []) True selected of
          Passed validated _ -> runPureEff . runFailure . compile . inspect . execute
            . runDhallHandling . runMandateEvaluation $ case batch of
              Nothing -> authoriseRead (LocalRead caller) validated
              Just (_,actions) -> fmap (fmap (const permitted)) (authoriseAssertions caller validated Submit actions)
          Rejected _ -> error "Bad mandate test fixture"
      permitted = ReadDecision K.empty [] False False False
      person = either (error . show) id (principal "alice")
      alice = Impersonate person
      governed = "{ mandates = Some \"Access.policy\" }"
      policy = ["Access.policy"]
      refusal = Right (Left [errorDiagnostic "mandate.refused" "Cannot establish access to this knowledge base"])
      full = check "{=}" Unspecified [] 0
  case full of
    Right (Right (ReadDecision rows flags True True True))
      | rows /= K.empty && flags == [minBound..maxBound] -> pure ()
    _ -> fail ("Ungoverned read lost access: " ++ show full)
  unless (check "{ mandates = None Text }" alice [] 0 == full
    && check governed LocalOperator (error "Operator built policy") 1 == full)
    (fail "Operator or ungoverned read consulted the policy")
  unless (check governed Unspecified policy (error "Missing principal invoked guest")
    == Right (Right (ReadDecision K.empty [] False False False))) (fail "Anonymous grant")
  unless (check governed alice policy 0 == Right (Right (ReadDecision K.empty [] False True False)))
    (fail "Principal read did not use the registered guest")
  forM_ [check governed alice [] 0,check governed alice ["Other.policy"] 0,
      check governed alice policy 1, check "{ mandates = None Bool }" alice [] 0,
      check "{ mandates = Some \"bad\" }" alice [] 0,check "not a definition" alice [] 0] $ \attempt ->
    unless (attempt == refusal) (fail ("Mandate error disclosed or bypassed: " ++ show attempt))
  accepted <- case full of
    Right (Right (ReadDecision rows _ _ _ _)) -> pure rows
    _ -> fail "No accepted knowledge"
  let actions = [K.difference accepted K.empty]
      change source caller status bytes = runPolicy source caller policy status (Just (bytes,actions))
      skipped source caller = change source caller (error "Invoked guest") (error "Read guest reply")
      ok = Right (Right permitted)
      verdict purpose allowed = Lazy.toStrict (encode (G.MandateVerdict
        (either error id (changeRequest person accepted purpose actions)) allowed))
  unless (skipped governed Unspecified == refusal && skipped governed LocalOperator == ok
       && all ((== ok) . skipped "{=}") [Unspecified,alice,LocalOperator]
       && change governed alice 0 (verdict Submit True) == ok)
    (fail "Assertion check used the wrong caller or policy")
  forM_ [change governed alice 0 (verdict Submit False),change governed alice 0 (verdict Accept True),
         change governed alice 1 (verdict Submit True)] $ \attempt ->
    unless (attempt == refusal) (fail "Assertion authority bypass or private diagnostic")
  let failure = RuntimeUnavailable (ProcessDiagnostic WaitForExit "validator exited")
      failed = runPureEff . runFailure . failingExecution failure
        . runDhallHandling . runRootStore $ checkRoot noExamples
  unless (failed == Left failure) (fail "Runtime failure became a validation report")
  putStrLn "Saved example round trips, current-type decoding, required/illustrative outcomes and Validated minting passed."

executionMock :: Root -> QueryDescriptor -> Either [Diagnostic] () -> ValidationReport -> Bool
  -> Eff (RootExecution : es) a -> Eff es a
executionMock expectedRoot descriptor codeResult report actual = interpret $ \_ -> \case
  PrepareRoot root -> same root >> pure (fmap (\() -> PreparedRoot root "validator" unused [PreparedQuery descriptor "query" unused] [] [] Nothing) codeResult)
  ValidateRoot root -> same (preparedRoot root) >> pure (Right report)
  ExecuteProjection {} -> error "Unexpected projection execution"
  ExecuteQuery _ Restricted{} _ _ -> error "Validation used a restricted snapshot"
  ExecuteQuery _ (Complete root) query _ -> do
    same (preparedRoot root)
    unless (query == descriptor) (error "Example used an unexpected query descriptor")
    let QueryDescriptor _ _ _ result = descriptor
    pure (Right (QueryResult (CheckedValue (contractId result) (Bool actual)) []))
  where
    unused = error "Recording handler must not execute bytecode"
    same :: Root -> Eff xs ()
    same root = unless (root == expectedRoot) (error "Checking switched root snapshots")

failingExecution :: Failure :> es => OperationalFailure -> Eff (RootExecution : es) a -> Eff es a
failingExecution failure = interpret $ \_ -> \case
  PrepareRoot root -> pure (Right (PreparedRoot root "validator" (error "Unexpected bytecode use") [] [] [] Nothing))
  ValidateRoot _ -> raiseFailure failure
  ExecuteProjection {} -> error "Unexpected projection execution"
  ExecuteQuery {} -> error "Example ran after failed validation"

scalar :: Text.Text -> D.ScalarKind -> D.Description
scalar name kind = D.ScalarDescription (D.TypeIdentity "fixture" "Fixture" name []) kind name []
