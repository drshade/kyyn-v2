-- Pure recording surface handlers: snapshot selection, validation-before-read,
-- candidate checking/refusals, JSON/human output, diagnostics and exit outcomes.
-- No real compiler or publication.

{-# LANGUAGE DataKinds, GADTs, LambdaCase, OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value(..), object, (.=), toJSON)
import Data.List (isInfixOf, elemIndex)
import Effectful (Eff, (:>), runPureEff)
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.State.Static.Local (State, modify, runState)
import qualified Kyyn.Domain.SnapshotReport as Report
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Domain.Vocabulary as V
import qualified Kyyn.Types.Vocabulary as V (checkVocabulary)
import Kyyn.Domain.Contract
import qualified Kyyn.Types.Contract as D
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Evolution
import Kyyn.Domain.SnapshotReport (SnapshotStep(..), StepOrigin(..))
import Kyyn.Domain.EvolutionScope (ScopeReport(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.FileTree (fileTree)
import Kyyn.Domain.Git
import qualified Kyyn.Domain.GuestApi as Api
import Kyyn.Domain.KnowledgeBase
import Kyyn.Domain.Path
import Kyyn.Domain.Plugin (pluginName, connectorName)
import Kyyn.Surfaces.Connectors (clearResult, evidenceListResult, evidenceItemResult)
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Types.Evidence (EvidenceRef(..))
import qualified Data.Aeson.KeyMap as KeyMap
import Kyyn.Domain.Evidence
import Kyyn.Domain.Plugin (PackageIdentity(..))
import Kyyn.Domain.Publication
import Kyyn.Domain.Root
import Kyyn.Domain.Workspace
import Kyyn.Types.SchemaMetadata
import Kyyn.Porcelain.Capability.EvolutionStore
import Kyyn.Porcelain.Capability.RootOpening
import Kyyn.Porcelain.Capability.RootExecution
import Kyyn.Porcelain.RootExecution.Types (PreparedRoot(..))
import Kyyn.Porcelain.Capability.RootStore
import Kyyn.Porcelain.Operation.Root (inspectRootAt, checkRootAt)
import Kyyn.Porcelain.Operation.Evolution (checkSavedCandidate)
import Kyyn.Surfaces.Cli (RootCommand(..))
import Kyyn.Surfaces.Result
import qualified Kyyn.Surfaces.GuestApi as GuestApi

main :: IO ()
main = do
  let withdrawal bytes = case K.parseRow bytes of
        Left err -> error (show err)
        Right row -> changeJson (Report.KnowledgeChange (Report.Withdrawn row))
      reference = withdrawal "[\"bob\",\"manager\",[\"ref\",\"alice\"]]"
      literal = withdrawal "[\"bob\",\"manager\",\"alice\"]"
  case (reference,literal) of
    (Object ref,Object txt) -> do
      unless (all ((== Just (String "alice")) . KeyMap.lookup "value") [ref,txt]) $
        error "expected decoded values"
      unless (KeyMap.lookup "assertion" ref == Just (String "[\"bob\",\"manager\",[\"ref\",\"alice\"]]") &&
              KeyMap.lookup "assertion" txt == Just (String "[\"bob\",\"manager\",\"alice\"]")) $
        error "withdrawals must preserve distinct canonical rows"
    _ -> error "expected withdrawal objects"
  let plugin = either error id (pluginName "local-file")
      instanceName = either error id (connectorName "sales")
  mapM_ (\(existed,expected) -> case clearResult plugin instanceName existed of
    Response _ payload messages _ _ -> unless
      (payload == object ["plugin" .= ("local-file" :: String),"instance" .= ("sales" :: String),"cleared" .= existed]
        && messages == [expected ++ "local-file/sales"])
      (fail "Clear output did not distinguish existing and absent evidence"))
    [(True,"Cleared evidence for "),(False,"No cached evidence for ")]
  let evidenceContract = either (error . show) id (checkContract textDescription (SchemaMetadata [] []))
      snapshot = EvidenceSnapshotRef (ConnectorInstanceRef plugin "sales")
        (EvidenceProducer (PackageIdentity "fixture") (contractId evidenceContract)) (FetchId "latest")
      latest = FetchSummary (FetchId "latest") "2026-10-07T00:00:00Z" 1 0 0 Nothing
      latestValue = object ["id" .= ("latest" :: String), "fetchedAt" .= ("2026-10-07T00:00:00Z" :: String),
        "added" .= (1 :: Integer), "updated" .= (0 :: Integer), "removed" .= (0 :: Integer), "options" .= (Nothing :: Maybe String),"report" .= Null]
      latestLine = "Latest fetch: latest  2026-10-07T00:00:00Z  1 added, 0 updated, 0 removed"
  case evidenceListResult (EvidenceCapture snapshot latest [(EvidenceId "notes.txt",EvidenceFingerprint "abc",Available ())] Nothing) of
    Response _ payload messages _ _ -> unless
      (payload == object ["selection" .= object ["plugin" .= ("local-file" :: String),"instance" .= ("sales" :: String),"fetch" .= ("latest" :: String)], "latest" .= latestValue,
        "items" .= [object ["id" .= ("notes.txt" :: String),"fingerprint" .= ("abc" :: String),"availability" .= ("Available" :: String)]]]
        && messages == [latestLine,"No connector report was supplied.","notes.txt  abc  Available"]) (fail "Current listing output lost summary or IDs/fingerprints")
  case evidenceListResult (EvidenceCapture snapshot latest [(EvidenceId "notes.txt",EvidenceFingerprint "abc",Truncated)] Nothing) of
    Response _ (Object fields) messages _ _ -> unless
      (KeyMap.lookup "items" fields == Just (toJSON [object ["id" .= ("notes.txt" :: String),"fingerprint" .= ("abc" :: String),"availability" .= ("Truncated" :: String)]])
        && messages == [latestLine,"No connector report was supplied.","notes.txt  abc  Truncated"]) (fail "Listing omitted truncation")
    _ -> fail "Expected structured listing"
  case evidenceListResult (EvidenceCapture snapshot latest [] Nothing) of
    Response _ _ messages _ _ -> unless (messages == [latestLine,"No connector report was supplied.","No current evidence."]) (fail "Empty listing output")
  case evidenceItemResult snapshot latest (EvidenceId "notes.txt")
    (Evidence (EvidenceFingerprint "abc") ["file:///notes.txt"] (Available (CheckedValue (contractId evidenceContract) (String "hello")))) [] Nothing "\"hello\"\n" of
    Response _ payload messages _ _ -> unless
      (payload == object ["selection" .= object ["plugin" .= ("local-file" :: String),"instance" .= ("sales" :: String),"fetch" .= ("latest" :: String)], "latest" .= latestValue,
        "id" .= ("notes.txt" :: String),"fingerprint" .= ("abc" :: String),"externalReferences" .= ["file:///notes.txt" :: String],"blobs" .= ([] :: [Value]),"payload" .= object ["tag" .= ("Available" :: String),"value" .= ("hello" :: String)]]
        && messages == [latestLine,"No connector report was supplied.","notes.txt  abc  Available","  Source: file:///notes.txt","\"hello\""])
      (fail "Current evidence inspection lost payload or source metadata")
  let reportContract = either (error . show) id (checkContract (D.ListDescription textDescription) (SchemaMetadata [] []))
      reportValue = toJSON (["account-" ++ show n | n <- [1..13 :: Int]])
      publicReport = FetchReport reportContract (CheckedValue (contractId reportContract) reportValue)
  case evidenceListResult (EvidenceCapture snapshot latest [] (Just publicReport)) of
    Response _ (Object fields) messages _ _ -> do
      let reported = do
            Object header <- KeyMap.lookup "latest" fields
            KeyMap.lookup "report" header
      unless (reported == Just reportValue) (fail "JSON report was truncated or omitted")
      unless (any (isInfixOf "3 omitted; use --json") messages && not (any (isInfixOf "account-13") messages))
        (fail "Human report failed to bound a long list")
    _ -> fail "Missing public report response"
  let absentContract = either (error . show) id (checkContract (D.OptionalDescription textDescription) (SchemaMetadata [] []))
      absentReport = FetchReport absentContract (CheckedValue (contractId absentContract) (object ["tag" .= ("None" :: String)]))
  case evidenceListResult (EvidenceCapture snapshot latest [] (Just absentReport)) of
    Response _ _ messages _ _ -> unless (any (isInfixOf "None") messages)
      (fail "Human report hid an absent optional reference")
  let unitContract = either (error . show) id (checkContract D.UnitDescription (SchemaMetadata [] []))
  case evidenceListResult (EvidenceCapture snapshot latest [] (Just (FetchReport unitContract (CheckedValue (contractId unitContract) (object []))))) of
    Response _ (Object fields) _ _ _ -> unless
      ((do Object header <- KeyMap.lookup "latest" fields; KeyMap.lookup "report" header) == Just (object []))
      (fail "Unit report became absent")
    _ -> fail "Missing unit report response"
  let citation = EvidenceRef "local-file" "sales" "notes.txt" []
      checkInstanceKeys (Object fields) =
        not (KeyMap.member "connector" fields) && all checkInstanceKeys (KeyMap.elems fields)
      checkInstanceKeys (Array values) = all checkInstanceKeys values
      checkInstanceKeys _ = True
      hasInstance (Object fields) = KeyMap.lookup "instance" fields == Just (String "sales") || any hasInstance (KeyMap.elems fields)
      hasInstance (Array values) = any hasInstance values
      hasInstance _ = False
      results = [evidenceListResult (EvidenceCapture snapshot latest [] Nothing)]
  mapM_ (\(Response _ payload _ _ _) -> unless (checkInstanceKeys payload) (fail "Evidence output mislabeled instance")) results
  let render name kind origin signature = case GuestApi.symbolResult
        (Right ("Example", [Api.ExportDescription name signature origin Nothing kind])) of
        Response _ _ messages _ _ -> unlines messages
  unless ("\n(>>=) :: a -> b" `isInfixOf` render ">>=" Api.ExportValue "Example.>>=" "(>>=) :: a -> b")
    (fail "Compiler operator signature was changed")
  unless ("\ntype Opaque :: Type" `isInfixOf`
      render "Opaque" Api.ExportType "Example.Opaque" "type Opaque :: Type")
    (fail "Compiler kind signature was changed")
  unless ("Defined as Example.source" `isInfixOf`
      render "source" Api.ExportValue "Example.source" "source :: Record -> Text")
    (fail "Resolved compiler origin was lost")
  let right :: Show e => Either e a -> a
      right = either (error . show) id
      empty = right (fileTree [])
      titleKey = right (K.attributeIdFromText "title")
      schema = right (V.checkElements (right (V.checkVocabulary (SchemaMetadata [] [])
        [("Example.title",K.Descriptor titleKey K.One textDescription)])))
      root = Root schema empty empty []
      value = CheckedValue (V.vocabularyId schema) (toJSON [["one","title","Unicode λ" :: String]])
      scope = right (directoryScope "/test/repository")
      kb = KnowledgeBase (Repository scope) (Subtree (right (relativePath "nested/kb")))
      revision = right (gitRevision (replicate 40 'a'))
      identity = right (evolutionId "abc")
      workspace = EvolutionWorkspace kb identity
      captured = EvolutionContext kb identity (Before revision)
        (WorkspaceSnapshot (WorkspaceManifest Nothing Nothing revision "Example" "" Draft AdHoc) empty empty empty)
      candidate = Candidate captured (EvolutionReport [] [] (ScopeReport [] []) []) root
      citedCandidate = Candidate captured (EvolutionReport [] [SnapshotStep Authored (Rationale "Because" [citation]) []] (ScopeReport [[]] []) []) root
      assert label condition = unless condition (fail label)
      runRoot :: RootCommand -> (Response, [String])
      runRoot request = runPureEff . runState ([] :: [String]) . storeRoot value . execution
        . opening kb revision root $ case request of
          ShowRoot -> inspectionCheckResult revision <$> inspectRootAt kb revision
          CheckRoot -> checkResult "Root" <$> checkRootAt kb revision
          RootTool _ -> error "Tool commands have their own dispatcher"
          RootQuery _ -> error "Query commands have their own dispatcher"
          RootOutput _ -> error "Output commands have their own dispatcher"
          RootRecipe _ -> error "Recipe commands have their own dispatcher"
          RootSchema _ -> error "Schema commands have their own dispatcher"
          RootAttribute _ -> error "Collection commands have their own dispatcher"
          RootAssertion _ -> error "Assertion commands have their own dispatcher"
      runCandidate :: Maybe (Candidate Root) -> (Response, [String])
      runCandidate selected = runPureEff . runState ([] :: [String]) . storeRoot value . execution
        . candidates selected $ checkResult "Candidate" <$> checkSavedCandidate workspace
      (shown, showCalls) = runRoot ShowRoot
      (checked, checkCalls) = runRoot CheckRoot
      (candidateChecked, candidateCalls) = runCandidate (Just candidate)
      (missing, missingCalls) = runCandidate Nothing
  let unavailable = errorDiagnostic "test.unreadable" "Check again"
  case inspectionRefusal (EvolutionSummary workspace (EvolutionName "Example") Draft) [unavailable] of
    Response Refused result ["abc  Draft  Example"] [problem] _ ->
      assert "Unreadable candidate lost summary or fabricated a report" (problem == unavailable &&
        result == object ["evolution" .= object ["id" .= String "abc","name" .= String "Example","state" .= String "Draft"]])
    _ -> fail "Unreadable candidate lost its refusal"
  case candidateResult citedCandidate of
    Response _ payload messages _ _ -> unless (checkInstanceKeys payload && hasInstance payload
      && "  Declared citations:" `elem` messages)
      (fail "Evolution citation must label its instance")
  assert "Root show bypassed checks or used wrong selection"
    (showCalls == ["open","prepare","examples","validate","value"] && exitStatus shown == 0)
  assert "Root check decoded a browsing value" (checkCalls == ["open","prepare","examples","validate"] && exitStatus checked == 0)
  assert "Candidate check opened or evaluated an evolution"
    (candidateCalls == ["candidate","prepare","examples","validate"] && exitStatus candidateChecked == 0)
  assert "Missing candidate invoked validation" (missingCalls == ["candidate"] && exitStatus missing == 1)
  let reexport = Api.ExportDescription "append" "append :: a" "Kyyn.Edit.append" Nothing Api.ExportValue
      local = Api.ExportDescription "edit" "edit :: b" "Kyyn.Workspace.Evolution.edit" (Just "Edit this root.") Api.ExportValue
      apiModule = Api.ModuleDescription "Kyyn.Workspace.Evolution" "" Nothing ["instance Options Priority"] [reexport,local]
      catalogue = Api.WorkspaceCatalogue workspace revision [apiModule]
      rendered = GuestApi.moduleResult (Right apiModule)
  case rendered of
    Response _ payload messages _ _ -> do
      assert "Workspace local declarations precede reexports"
        (elemIndex "edit :: b" messages < elemIndex "append :: a" messages)
      assert "Instance headers rendered separately from exports"
        ("-- Module instances" `elem` messages && "instance Options Priority" `elem` messages)
      assert "Instance headers in JSON" (case payload of
        Object fields -> KeyMap.lookup "instances" fields == Just (toJSON (["instance Options Priority"] :: [String]))
        _ -> False)
  case GuestApi.workspaceResult catalogue (GuestApi.modulesResult (Right ["Kyyn.Workspace.Evolution"])) of
    Response _ payload messages _ _ -> do
      assert "Discovery context lost KB, workspace or declared revision"
        (payload == object ["modules" .= (["Kyyn.Workspace.Evolution"] :: [String]),
          "context" .= object ["kb" .= ("/test/repository/nested/kb" :: String),
            "evolution" .= evolutionIdName identity, "beforeRevision" .= revisionName revision]])
      assert "Human discovery context missing revision" (any (isInfixOf (revisionName revision)) messages)
  case shown of
    Response _ _ messages warnings _ -> do
      assert "Unicode human output was corrupted" (any (isInfixOf "Unicode λ") messages)
      assert "Warning disappeared" (warnings == [warning])
  assert "Validation rejection exit" (exitStatus (validationResult "root" (ValidationReport []) False) == 1)
  case workspaceResult workspace revision "/workspace" of
    Response _ payload messages _ _ -> do
      assert "Creation omitted its Before revision"
        (any (isInfixOf (revisionName revision)) messages)
      assert "Creation JSON omitted its Before revision"
        (payload == object ["id" .= evolutionIdName identity, "path" .= ("/workspace" :: String),
          "beforeRevision" .= revisionName revision, "state" .= ("Draft" :: String)])
  assert "Human fact location leaked constructors"
    (diagnosticText (Diagnostic Error "bad" "Invalid" (Just (AssertionLocation "todos" "001" (Just "title")))) ==
      "Error [bad] Invalid (todos/001.title)")
  assert "Human source location" (diagnosticText (Diagnostic Error "bad" "Invalid" (Just (SourceLocation "Schema.hs" 2 3))) ==
    "Error [bad] Invalid (Schema.hs:2:3)")
  assert "Human example location" (diagnosticText (Diagnostic Error "bad" "Invalid" (Just (ExampleLocation "receipt"))) ==
    "Error [bad] Invalid (example receipt)")
  assert "Accepted-complete exit" (exitStatus (acceptanceResult (AcceptedCommit revision WorkingTreeUpdated)) == 0)
  let incomplete = acceptanceResult (AcceptedCommit revision (WorkingTreeUpdateIncomplete [errorDiagnostic "sync" "locked"]))
  assert "Accepted-but-incomplete was hidden" (exitStatus incomplete == 4)
  assert "Already accepted is a lifecycle refusal"
    (exitStatus (acceptanceResult (NotAccepted (NotReady Accepted))) == 1)
  assert "Interruption exit" (exitStatus (interruption (Just identity)) == 130)
  let failure = refusal [errorDiagnostic "bad" "Invalid"]
  assert "Stable diagnostic envelope" (responseJson failure == object
    ["outcome" .= ("Refused" :: String), "result" .= Null, "diagnostics" .=
      [object ["severity" .= ("Error" :: String),"code" .= ("bad" :: String),"message" .= ("Invalid" :: String),"location" .= Null]]])
  putStrLn "CLI adapters preserve selection, checks, diagnostics, Unicode and outcome exits."

warning :: Diagnostic
warning = Diagnostic Warning "review" "Review this root" Nothing

record :: State [String] :> es => String -> Eff es ()
record name = modify (++ [name])

opening :: State [String] :> es => KnowledgeBase -> GitRevision -> Root -> Eff (RootOpening : es) a -> Eff es a
opening kb@(KnowledgeBase repository _) revision root = interpret $ \_ -> \case
  LoadRootAt selected at (Subtree path)
    | selected == repository && at == revision && Right path == rootLocation kb -> record "open" >> pure (Right root)
  _ -> error "Wrong root operation or selection"

execution :: State [String] :> es => Eff (RootExecution : es) a -> Eff es a
execution = interpret $ \_ -> \case
  PrepareRoot root -> record "prepare" >> pure (Right (PreparedRoot root "validator" (error "Unexpected guest execution") [] [] [] Nothing))
  ValidateRoot _ -> record "validate" >> pure (Right (ValidationReport [warning]))
  _ -> error "Unexpected query execution"

storeRoot :: State [String] :> es => CheckedValue -> Eff (RootStore : es) a -> Eff es a
storeRoot value = interpret $ \_ -> \case
  ReadExamples _ _ -> record "examples" >> pure (Right [])
  LoadRootValueForChecking _ -> record "value" >> pure (Right value)
  _ -> error "Unexpected root-store operation"

candidates :: State [String] :> es => Maybe (Candidate Root) -> Eff (EvolutionStore : es) a -> Eff es a
candidates selected = interpret $ \_ -> \case
  LoadCandidate _ -> record "candidate" >> pure (Right selected)
  _ -> error "Unexpected evolution-store operation"

textDescription :: D.Description
textDescription = D.ScalarDescription (D.TypeIdentity "text" "Data.Text.Internal" "Text" []) D.TextScalar "text" []
