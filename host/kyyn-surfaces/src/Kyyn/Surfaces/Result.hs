{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Surfaces.Result
  ( Response(..), Outcome(..), exitStatus, responseJson, diagnosticText
  , success, refusal, operationalFailure, interruption, previewRefusal, evolutionCheckResult, withWarnings, operationalDiagnostic
  , changeJson, manifestoResult, rootResult, workspaceResult, summariesResult, inspectionResult, inspectionRefusal, candidateResult
  , provenanceText, proposalReview, validationResult, checkResult, inspectionCheckResult, acceptanceResult, stateResult, initializationResult, pluginResult
  ) where

import Data.Char (isControl)
import Data.Aeson (Value(..), object, (.=), encode, toJSON)
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Kyyn.Domain.AssertionProposal (AssertionEffects(..))
import Kyyn.Types.Mandate (principalKey)
import Kyyn.Domain.SourceProposal (SourceStep(..))
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Domain.Vocabulary (vocabulary)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Evolution
import Kyyn.Domain.EvolutionScope (Claim, SourceEffect, effectClaim, reviewScope)
import Kyyn.Domain.EvolutionReport
import qualified Kyyn.Types.Assertion as K
import Kyyn.Domain.SnapshotReport hiding (KnowledgeChange)
import qualified Kyyn.Domain.SnapshotReport as Report
import qualified Kyyn.Domain.StoredSnapshot as Stored
import qualified Kyyn.Domain.Recipe as Recipe
import Kyyn.Domain.Failure
import Kyyn.Domain.Git (GitRevision, revisionName, LocalBranch(..), Repository(..), TreePath(..), gitUrlText)
import Kyyn.Domain.Plugin (InstalledPlugin(..), PluginOrigin(..), PluginRepository(..), pluginNameText)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Path (relativeName, scopePath, scopedPath)
import Kyyn.Domain.Publication
import Kyyn.Domain.Root (Root(..), CheckedValue(..))
import Kyyn.Domain.Workspace (EvolutionState(..), WorkspaceManifest(..), originator)
import Kyyn.Porcelain.Validated (Validated, validatedValue)
import Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), declarationValue)
import Kyyn.Types.Evidence (EvidenceRef(..))
import Kyyn.Types.KnowledgeBase (RecipeId(..), FlowEntryRef(..))

data Outcome = Succeeded | Refused | Failed | Incomplete | Interrupted deriving (Eq, Show)
-- The last field names what was read (revision, evolution); Null when a command has no such context.
data Response = Response Outcome Value [String] [Diagnostic] Value deriving (Eq, Show)

exitStatus :: Response -> Int
exitStatus (Response outcome _ _ _ _) = case outcome of
  Succeeded -> 0
  Refused -> 1
  Failed -> 3
  Incomplete -> 4
  Interrupted -> 130

responseJson :: Response -> Value
responseJson (Response outcome result _ diagnostics context) = object
  (["outcome" .= show outcome, "result" .= result, "diagnostics" .= map diagnosticJson diagnostics]
    ++ ["context" .= context | context /= Null])

success :: Value -> [String] -> Response
success result text = Response Succeeded result text [] Null

pluginResult :: EvolutionId -> InstalledPlugin -> Response
pluginResult evolution (InstalledPlugin name location (PluginOrigin repository path revision)) =
  let (kind, source) = case repository of
        LocalRepository scope -> ("Local" :: String, scopePath scope)
        RemoteRepository url -> ("Git", gitUrlText url)
      subdirectory = case path of WholeTree -> Nothing; Subtree selected -> Just (relativeName selected)
      configPath = "evolutions/" ++ evolutionIdName evolution ++ "/target/plugins/config/" ++ pluginNameText name ++ ".dhall"
      guide = "kyyn-v2 plugin guide " ++ pluginNameText name ++ " --evolution " ++ evolutionIdName evolution
      schema = "kyyn-v2 plugin connector schema show " ++ pluginNameText name ++ " --evolution " ++ evolutionIdName evolution
      check = "kyyn-v2 evolution check " ++ evolutionIdName evolution
      instructions = "Copy the plugin guide's instance example to the configuration path, fill in your settings, then check the evolution. Existing configuration is preserved. " ++
        "In change/Evolution.hs declare the changed PluginPackage " ++ show (pluginNameText name) ++
        " and any changed PluginConfiguration " ++ show (pluginNameText name) ++
        ". Use Add for new entries, Modify for updates and Remove for deletions."
  in success
    (object ["name" .= pluginNameText name, "location" .= scopePath location,
      "origin" .= object ["repository" .= object ["kind" .= kind, "location" .= source],
        "path" .= subdirectory, "revision" .= revisionName revision],
      "configuration" .= object ["path" .= configPath, "relativeTo" .= ("kb" :: String),
        "instructions" .= instructions, "guideCommand" .= guide, "schemaCommand" .= schema, "checkCommand" .= check]])
    ["Installed plugin " ++ pluginNameText name, "Location: " ++ scopePath location,
      "Source: " ++ source ++ maybe "" (\selected -> " (" ++ selected ++ ")") subdirectory,
      "Revision: " ++ revisionName revision,
      "Configuration file (relative to the KB): " ++ configPath,
      "The target/plugins/config directory is ready. " ++ instructions,
      "Next, from the KB directory:", "  " ++ guide, "  " ++ schema,
      "After writing configuration: " ++ check]

initializationResult :: CheckResult InitializationResult -> Response
initializationResult (Rejected report) = validationResult "Initialization" report False
initializationResult (Passed (InitializedRoot revision (LocalBranch branch) (KnowledgeBase (Repository repository) prefix) checkout) (ValidationReport warnings)) =
  let complete = checkout == WorkingTreeUpdated
      diagnostics = case checkout of WorkingTreeUpdated -> []; WorkingTreeUpdateIncomplete values -> values
      location = case prefix of WholeTree -> scopePath repository; Subtree path -> scopedPath repository path
      rootPath = case prefix of WholeTree -> "root"; Subtree path -> relativeName path ++ "/root"
      tapsPath = case prefix of WholeTree -> "taps.dhall"; Subtree path -> relativeName path ++ "/taps.dhall"
      quote value = "'" ++ concatMap (\c -> if c == '\'' then "'\\''" else [c]) value ++ "'"
  in Response (if complete then Succeeded else Incomplete)
    (object ["revision" .= revisionName revision, "branch" .= branch, "path" .= location, "checkoutSynchronized" .= complete])
    (["Initialized knowledge base at " ++ location, "Committed " ++ revisionName revision ++ " on " ++ branch] ++
      if complete then ["Next, from the KB directory: kyyn-v2 evolution new NAME"] else [])
    (warnings ++ diagnostics ++ if complete then [] else [errorDiagnostic "kb.checkout-incomplete"
      ("The root is committed. Restore its checkout with: git -C " ++ quote (scopePath repository) ++
       " restore --source=" ++ revisionName revision ++ " --staged --worktree -- " ++ quote rootPath ++ " " ++ quote tapsPath ++
       "\nRe-running kb init will refuse the existing root.")]) Null

refusal :: [Diagnostic] -> Response
refusal diagnostics = Response Refused Null [] diagnostics Null

operationalFailure :: OperationalFailure -> Response
operationalFailure failure = Response Failed Null [] [operationalDiagnostic failure] Null

interruption :: Maybe EvolutionId -> Response
interruption identity = Response Interrupted Null [] [errorDiagnostic "execution.interrupted"
  ("Operation interrupted." ++ maybe "" (\value ->
    " Acceptance may already have occurred. Inspect evolution " ++ evolutionIdName value ++
    "; inspect git status and restore the checkout from Git if acceptance already committed.") identity)] Null

previewRefusal :: PreviewRejection -> Response
previewRefusal (CompilationRejected diagnostics) = refusal diagnostics
previewRefusal (ProposedCodeRejected diagnostics) = refusal diagnostics
previewRefusal (EvolutionRejected (EvolutionFailure diagnostics)) = refusal diagnostics

evolutionCheckResult :: EvolutionId -> Maybe [CommitPath]
  -> Either PreviewRejection (CheckResult (Candidate (Validated Root))) -> Response
evolutionCheckResult identity planned result = case result of
  Left rejected ->
    let Response outcome _ messages diagnostics _ = previewRefusal rejected
        notice = "No new candidate was produced for " ++ name ++
          ". Any earlier saved candidate is unchanged; evolution show " ++ name ++ " will still show that earlier result."
    in Response outcome (object ["id" .= name, "candidateSaved" .= False])
      (notice : messages) diagnostics Null
  Right (Rejected (ValidationReport diagnostics)) -> Response Refused
    (object ["id" .= name, "candidateSaved" .= True, "passed" .= False])
    ["Saved candidate " ++ name ++ ": checks failed. Inspect it with evolution show " ++ name ++ "."] diagnostics Null
  Right (Passed checked (ValidationReport diagnostics)) ->
    let Response outcome value messages _ context = withCommit planned (candidateResult (fmap validatedValue checked))
    in Response outcome value (messages ++ ["Checks passed."]) diagnostics context
  where name = evolutionIdName identity

manifestoResult :: Maybe Text.Text -> Response
manifestoResult purpose = success (object ["manifesto" .= purpose]) $ case purpose of
  Nothing -> ["No manifesto."]
  Just body -> "Manifesto" : map (("  " ++) . Text.unpack . Text.map safe) (Text.lines body)
  where
    safe c | isControl c && c /= '\t' = '\xfffd'
           | otherwise = c

rootResult :: GitRevision -> Root -> CheckedValue -> Response
rootResult revision (Root schema _ _ _) (CheckedValue _ value) = success
  (object ["revision" .= revisionName revision, "schema" .= vocabulary schema, "value" .= value])
  ["Root at " ++ revisionName revision, jsonText value]

workspaceResult :: EvolutionWorkspace -> GitRevision -> FilePath -> Response
workspaceResult (EvolutionWorkspace _ identity) revision path = success
  (object ["id" .= evolutionIdName identity, "path" .= path, "beforeRevision" .= revisionName revision, "state" .= ("Draft" :: String)])
  ["Created draft " ++ evolutionIdName identity, "Before " ++ revisionName revision, path]

summariesResult :: [EvolutionSummary] -> Response
summariesResult summaries = success (object ["evolutions" .= map summaryJson summaries])
  (if null summaries then ["No evolutions."] else map summaryText summaries)

inspectionRefusal :: EvolutionSummary -> [Diagnostic] -> Response
inspectionRefusal summary diagnostics = Response Refused
  (object ["evolution" .= summaryJson summary]) [summaryText summary] diagnostics Null

provenanceText :: WorkspaceManifest -> [String]
provenanceText manifest@(WorkspaceManifest _ accepted _ _ _ _ _) =
  ["Proposed by " ++ label who | Just who <- [originator manifest]] ++
  ["Accepted by " ++ label who | Just who <- [accepted]]
  where
    label LocalOperator = "local operator"
    label (Impersonate principal) = "principal " ++ show (principalKey principal)
    label Unspecified = "anonymous"

inspectionResult :: (EvolutionSummary, WorkspaceManifest, Maybe EvolutionReport) -> Maybe [CommitPath] -> Response
inspectionResult (summary, manifest@(WorkspaceManifest _ accepted _ _ _ _ _), report) planned = withCommit planned $ success
  (object (["evolution" .= summaryJson summary, "report" .= fmap reportJson report] ++
    ["proposedBy" .= actor who | Just who <- [originator manifest]] ++
    ["acceptedBy" .= actor who | Just who <- [accepted]]))
  ([summaryText summary] ++ provenanceText manifest ++ maybe ["No saved report."] reportText report)
  where
    actor LocalOperator = object ["mode" .= String "operator"]
    actor (Impersonate who) = object ["mode" .= String "principal","principal" .= principalKey who]
    actor Unspecified = object ["mode" .= String "anonymous"]

-- Add the paths acceptance would commit, when a saved candidate makes them known.
withCommit :: Maybe [CommitPath] -> Response -> Response
withCommit (Just paths) (Response outcome (Object fields) messages diagnostics context) =
  Response outcome (Object (Keys.insert "commit" (commitJson paths) fields)) (messages ++ commitText paths) diagnostics context
withCommit _ response = response

withWarnings :: [Diagnostic] -> Response -> Response
withWarnings added (Response outcome value messages diagnostics context) =
  Response outcome value messages (diagnostics ++ [Diagnostic Warning code message location | Diagnostic _ code message location <- added]) context

commitJson :: [CommitPath] -> Value
commitJson paths = object ["paths" .= [object ["path" .= relativeName path, "change" .= changeName change, "reason" .= reasonName reason]
  | CommitPath path change reason <- paths]]
  where
    changeName PathAdded = "added" :: String
    changeName PathModified = "modified"
    changeName PathDeleted = "deleted"
    reasonName KnowledgeChange = "knowledge" :: String
    reasonName SourceChange = "source"
    reasonName FormattingOnly = "formatting-only"
    reasonName ModeOnly = "mode-only"
    reasonName WorkspaceRecord = "workspace"

commitText :: [CommitPath] -> [String]
commitText paths = ("Acceptance would commit " ++ count (length paths) ++ ":") : concat
  [ group "Assertions and recipe state" KnowledgeChange Nothing
  , group "Source and configuration" SourceChange Nothing
  , group "File mode only (contents unchanged; recorded as non-executable)" ModeOnly Nothing
  , group "Formatting only (values unchanged; rewritten in Kyyn's Dhall encoding)" FormattingOnly (Just 5)
  , group "Retained workspace" WorkspaceRecord (Just 5) ]
  where
    count n = show n ++ (if n == 1 then " path" else " paths")
    group title reason limit = case [(change, path) | CommitPath path change selected <- paths, selected == reason] of
      [] -> []
      selected ->
        let shown = maybe selected (`take` selected) limit
            hidden = length selected - length shown
        in ("  " ++ title ++ ", " ++ count (length selected) ++ ":")
          : ["    " ++ letter change ++ " " ++ relativeName path | (change, path) <- shown]
          ++ ["    and " ++ show hidden ++ " more (--json lists all)" | hidden > 0]
    letter PathAdded = "A"
    letter PathModified = "M"
    letter PathDeleted = "D"

candidateResult :: Candidate Root -> Response
candidateResult (Candidate (EvolutionContext _ identity selectedBefore _) report (Root schema _ _ _)) = success
  (object ["id" .= evolutionIdName identity, "beforeRevision" .= revisionName (beforeRevision selectedBefore),
    "schema" .= vocabulary schema, "report" .= reportJson report])
  (["Saved candidate for " ++ evolutionIdName identity] ++ reportText report)

validationResult :: String -> ValidationReport -> Bool -> Response
validationResult subject (ValidationReport diagnostics) passed = Response
  (if passed then Succeeded else Refused)
  (object ["subject" .= subject, "passed" .= passed])
  [subject ++ if passed then ": checks passed." else ": checks failed."] diagnostics Null

checkResult :: String -> CheckResult a -> Response
checkResult subject result = case result of
  Rejected report -> validationResult subject report False
  Passed _ report -> validationResult subject report True

inspectionCheckResult :: GitRevision -> CheckResult (Validated Root, CheckedValue) -> Response
inspectionCheckResult revision result = case result of
  Rejected report -> validationResult ("Root at " ++ revisionName revision) report False
  Passed (root,assertions) (ValidationReport warnings) -> case rootResult revision (validatedValue root) assertions of
    Response outcome value text _ context -> Response outcome value text warnings context

stateResult :: EvolutionId -> EvolutionState -> Response
stateResult identity state = success
  (object ["id" .= evolutionIdName identity, "state" .= show state])
  [evolutionIdName identity ++ " " ++ show state]

-- Do not render untrusted rationale, evidence, notes, or raw candidate material.
proposalReview :: EvolutionId -> GitRevision -> (LocalCaller,[SourceStep],[FilePath]) -> Response
proposalReview identity revision (who,steps,paths) = success
  (object ["id" .= evolutionIdName identity,"base" .= revisionName revision,
    "originator" .= origin,"operator" .= (who == LocalOperator),"rationaleOmitted" .= True,
    "omissions" .= omissions,"workspacePaths" .= paths,"steps" .= map step steps])
  (["Proposal " ++ evolutionIdName identity ++ " from " ++ show origin,
    "Base " ++ revisionName revision] ++ omissions ++ map (("  " ++) . show) paths ++ concat (zipWith display [1::Int ..] steps))
  where
    omissions = ["Review omits archived rationale, evidence references and notes."] ++
      ["Review omits source text, change inputs and recipe state. Inspect the workspace files before accepting." | not (null paths)]
    triple (K.Assertion entity key value) = object ["entity" .= K.entityKey entity,
      "attribute" .= K.attributeKey key,"value" .= K.valueJSON value]
    delta (K.Changes old new) = object ["withdrawals" .= map triple old,"additions" .= map triple new]
    origin = case who of
      Impersonate principal -> principalKey principal
      LocalOperator -> "operator"
      Unspecified -> "anonymous"
    step (SourceStep (AssertionEffects edits net) claims recipes) = object
      ["requests" .= map delta edits,"net" .= delta net,"subjects" .= map claimJson claims,
       "recipes" .= [key | RecipeId key <- recipes]]
    display index (SourceStep (AssertionEffects edits net) claims recipes) =
      ["Step " ++ show index ++ " " ++ show (fmap relativeName claim) | claim <- claims] ++
      ["Recipe definition " ++ show key | RecipeId key <- recipes] ++
      ["Step " ++ show index ++ " requests"] ++ concatMap rows edits ++ ["Net change"] ++ rows net
    rows (K.Changes old new) = map (line "- ") old ++ map (line "+ ") new
    line prefix = (prefix ++) . Text.unpack . Text.decodeUtf8 . K.rowBytes

acceptanceResult :: AcceptanceResult -> Response
acceptanceResult result = case result of
  NotAccepted problem -> refusal (case problem of
    BaseMismatch expected actual -> [errorDiagnostic "acceptance.base-mismatch"
      ("Before is " ++ revisionName expected ++ "; current head is " ++ maybe "absent" revisionName actual ++
       ". If this evolution was already committed, inspect git status and restore the checkout from Git. " ++
       "Otherwise update Before and check the evolution again.")]
    NotReady Accepted -> [errorDiagnostic "acceptance.not-ready" "Evolution is already Accepted."]
    NotReady state -> [errorDiagnostic "acceptance.not-ready" ("Evolution is " ++ show state ++ "; mark it ready before accepting.")]
    CheckoutMismatch (LocalBranch selected) actual -> [errorDiagnostic "acceptance.checkout-mismatch"
      ("Expected checked-out branch " ++ selected ++ "; found " ++ maybe "detached HEAD" (\(LocalBranch name) -> name) actual)]
    WorkspaceChanged identity -> [errorDiagnostic "acceptance.workspace-changed"
      ("Inputs changed for " ++ evolutionIdName identity ++ "; check it again.")]
    OverlappingEdits paths -> [errorDiagnostic "acceptance.overlapping-edits"
      ("Resolve local edits before accepting: " ++ unwords (map relativeName paths))]
    InvalidMaterial diagnostics -> diagnostics)
  AcceptedCommit revision outcome -> checkoutResult revision outcome
checkoutResult :: GitRevision -> WorkingTreeOutcome -> Response
checkoutResult accepted outcome = Response
  (case outcome of WorkingTreeUpdated -> Succeeded; WorkingTreeUpdateIncomplete _ -> Incomplete)
  (object ["accepted" .= True, "acceptingCommit" .= revisionName accepted,
    "checkoutUpdated" .= (outcome == WorkingTreeUpdated)])
  ["Accepted at " ++ revisionName accepted ++ case outcome of
    WorkingTreeUpdated -> "; checkout synchronized."
    WorkingTreeUpdateIncomplete _ -> "; checkout incomplete. Follow the Git restore instructions below."]
  (case outcome of WorkingTreeUpdated -> []; WorkingTreeUpdateIncomplete diagnostics -> diagnostics) Null

summaryJson :: EvolutionSummary -> Value
summaryJson (EvolutionSummary (EvolutionWorkspace _ identity) (EvolutionName name) state) = object
  ["id" .= evolutionIdName identity, "name" .= name, "state" .= show state]

summaryText :: EvolutionSummary -> String
summaryText (EvolutionSummary (EvolutionWorkspace _ identity) (EvolutionName name) state) =
  evolutionIdName identity ++ "  " ++ show state ++ "  " ++ name

reportJson :: EvolutionReport -> Value
reportJson (EvolutionReport plugins steps scope _) = object
  ["steps" .= zipWith (snapshotStepJson plugins) steps reviewed, "plugins" .= map pluginJson plugins,
   "unclaimedChanges" .= map (effectJson plugins) unclaimed]
  where
    (reviewed,unclaimed) = reviewScope scope
    pluginJson (PluginChange name old new paths) = object
      ["name" .= pluginNameText name, "before" .= fmap originJson old,
       "after" .= fmap originJson new, "files" .= map relativeName paths]
claimJson :: Claim -> Value
claimJson = declarationValue (Text.pack . relativeName)

effectJson :: [PluginChange] -> SourceEffect -> Value
effectJson plugins effect = case claimJson (effectClaim effect) of
  Object fields -> Object (Keys.insert "paths" (toJSON (effectPaths plugins effect)) fields)
  value -> value

reportText :: EvolutionReport -> [String]
reportText (EvolutionReport plugins steps scope _) =
  concat (zipWith step steps reviewed) ++
  (if null unclaimed then [] else "Unclaimed changes" : concatMap sourceLines unclaimed)
  where
    (reviewed,unclaimed) = reviewScope scope
    sourceLines effect = ["  " ++ show (fmap relativeName (effectClaim effect))] ++
      maybe ["    " ++ path | path <- effectPaths plugins effect] pluginLines (effectPlugin plugins effect)
    step (SnapshotStep origin (Rationale explanation evidence) changes) (effects,unmatched) =
      [show origin ++ ": " ++ Text.unpack explanation]
      ++ (if null evidence then [] else "  Declared citations:" : concatMap citation evidence)
      ++ concatMap sourceLines effects
      ++ ["  Unmatched declaration: " ++ show (fmap relativeName claim) | claim <- unmatched]
      ++ ["  " ++ jsonText (changeJson change) | change <- changes]
      ++ ["  No changes." | null changes && null effects && null unmatched]
    citation (EvidenceRef producer instanceName source references) =
      ["    " ++ Text.unpack producer ++ " / instance " ++ Text.unpack instanceName ++ " / " ++ Text.unpack source]
      ++ ["      " ++ Text.unpack reference | reference <- references]
pluginLines :: PluginChange -> [String]
pluginLines (PluginChange name old new paths) =
  ["Plugin " ++ pluginNameText name ++ ": " ++ revision old ++ " → " ++ revision new]
  ++ ["  before source: " ++ maybe "(absent)" originText old, "  after source:  " ++ maybe "(absent)" originText new]
  ++ ["  changed: " ++ relativeName path | path <- paths]
  where revision = maybe "(absent)" (\(PluginOrigin _ _ selected) -> take 8 (revisionName selected))

snapshotStepJson :: [PluginChange] -> SnapshotStep -> ([SourceEffect],[Claim]) -> Value
snapshotStepJson plugins (SnapshotStep origin (Rationale explanation evidence) changes) (effects,unmatched) = object
  ["sourceEffects" .= map (effectJson plugins) effects, "unmatchedClaims" .= map claimJson unmatched,
   "origin" .= show origin, "explanation" .= explanation,
   "evidence" .= [object ["producer" .= producer,"instance" .= connector,"source" .= source,
     "externalReferences" .= references] | EvidenceRef producer connector source references <- evidence],
   "changes" .= map changeJson changes]

changeJson :: SnapshotChange -> Value
changeJson = change
  where
    change (Report.KnowledgeChange delta) =
      let (kind,row) = case delta of Asserted x -> ("Asserted",x); Withdrawn x -> ("Withdrawn",x)
          K.Assertion e a value = row
      in object ["kind" .= String kind, "entity" .= K.entityKey e,
                 "attribute" .= K.attributeKey a, "value" .= K.valueJSON value,
                 "assertion" .= Text.decodeUtf8 (K.rowBytes row)]
    change (SnapshotRecipeChange (RecipeId identity) before after) = object
      ["kind" .= String "Recipe","id" .= identity,"before" .= fmap recipe before,"after" .= fmap recipe after]
    recorded (Stored.RecordedValue shape value) = object
      ["shape" .= either (String . Text.pack) toJSON (Stored.storageShape shape),"value" .= value]
    recipe (Stored.RecordedRecipe definition state) = object ["definition" .= method definition,"state" .= recorded state]
    method (Recipe.OpenRecipe lifetime instructions name) = object
      ["kind" .= String "OpenAgent","lifetime" .= lifetime,"instructions" .= instructions,"stateType" .= name]
    method (Recipe.ClosedRecipe lifetime (FlowEntryRef name)) = object ["kind" .= String "ClosedAgent","lifetime" .= lifetime,"flow" .= name]

originJson :: PluginOrigin -> Value
originJson (PluginOrigin repository path revision) = object
  ["source" .= originRepository repository,"path" .= (case path of WholeTree -> Nothing; Subtree p -> Just (relativeName p)),
   "revision" .= revisionName revision]

originText :: PluginOrigin -> String
originText (PluginOrigin repository path _) = originRepository repository ++ case path of
  WholeTree -> ""
  Subtree p -> " (" ++ relativeName p ++ ")"

originRepository :: PluginRepository -> String
originRepository (LocalRepository scope) = scopePath scope
originRepository (RemoteRepository url) = gitUrlText url

diagnosticText :: Diagnostic -> String
diagnosticText (Diagnostic severity code message location) =
  show severity ++ " [" ++ Text.unpack code ++ "] " ++ Text.unpack message ++ maybe "" (\value -> " (" ++ locationText value ++ ")") location
  where
    locationText (AssertionLocation entity identity field) = Text.unpack entity ++ "/" ++ Text.unpack identity ++ maybe "" (('.' :) . Text.unpack) field
    locationText (SourceLocation path line column) = Text.unpack path ++ ":" ++ show line ++ ":" ++ show column
    locationText (ExampleLocation name) = "example " ++ Text.unpack name

diagnosticJson :: Diagnostic -> Value
diagnosticJson (Diagnostic severity code message location) = object
  ["severity" .= show severity, "code" .= code, "message" .= message, "location" .= fmap encodeLocation location]
  where
    encodeLocation (AssertionLocation entity identity field) = object
      ["kind" .= ("assertion" :: String), "entity" .= entity, "attribute" .= identity, "field" .= field]
    encodeLocation (SourceLocation path line column) = object
      ["kind" .= ("source" :: String), "path" .= path, "line" .= line, "column" .= column]
    encodeLocation (ExampleLocation name) = object ["kind" .= ("example" :: String), "name" .= name]

jsonText :: Value -> String
jsonText = Text.unpack . Text.decodeUtf8 . Bytes.toStrict . encode
