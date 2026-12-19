{-# LANGUAGE GADTs, LambdaCase, OverloadedRecordDot, OverloadedStrings #-}
module Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution) where

import Kyyn.Domain.Guest (ProjectionDescriptor(..))
import Control.Monad (forM_, unless, forM)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Kyyn.Types.Assertion.Snapshot (snapshotValue)
import Data.Aeson (Value, toJSON, encode, parseJSON)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString.Lazy as Lazy
import qualified Kyyn.Types.Assertion as K
import qualified Data.Text as Text
import Effectful.Error.Static (catchError)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Vocabulary (CheckedVocabulary, vocabularyId)
import Kyyn.Domain.Contract (contractShape, contractId)
import Kyyn.Domain.Diagnostic (Diagnostic, ValidationReport(..), errorDiagnostic)
import Kyyn.Domain.Failure (operationalDiagnostic, OperationalFailure(..), ProcessDiagnostic(..), ProcessOperation(..))
import Kyyn.Domain.Root (Root(..), SourceRoot(..), RootDefinition(..), CheckedValue(..))
import Kyyn.Domain.Recipe (RecipeDefinition(..), StoredRecipe(..), recipeDefinition)
import Kyyn.Domain.Query (QueryDefinition(..), QueryDescriptor(..), QueryResult(..))
import Kyyn.Domain.FileTree (files)
import Kyyn.Domain.CompiledEntry (CompiledEntry, compiledEntries, entryDescription, entryProgram)
import Kyyn.Domain.Guest (InspectedSchema(..), InspectedVocabulary(..))
import qualified Kyyn.Types.Guest as G
import Kyyn.Plumbing.Capability.Failure (Failure, raiseFailure)
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation, compileGuest, guestSources, GuestSelection(..))
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection, describeGuest)
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution, executeEntry, executeEntryWith, executeCompiledEntry)
import Kyyn.Plumbing.Protocol.Validation (decodeReport)
import Kyyn.Plumbing.Protocol.Query (decodeAssertionReply)
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), Lifetime(..), InteractionBindings(..))
import qualified Kyyn.Plumbing.Capability.DhallHandling as Dhall
import Kyyn.Porcelain.Capability.RootStore (RootStore, readRootDefinition, loadRootValueForChecking, checkRecipeValue)
import Kyyn.Porcelain.Capability.RootExecution (RootExecution(..), ReadInput(..), readProjections)
import Kyyn.Porcelain.Capability.PluginPreparation (PluginPreparation, preparePluginsFromGuest, validatePlugins)
import Kyyn.Porcelain.Protocol.EventBindings (checkEventBindings)
import Kyyn.Porcelain.Protocol.ModelConfiguration (readModelConfiguration)
import Kyyn.Porcelain.Protocol.RecipeContracts (inspectRecipeContracts)
import Kyyn.Porcelain.Protocol.OutputBindings (prepareOutputs)
import Kyyn.Porcelain.RootExecution.Types (PreparedRoot(..), PreparedQuery(..))

runRootExecution
  :: (RootStore :> es, GuestCompilation :> es, GuestInspection :> es, GuestExecution :> es,
      Failure :> es, PluginPreparation :> es, Dhall.DhallHandling :> es)
  => Eff (RootExecution : es) a -> Eff es a
runRootExecution = interpret $ \_ -> \case
  PrepareRoot root@(Root contract _ code recipes) -> runExceptT $ do
    definition@(RootDefinition _ _ _ declarations _ _ outputs registrations policy purpose) <- ExceptT (readRootDefinition code)
    source <- checked "root.sources" (guestSources RootEntries (files code))
    program <- ExceptT (compileGuest source)
    description <- ExceptT (describeGuest program)
    let entries = compiledEntries program description
    -- A target must supply exactly the policy the manifest registers,
    -- compiled for this vocabulary, including on an operator recovery.
    let policies = [(binding,schema.checkedVocabulary) | entry <- entries,
          G.MandateEntry _ binding schema <- [entryDescription entry]]
    unless (policies == maybe [] (\binding -> [(binding,contract)]) policy)
      (throwE [errorDiagnostic "root.mandates" "Guest policy does not match the selected KB definition"])
    validatorEntry <- case [entry | entry <- entries, G.ValidatorEntry _ schema <- [entryDescription entry],
          vocabularyId schema.checkedVocabulary == vocabularyId contract,
          [(Text.unpack n,Text.unpack b) | ProjectionDescriptor n b _ _ <- schema.projectionCatalogue] == registrations] of
      [entry] -> pure entry
      _ -> throwE [errorDiagnostic "root.validator" "Guest did not describe the selected Root validator"]
    plugins <- ExceptT (preparePluginsFromGuest code program description)
    forM_ [bindings | NamedRecipe _ recipe <- recipes, ClosedRecipe (Interactive bindings) _ <- [recipeDefinition recipe]] $ \bindings ->
      ExceptT (pure (checkEventBindings bindings.events plugins))
    _ <- ExceptT (readModelConfiguration code)
    states <- ExceptT (inspectRecipeContracts (SourceRoot contract code definition [])
      [NamedRecipe identity (recipeDefinition recipe) | NamedRecipe identity recipe <- recipes])
    _ <- forM (zip recipes states) $ \(NamedRecipe identity (StoredRecipe _ _ _ (CheckedValue _ value)),
      (NamedRecipe actual _,_,inspected)) -> do
        unless (identity == actual)
          (throwE [errorDiagnostic "recipe.inspection-order" "Inspected recipe order differs from the requested recipe order"])
        ExceptT (checkRecipeValue inspected value)
    queries <- forM declarations $ \(QueryDefinition name documentation _ _ _ _ _) ->
      case [(entry,input.contract,result.contract) | entry <- entries,
          G.QueryEntry actual (G.QueryContracts schema input result) <- [entryDescription entry],
          actual == Text.pack name, vocabularyId schema.checkedVocabulary == vocabularyId contract] of
        [(entry,input,result)] -> pure (PreparedQuery (QueryDescriptor name documentation input result) name entry)
        _ -> throwE [errorDiagnostic "query.description" ("Guest did not describe query " ++ name)]
    preparedOutput <- ExceptT (pure (prepareOutputs queries plugins outputs))
    pure (PreparedRoot root "validate" validatorEntry queries plugins preparedOutput purpose)
  ValidateRoot (PreparedRoot root selected entry _ plugins _ _) -> runExceptT $ do
    CheckedValue _ value <- ExceptT (loadRootValueForChecking root)
    output <- ExceptT (Right <$> executeEntry entry value)
    case decodeReport output of
      Left message -> protocolFailure selected message
      Right (ValidationReport report) -> do
        ValidationReport pluginReport <- ExceptT (validatePlugins plugins)
        pure (ValidationReport (report ++ pluginReport))
  ExecuteProjection source name keys -> projectionAttempt $ runExceptT $ do
    let (schema,entry,_) = readBindings source
        catalogue = readProjections source
    (binding,result) <- case [(b,c) | ProjectionDescriptor n b _ c <- catalogue, n == name] of
      [one] -> pure one
      _ -> throwE [errorDiagnostic "projection.unknown" ("Unknown projection: " ++ Text.unpack name)]
    let selected = Text.unpack (name <> " (" <> binding <> ")")
        subjects = map K.entityKey keys
    value <- readSnapshot source
    output <- ExceptT (Right <$> executeCompiledEntry selected (entryProgram entry)
      (Lazy.toStrict (encode (G.Project name value subjects))))
    (batch,_) <- either (protocolFailure selected) pure (decodeAssertionReply schema output)
    rows <- either (protocolFailure selected) pure (parseEither parseJSON batch)
    unless (map fst rows == subjects) (protocolFailure selected "Unexpected projection subjects or order")
    forM (zip keys rows) $ \(key,(subject,raw)) -> do
      encoded <- ExceptT (Right <$> Dhall.encodeValue (contractShape result) raw)
      case encoded of
        Left issues -> protocolFailure selected (Text.unpack subject ++ ": invalid projected value: " ++ show issues)
        Right _ -> pure (key,CheckedValue (contractId result) raw)
  ExecuteQuery caller source (QueryDescriptor name _ expectedInput expectedResult) (CheckedValue identity arguments) -> runExceptT $ do
    let (schema,_,queries) = readBindings source
    PreparedQuery (QueryDescriptor _ _ input result) selected entry <- case
      [q | q@(PreparedQuery (QueryDescriptor n _ _ _) _ _) <- queries, n == name] of
        [d] -> pure d
        _ -> throwE [errorDiagnostic "query.unknown" ("No query named " ++ name)]
    unless (contractId input == contractId expectedInput && contractId result == contractId expectedResult)
      (throwE [errorDiagnostic "query.contract" (name ++ ": query contracts changed; discover the query again")])
    unless (identity == contractId input)
      (throwE [errorDiagnostic "query.arguments" (name ++ ": arguments belong to a different contract")])
    _ <- ExceptT (Dhall.encodeValue (contractShape input) arguments)
    value <- readSnapshot source
    output <- ExceptT (Right <$> executeEntryWith (G.WithCaller caller) entry (toJSON (G.QueryInvocation value arguments)))
    (valueResult, trace) <- either (protocolFailure selected) pure (decodeAssertionReply schema output)
    checkedResult <- ExceptT (Right <$> Dhall.encodeValue (contractShape result) valueResult)
    case checkedResult of
      Left diagnostics -> protocolFailure selected ("Query result violates its contract: " ++ show diagnostics)
      Right _ -> pure (QueryResult (CheckedValue (contractId result) valueResult) trace)

readBindings :: ReadInput -> (CheckedVocabulary,CompiledEntry,[PreparedQuery])
readBindings (Complete (PreparedRoot (Root schema _ _ _) _ entry queries _ _ _)) = (schema,entry,queries)
readBindings (Restricted schema _ entry queries) = (schema,entry,queries)

readSnapshot :: RootStore :> es => ReadInput -> ExceptT [Diagnostic] (Eff es) Value
readSnapshot (Complete (PreparedRoot root _ _ _ _ _ _)) = do
  CheckedValue _ value <- ExceptT (loadRootValueForChecking root)
  pure value
readSnapshot (Restricted _ selected _ _) = checked "mandate.snapshot" (snapshotValue selected)

checked :: String -> Either String a -> ExceptT [Diagnostic] (Eff es) a
checked code = either (throwE . pure . errorDiagnostic code) pure

protocolFailure :: Failure :> es => String -> String -> ExceptT [Diagnostic] (Eff es) a
protocolFailure selected message = ExceptT (raiseFailure
  (RuntimeUnavailable (ProcessDiagnostic ReadOutput (selected ++ ": " ++ message))))

-- Coverage was already checked independently. A failed result batch must
-- leave its missing pairs available to the caller.
projectionAttempt :: Failure :> es => Eff es (Either [Diagnostic] a) -> Eff es (Either [Diagnostic] a)
projectionAttempt action = catchError action (\_ failure -> pure (Left [operationalDiagnostic failure]))
