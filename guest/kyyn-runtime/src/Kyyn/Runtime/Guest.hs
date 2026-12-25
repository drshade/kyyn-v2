{-# LANGUAGE AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications, OverloadedStrings, OverloadedRecordDot #-}
module Kyyn.Runtime.Guest (Entry, liveConnectorEntry, liveQueryEntry, eventConnectorEntry, eventPollEntry, eventDispatchEntry, targetEvolutionEntry, recipeStateEntry, recipeEntry, interactiveEntry, sourceConnectorEntry, sinkConnectorEntry, toolEntry, configurationEntry, loginEntry, sinkEntry, sinkDefaultsEntry, acquisitionEntry, capturedReadEntry, rootEntry, compiledRoot, withProjections, mandateEntry, projectionEntry, projectedValidationEntry, validationEntry, queryEntry, describeEntry, checkEntries, runGuest) where

import Control.Monad (unless)
import Kyyn.Mandate (Caller, Policy)
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Types.Mandate as M
import qualified Kyyn.AssertionQuery as AQ
import Kyyn.Types.Assertion.Snapshot (snapshotValue)
import Kyyn.Types.Wire (decodeWire)
import Kyyn.Evolution (RecipeDefinition)
import qualified Data.Aeson as Json
import qualified Data.Aeson.Types as Json
import qualified Data.ByteString as Bytes
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import Agentic.Aeson (fromAeson)
import Kyyn.Contract
import Kyyn.Types.Guest
import Kyyn.Types.SchemaMetadata
import Kyyn.Types.Diagnostic (ValidationReport)
import qualified Kyyn.Runtime.AssertionQuery as Q
import qualified Kyyn.Types.Projection as P
import Kyyn.Runtime.AssertionQuery (Root, Query, CompiledRoot, compiledRoot, validateRoot, executeQuery)
import Kyyn.Runtime.Contract (runtimeCodec)
import Kyyn.Plugin (CapturedRead)
import Kyyn.Types.Plugin (EvidenceSnapshot(..), FetchError)
import Kyyn.Runtime.Plugin (executeCapturedReadAction)
import Kyyn.Runtime.AssertionEvolution (targetEvolutionEntry)
import Kyyn.Runtime.InteractiveEntry (interactiveEntry)
import Kyyn.Runtime.RecipeEntry (recipeEntry)
import Kyyn.Runtime.ToolEntry (toolEntry)
import Kyyn.Runtime.EventEntry
import Kyyn.Types.Plugin (RepeatSafety, Seconds)
import Kyyn.Runtime.PluginEntry (liveQueryEntry, configurationEntry, loginEntry, sinkEntry, sinkDefaultsEntry)
import Kyyn.Runtime.AcquisitionEntry (acquisitionEntry)
import Kyyn.Runtime.Entry (Entry(..), Adapter(..), CapturedAdapter(..), entryActions, entryDescriptor, pureEntry, writeReply)
import Kyyn.Runtime.Transport

data ProjectionAdapter = ProjectionAdapter (Text,Text,P.ProjectionDescription,Description)
  (Root -> [Text] -> IO Json.Value)

projectionEntry :: forall a. Contract a => Text -> Text -> Q.EntityProjection a -> Either ProjectionError ProjectionAdapter
projectionEntry name binding value = case Q.describe value of
  Left message -> Left (ProjectionError [] (name <> " (" <> binding <> "): " <> message))
  Right result -> case compileContract (contract @a) of
    Left (ProjectionError path message) -> Left (ProjectionError path (name <> " (" <> binding <> "): " <> message))
    Right compiled -> Right (ProjectionAdapter (name,binding,result,compiled.description)
      (Q.executeProjection (runtimeCodec compiled.codec) value))

withProjections :: [Either ProjectionError ProjectionAdapter] -> CompiledRoot -> CompiledRoot
withProjections entries selected = do
  (DescribedRoot v sources _,handles) <- selected
  ps <- sequence entries
  pure (DescribedRoot v sources [p | ProjectionAdapter p _ <- ps],handles)

projectedValidationEntry :: [Either ProjectionError ProjectionAdapter] -> CompiledRoot
  -> (Root -> ValidationReport) -> Either ProjectionError Entry
projectedValidationEntry entries selected validate = do
  let described = withProjections entries selected
  entry <- validationEntry described validate
  (DescribedRoot v _ _,handles) <- described
  adapters <- sequence entries
  let invoke run raw keys = do
        root <- either fail pure (Q.snapshot v handles raw)
        run root keys
  pure (ProjectedEntry entry [(name,invoke run) | ProjectionAdapter (name,_,_,_) run <- adapters])

rootEntry :: Text -> CompiledRoot -> Either ProjectionError Entry
rootEntry name selected = do
  (description,_) <- selected
  pure (DescriptionEntry (RootEntry name description))

validationEntry :: CompiledRoot -> (Root -> ValidationReport) -> Either ProjectionError Entry
validationEntry selected validate = do
  (description@(DescribedRoot v _ _),handles) <- selected
  pure (pureEntry (ValidatorEntry "validate" description) (validateRoot v handles validate))

mandateEntry :: Text -> CompiledRoot -> Policy -> Either ProjectionError Entry
mandateEntry binding selected policy = do
  (description@(DescribedRoot v _ _),handles) <- selected
  let resolve who raw = do
        root@(AQ.Root _ facts) <- Q.snapshot v handles raw
        pure (M.resolve (M.As who) M.fullAccess (Just (\request -> policy request root)), facts)
      triples = traverse (either (Left . Text.unpack) Right . K.parseTriple)
      step (old,new) = K.Changes <$> triples old <*> triples new
  pure $ pureEntry (MandateEntry mandateEntryName binding description) $ \argument ->
    case Json.parseEither Json.parseJSON argument of
      Right (MandateRead who raw) -> do
        (grant,facts) <- resolve who raw
        let flags = [Text.pack (show flag) | flag <- [minBound..maxBound], M.structure grant flag]
        visible <- either (Left . show) Right (M.visible grant facts)
        rows <- snapshotValue visible
        pure (Json.toJSON (MandateReply rows flags (M.manageMandates grant)
          (M.createEvolutions grant) (M.acceptEvolutions grant)))
      Left _ | Right (MandateTools who raw names) <- Json.parseEither Json.parseJSON argument -> do
        (grant,_) <- resolve who raw
        allowed <- either (Left . show) Right (traverse (M.permits (M.invokeTools grant)) names)
        pure (Json.toJSON (zip names allowed))
      Left _ -> do
        request@(MandateCheck name raw purpose steps) <- Json.parseEither Json.parseJSON argument
        who <- either (Left . Text.unpack) Right (M.principal name)
        (grant,_) <- resolve who raw
        changes <- traverse step steps
        -- Even a no-op must pass the independent create or accept flag.
        checks <- either (Left . show) Right (traverse (M.permitsChanges grant purpose)
          (K.Changes [] [] : changes))
        pure (Json.toJSON (MandateVerdict request (and checks)))

queryEntry :: forall args result. (Contract args, Contract result)
  => Text -> CompiledRoot -> (SchemaMetadata,[Text]) -> (SchemaMetadata,[Text])
  -> (Caller -> args -> Query result) -> Either ProjectionError Entry
queryEntry name compiled (argumentMetadata,argumentSources) (resultMetadata,resultSources) selected = do
  (root@(DescribedRoot v _ _),handles) <- compiled
  arguments <- compileContract (contract @args)
  result <- compileContract (contract @result)
  let description = QueryEntry name (QueryContracts root
        (describeContract arguments.description argumentMetadata argumentSources)
        (describeContract result.description resultMetadata resultSources))
      run caller value = do
        QueryInvocation rootValue argumentsValue <- Json.parseEither Json.parseJSON value
        executeQuery v handles (runtimeCodec arguments.codec) (runtimeCodec result.codec) (selected caller) rootValue argumentsValue
  pure $ CallerEntry description $ \caller transport value ->
    either fail (writeReply transport) (run caller value)

capturedReadEntry :: forall args payload result. (Contract args, Contract payload, Contract result)
  => Text -> CapturedMethodIdentity -> [Text]
  -> (args -> EvidenceSnapshot payload -> CapturedRead payload (Either FetchError result))
  -> Either ProjectionError CapturedAdapter
capturedReadEntry name method sources selected = do
  arguments <- compileContract (contract @args)
  payload <- compileContract (contract @payload)
  result <- compileContract (contract @result)
  let describe compiled = describeContract compiled (SchemaMetadata [] []) sources
      description = Invocation name (CapturedContracts
        (describe arguments.description) (describe payload.description) (describe result.description))
      run transport value = do
        CapturedInvocation input snapshot <- either fail pure (Json.parseEither Json.parseJSON value)
        decoded <- either (fail . Text.unpack) pure (arguments.codec.decode (fromAeson input))
        executeCapturedReadAction transport (runtimeCodec payload.codec) (runtimeCodec result.codec)
          (selected decoded (EvidenceSnapshot snapshot))
  pure (CapturedAdapter method.methodName method.methodDescription (Adapter description run))

describeEntry :: forall value. Contract value => Text -> SchemaMetadata -> [Text] -> Either ProjectionError Entry
describeEntry name metadata sources = do
  compiled <- compileContract (contract @value)
  pure (pureEntry (ContractEntry name (describeContract compiled.description metadata sources))
    (const (Left "This entry describes a contract and cannot be invoked")))

sourceConnectorEntry :: ConnectorIdentity
  -> Either ProjectionError (Adapter DescribedContract)
  -> Either ProjectionError (Adapter (AcquisitionContracts DescribedContract))
  -> Maybe (Either ProjectionError (Adapter DescribedContract))
  -> [Either ProjectionError CapturedAdapter] -> Either ProjectionError Entry
sourceConnectorEntry ident configuration acquisition authentication captured = do
  Adapter config runConfiguration <- configuration
  Adapter acquisitionDescription fetch <- acquisition
  authenticationAdapter <- traverse id authentication
  capturedAdapters <- sequence captured
  let description = SourceEntries config acquisitionDescription (fmap (\(Adapter invocation _) -> invocation) authenticationAdapter)
        [CapturedEntry name documentation invocation | CapturedAdapter name documentation (Adapter invocation _) <- capturedAdapters]
      actions = [(config.invocationName,runConfiguration),(acquisitionDescription.invocationName,fetch)] ++
        [(invocation.invocationName,run) | Just (Adapter invocation run) <- [authenticationAdapter]] ++
        [(invocation.invocationName,run) | CapturedAdapter _ _ (Adapter invocation run) <- capturedAdapters]
  pure (ConnectorGroup (ConnectorEntry ident description) actions)

sinkConnectorEntry :: ConnectorIdentity
  -> Either ProjectionError (Adapter DescribedContract)
  -> Either ProjectionError (Adapter (SinkContracts DescribedContract))
  -> Either ProjectionError (Adapter DescribedContract) -> Either ProjectionError Entry
sinkConnectorEntry ident configuration publication options = do
  Adapter config runConfiguration <- configuration
  Adapter publicationDescription run <- publication
  Adapter defaultsDescription getDefaults <- options
  pure (ConnectorGroup (ConnectorEntry ident (SinkEntries config publicationDescription defaultsDescription))
    [(config.invocationName,runConfiguration),(publicationDescription.invocationName,run),(defaultsDescription.invocationName,getDefaults)])

liveConnectorEntry :: ConnectorIdentity
  -> Either ProjectionError (Adapter DescribedContract)
  -> Maybe (Either ProjectionError (Adapter DescribedContract))
  -> [(Text,Text,Either ProjectionError (Adapter (LiveQueryContracts DescribedContract)))]
  -> Either ProjectionError Entry
liveConnectorEntry ident configuration authentication queries = do
  Adapter config runConfiguration <- configuration
  auth <- traverse id authentication
  selected <- traverse (\(name,description,query) -> do
    Adapter invocation run <- query
    pure (LiveQueryEntry name description invocation,(invocation.invocationName,run))) queries
  let actions = (config.invocationName,runConfiguration) :
        [(entry.invocationName,run) | Just (Adapter entry run) <- [auth]] ++ map snd selected
  pure (ConnectorGroup (ConnectorEntry ident (LiveEntries config
    (fmap (\(Adapter entry _) -> entry) auth) (map fst selected))) actions)

eventConnectorEntry :: ConnectorIdentity
  -> Either ProjectionError (Adapter DescribedContract)
  -> Maybe (Either ProjectionError (Adapter DescribedContract))
  -> [(Text,Text,Seconds,Either ProjectionError (Adapter (EventContracts DescribedContract)),
       Maybe (Either ProjectionError (Adapter (DispatchContracts DescribedContract)),RepeatSafety))]
  -> Either ProjectionError Entry
eventConnectorEntry ident configuration authentication events = do
  Adapter config runConfiguration <- configuration
  auth <- traverse id authentication
  selected <- traverse (\(name,description,interval,poll,dispatch) -> do
    Adapter pollDescription runPoll <- poll
    dispatched <- traverse (\(entry,safety) -> do
      Adapter entryDescription runDispatch <- entry
      pure (entryDescription,safety,runDispatch)) dispatch
    pure (EventEntry name description interval pollDescription
      (fmap (\(entry,safety,_) -> (entry,safety)) dispatched),
      (pollDescription.invocationName,runPoll) : [(entry.invocationName,run) | Just (entry,_,run) <- [dispatched]])) events
  let actions = (config.invocationName,runConfiguration) :
        [(entry.invocationName,run) | Just (Adapter entry run) <- [auth]] ++ concatMap snd selected
  pure (ConnectorGroup (ConnectorEntry ident (EventEntries config
    (fmap (\(Adapter entry _) -> entry) auth) (map fst selected))) actions)

buildEntries :: [Either ProjectionError Entry] -> IO [Entry]
buildEntries selected = do
  built <- either (fail . show) pure (sequence selected)
  let descriptions = map entryDescriptor built
      names = concatMap entryNames descriptions
  unless (length names == length (nub names)) (fail "Duplicate guest entry names")
  pure built

-- The build helper forces the same contracts before publishing its executable.
checkEntries :: [Either ProjectionError Entry] -> IO ()
checkEntries selected = buildEntries selected >> pure ()

runGuest :: [ModuleDescription] -> [Either ProjectionError Entry] -> IO ()
runGuest exports selected = do
  built <- buildEntries selected
  let descriptions = map entryDescriptor built
  withTransport $ \transport -> do
    (metadata,body) <- readFrame transport
    unless (Bytes.null body) (fail "Unexpected invocation body")
    request <- either fail pure (decodeWire metadata)
    case request of
      Describe -> writeReply transport (Json.toJSON (GuestDescription descriptions exports))
      Project name raw keys -> case [run | ProjectedEntry _ ps <- built,(n,run) <- ps,n == name] of
        [run] -> run raw keys >>= writeReply transport
        _ -> fail "Unknown or ambiguous projection"
      Invoke name context argument -> case [run | (selectedName,run) <- concatMap entryActions built, selectedName == name] of
        [run] -> run context transport argument
        _ -> fail "Unknown guest entry"

recipeStateEntry :: forall state. Contract state => Text -> [Text] -> RecipeDefinition state -> Either ProjectionError Entry
recipeStateEntry name sources _ = describeEntry @state name (SchemaMetadata [] []) sources
