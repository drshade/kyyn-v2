{-# LANGUAGE DeriveFunctor, DeriveFoldable, DeriveTraversable, OverloadedStrings #-}
module Kyyn.Types.Guest
  ( LiveQueryEntry(..), LiveQueryContracts(..), EventEntry(..), EventContracts(..), DispatchContracts(..), InteractiveInvocation(..), InteractiveContracts(..), EvolutionContracts(..), RecipeInvocation(..), DescriptionFormat(..), RecipeContracts(..), QueryInvocation(..), Invocation(..), ConnectorEntries(..), CapturedEntry(..), entryNames, mapRoot, SinkDefaultsInvocation(..)
  , LoginInvocation(..), SinkInvocation(..), SinkContracts(..)
  , AcquisitionInvocation(..), AcquisitionContext(..), ConnectorIdentity(..), AcquisitionContracts(..)
  , GuestRequest(..), InvocationContext(..), CapturedInvocation(..), GuestDescription(..), DescribedContract(..), DescribedRoot(..), EntryDescription, GuestEntry(..)
  , QueryContracts(..), ToolContracts(..), CapturedContracts(..), CapturedMethodIdentity(..), ModuleDescription(..), ExportDescription(..), ExportKind(..)
  , MandateTools(..), MandateRead(..), MandateReply(..), MandateCheck(..), MandateVerdict(..), mandateEntryName, describeContract
  ) where

import Kyyn.Types.Caller (Caller)
import Data.Aeson (ToJSON(..), FromJSON(..), Value(..), object, (.=), (.:), withObject, withText)
import Data.Text (Text)
import Kyyn.Types.Mandate (Principal, Purpose(..), principalKey)
import qualified Kyyn.Types.Mandate as M
import qualified Data.Text as T
import Kyyn.Types.Plugin (RepeatSafety, Seconds)
import Kyyn.Types.Contract
import Kyyn.Types.Json (exactObject, optionalValue, parseOptionalValue)
import Kyyn.Types.Projection (ProjectionDescription)
import Kyyn.Types.Vocabulary (Vocabulary)
import Kyyn.Types.SchemaMetadata

-- One request codec is used by the host and the executable it describes.
data GuestRequest = Describe | Invoke Text InvocationContext Value | Project Text Value [Text] deriving (Eq, Show)
data DescriptionFormat = Tree | Dot | Mermaid deriving (Eq, Show)
data RecipeInvocation = RunRecipe Value Value Value | RenderRecipe DescriptionFormat | CaptureRecipeGraph deriving (Eq, Show)
data InteractiveInvocation
  = ResumeFlow Text Text Value | FulfilFlow Text Text Value Value
  | ValidateFlowInput Value | RenderFlow DescriptionFormat | CaptureFlowGraph
  deriving (Eq, Show)
instance ToJSON InteractiveInvocation where
  toJSON (ResumeFlow namespace revision input) = object ["operation" .= String "resume",
    "namespace" .= namespace,"revision" .= revision,"input" .= input]
  toJSON (FulfilFlow namespace revision pending reply) = object ["operation" .= String "fulfil",
    "namespace" .= namespace,"revision" .= revision,"pending" .= pending,"reply" .= reply]
  toJSON (ValidateFlowInput input) = object ["operation" .= String "validate-input","input" .= input]
  toJSON (RenderFlow format) = object ["operation" .= String "render","format" .= format]
  toJSON CaptureFlowGraph = object ["operation" .= String "graph"]
instance FromJSON InteractiveInvocation where
  parseJSON value = withObject "interactive invocation" (\fields -> do
    operation <- fields .: "operation"
    case operation :: Text of
      "validate-input" -> exactObject "flow input validation" ["operation","input"] (\request -> ValidateFlowInput <$> request .: "input") value
      "resume" -> exactObject "flow resume" ["operation","namespace","revision","input"]
        (\request -> ResumeFlow <$> request .: "namespace" <*> request .: "revision" <*> request .: "input") value
      "fulfil" -> exactObject "flow fulfil" ["operation","namespace","revision","pending","reply"]
        (\request -> FulfilFlow <$> request .: "namespace" <*> request .: "revision" <*> request .: "pending" <*> request .: "reply") value
      "render" -> exactObject "flow render" ["operation","format"] (\request -> RenderFlow <$> request .: "format") value
      "graph" -> exactObject "flow graph" ["operation"] (const (pure CaptureFlowGraph)) value
      _ -> fail "Unknown interactive operation") value
instance ToJSON DescriptionFormat where
  toJSON format = String (case format of Tree -> "tree"; Dot -> "dot"; Mermaid -> "mermaid")
instance FromJSON DescriptionFormat where
  parseJSON = withText "recipe description format" $ \format -> case format of
    "tree" -> pure Tree
    "dot" -> pure Dot
    "mermaid" -> pure Mermaid
    _ -> fail "Unknown recipe description format"
instance ToJSON RecipeInvocation where
  toJSON (RunRecipe root input state) = object ["operation" .= String "run","root" .= root,"input" .= input,"state" .= state]
  toJSON CaptureRecipeGraph = object ["operation" .= String "graph"]
  toJSON (RenderRecipe format) = object ["operation" .= String "render","format" .= format]
instance FromJSON RecipeInvocation where
  parseJSON value = withObject "recipe invocation" (\fields -> do
    operation <- fields .: "operation"
    case operation :: Text of
      "run" -> exactObject "recipe run" ["operation","root","input","state"]
        (\request -> RunRecipe <$> request .: "root" <*> request .: "input" <*> request .: "state") value
      "graph" -> exactObject "recipe graph" ["operation"] (const (pure CaptureRecipeGraph)) value
      "render" -> exactObject "recipe render" ["operation","format"]
        (\request -> RenderRecipe <$> request .: "format") value
      _ -> fail "Unknown recipe operation") value

-- A policy receives a checked snapshot and a direct principal. Operator
-- bypass and anonymous denial are host decisions, never wire choices.
mandateEntryName :: Text
mandateEntryName = "$mandates"

-- The host selects the finite candidate set. A policy cannot add names.
data MandateTools = MandateTools Principal Value [Text] deriving (Eq, Show)
instance ToJSON MandateTools where
  toJSON (MandateTools who root names) =
    object ["principal" .= principalKey who, "root" .= root, "tools" .= names]
instance FromJSON MandateTools where
  parseJSON = exactObject "mandate tools" ["principal","root","tools"] $ \fields -> do
    who <- fields .: "principal" >>= either (fail . T.unpack) pure . M.principal
    MandateTools who <$> fields .: "root" <*> fields .: "tools"

data MandateRead = MandateRead Principal Value deriving (Eq, Show)
instance ToJSON MandateRead where
  toJSON (MandateRead who root) = object ["principal" .= principalKey who, "root" .= root]
instance FromJSON MandateRead where
  parseJSON = exactObject "mandate read" ["principal","root"] $ \fields -> do
    who <- fields .: "principal" >>= either (fail . T.unpack) pure . M.principal
    MandateRead who <$> fields .: "root"

-- Preserve action order and repeated requests. Additions may be in a
-- different vocabulary, so only the accepted root uses the root codec.
data MandateCheck = MandateCheck Text Value Purpose [([Value],[Value])] deriving (Eq, Show)
instance ToJSON MandateCheck where
  toJSON (MandateCheck principal root purpose steps) = object
    ["principal" .= principal, "root" .= root, "purpose" .= show purpose, "steps" .= steps]
instance FromJSON MandateCheck where
  parseJSON = exactObject "mandate check" ["principal","root","purpose","steps"] $ \fields -> do
    purpose <- fields .: "purpose" >>= withText "purpose" (\caseName -> case caseName of
      "Submit" -> pure Submit
      "Review" -> pure Review
      "Accept" -> pure Accept
      _ -> fail "Unknown mandate purpose")
    MandateCheck <$> fields .: "principal" <*> fields .: "root" <*> pure purpose <*> fields .: "steps"

-- One decision for the entire batch, bound to the exact invocation.
data MandateVerdict = MandateVerdict MandateCheck Bool deriving (Eq, Show)
instance ToJSON MandateVerdict where
  toJSON (MandateVerdict request allowed) = object ["check" .= request,"allowed" .= allowed]
instance FromJSON MandateVerdict where
  parseJSON = exactObject "mandate verdict" ["check","allowed"] $ \fields ->
    MandateVerdict <$> fields .: "check" <*> fields .: "allowed"

data MandateReply = MandateReply
  { visibleAssertions :: Value, allowedStructure :: [Text]
  , mayManage :: Bool, mayCreate :: Bool, mayAccept :: Bool } deriving (Eq, Show)
instance ToJSON MandateReply where
  toJSON (MandateReply rows flags manage create accept) = object
    ["assertions" .= rows, "structure" .= flags, "manageMandates" .= manage,
     "createEvolutions" .= create, "acceptEvolutions" .= accept]
instance FromJSON MandateReply where
  parseJSON = exactObject "mandate reply"
    ["assertions","structure","manageMandates","createEvolutions","acceptEvolutions"] $ \fields ->
    MandateReply <$> fields .: "assertions" <*> fields .: "structure" <*> fields .: "manageMandates"
      <*> fields .: "createEvolutions" <*> fields .: "acceptEvolutions"

data InvocationContext = NoCaller | WithCaller Caller deriving (Eq, Show)
instance ToJSON InvocationContext where
  toJSON NoCaller = object ["tag" .= String "NoCaller"]
  toJSON (WithCaller caller) = object ["tag" .= String "WithCaller","value" .= caller]
instance FromJSON InvocationContext where
  parseJSON value = withObject "invocation context" (\fields -> do
    tag <- fields .: "tag"
    case (tag :: Text) of
      "NoCaller" -> exactObject "NoCaller" ["tag"] (const (pure NoCaller)) value
      "WithCaller" -> exactObject "WithCaller" ["tag","value"] (\o -> WithCaller <$> o .: "value") value
      _ -> fail "Unknown invocation context") value

data QueryInvocation = QueryInvocation Value Value deriving (Eq, Show)
instance ToJSON QueryInvocation where
  toJSON (QueryInvocation root arguments) = object ["root" .= root,"arguments" .= arguments]
instance FromJSON QueryInvocation where
  parseJSON = exactObject "query invocation" ["root","arguments"] $ \fields ->
    QueryInvocation <$> fields .: "root" <*> fields .: "arguments"

data CapturedInvocation = CapturedInvocation
  { capturedArguments :: Value, capturedSnapshot :: Text } deriving (Eq, Show)

instance ToJSON GuestRequest where
  toJSON Describe = object ["operation" .= String "describe"]
  toJSON (Project name root subjects) = object
    ["operation" .= String "project","name" .= name,"root" .= root,"subjects" .= subjects]
  toJSON (Invoke entry context argument) = object
    ["operation" .= String "invoke","entry" .= entry,"context" .= context,"argument" .= argument]
instance FromJSON GuestRequest where
  parseJSON value = withObject "guest request" (\fields -> do
    operation <- fields .: "operation"
    case operation :: Text of
      "describe" -> exactObject "describe request" ["operation"] (const (pure Describe)) value
      "project" -> exactObject "projection request" ["operation","name","root","subjects"]
        (\request -> Project <$> request .: "name" <*> request .: "root" <*> request .: "subjects") value
      "invoke" -> exactObject "invoke request" ["operation","entry","context","argument"]
        (\request -> Invoke <$> request .: "entry" <*> request .: "context" <*> request .: "argument") value
      _ -> fail "Unknown guest operation") value

instance ToJSON CapturedInvocation where
  toJSON (CapturedInvocation arguments snapshot) = object ["arguments" .= arguments,"snapshot" .= snapshot]
instance FromJSON CapturedInvocation where
  parseJSON = exactObject "captured invocation" ["arguments","snapshot"] $ \fields ->
    CapturedInvocation <$> fields .: "arguments" <*> fields .: "snapshot"

data ConnectorIdentity = ConnectorIdentity
  { connectorPlugin :: Text, connectorType :: Text } deriving (Eq, Show)

data AcquisitionContext = AcquisitionContext
  { acquisitionStartedAt :: Text, acquisitionPriorPosition :: Maybe Value } deriving (Eq, Show)

data AcquisitionInvocation = AcquisitionInvocation
  { acquisitionConfig :: Value, acquisitionOptions :: Maybe Value
  , acquisitionContext :: Maybe AcquisitionContext, acquisitionSnapshot :: Text
  , acquisitionConcurrency :: Int } deriving (Eq, Show)

instance ToJSON ConnectorIdentity where
  toJSON (ConnectorIdentity plugin connector) = object ["plugin" .= plugin,"connector" .= connector]
instance FromJSON ConnectorIdentity where
  parseJSON = exactObject "connector identity" ["plugin","connector"] $ \fields ->
    ConnectorIdentity <$> fields .: "plugin" <*> fields .: "connector"
instance ToJSON AcquisitionContext where
  toJSON (AcquisitionContext startedAt prior) = object
    ["startedAt" .= startedAt,"priorPosition" .= optionalValue prior]
instance FromJSON AcquisitionContext where
  parseJSON = exactObject "acquisition context" ["startedAt","priorPosition"] $ \fields ->
    AcquisitionContext <$> fields .: "startedAt" <*> (fields .: "priorPosition" >>= parseOptionalValue)
instance ToJSON AcquisitionInvocation where
  toJSON (AcquisitionInvocation config options context snapshot width) = object
    ["config" .= config,"options" .= optionalValue options,"context" .= optionalValue context,
     "snapshot" .= snapshot,"concurrency" .= show width]
instance FromJSON AcquisitionInvocation where
  parseJSON = exactObject "acquisition invocation" ["config","options","context","snapshot","concurrency"] $ \fields -> do
    width <- fields .: "concurrency"
    selected <- maybe (fail "Host concurrency must be an integer string from 1 to 8") pure
      (lookup width [(show n,n) | n <- [1..8]])
    AcquisitionInvocation <$> fields .: "config" <*> (fields .: "options" >>= parseOptionalValue)
      <*> (fields .: "context" >>= parseOptionalValue) <*> fields .: "snapshot" <*> pure selected

-- State and report always occur together; optional fetch options are independent.
data AcquisitionContracts contract
  = StatelessContracts contract (Maybe contract) contract
  | StatefulContracts contract (Maybe contract) contract contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)

instance ToJSON contract => ToJSON (AcquisitionContracts contract) where
  toJSON (StatelessContracts config options payload) = object
    ["kind" .= String "stateless","config" .= config,"options" .= optionalValue options,"payload" .= payload]
  toJSON (StatefulContracts config options payload position report) = object
    ["kind" .= String "stateful","config" .= config,"options" .= optionalValue options,"payload" .= payload,
     "position" .= position,"report" .= report]
instance FromJSON contract => FromJSON (AcquisitionContracts contract) where
  parseJSON value = withObject "acquisition contracts" (\fields -> do
    kind <- fields .: "kind"
    case kind :: Text of
      "stateless" -> exactObject "stateless contracts" ["kind","config","options","payload"]
        (\entry -> StatelessContracts <$> entry .: "config" <*> (entry .: "options" >>= parseOptionalValue)
          <*> entry .: "payload") value
      "stateful" -> exactObject "stateful contracts" ["kind","config","options","payload","position","report"]
        (\entry -> StatefulContracts <$> entry .: "config" <*> (entry .: "options" >>= parseOptionalValue)
          <*> entry .: "payload" <*> entry .: "position" <*> entry .: "report") value
      _ -> fail "Unknown acquisition shape") value

newtype LoginInvocation = LoginInvocation Value deriving (Eq, Show)
data SinkInvocation = SinkInvocation Value Value Value deriving (Eq, Show)

instance ToJSON LoginInvocation where
  toJSON (LoginInvocation config) = object ["config" .= config]
instance FromJSON LoginInvocation where
  parseJSON = exactObject "login invocation" ["config"] $ \fields -> LoginInvocation <$> fields .: "config"
instance ToJSON SinkInvocation where
  toJSON (SinkInvocation config options input) = object ["config" .= config,"options" .= options,"input" .= input]
instance FromJSON SinkInvocation where
  parseJSON = exactObject "sink invocation" ["config","options","input"] $ \fields ->
    SinkInvocation <$> fields .: "config" <*> fields .: "options" <*> fields .: "input"

data SinkContracts contract = SinkContracts contract contract contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
instance ToJSON contract => ToJSON (SinkContracts contract) where
  toJSON (SinkContracts config options input result) = object
    ["config" .= config,"options" .= options,"input" .= input,"result" .= result]
instance FromJSON contract => FromJSON (SinkContracts contract) where
  parseJSON = exactObject "sink contracts" ["config","options","input","result"] $ \fields ->
    SinkContracts <$> fields .: "config" <*> fields .: "options" <*> fields .: "input" <*> fields .: "result"

data DescribedContract = DescribedContract
  { structure :: Description, metadata :: SchemaMetadata
  , loadedSources :: [Text]
  } deriving (Eq, Show)

-- The same closed entry shape carries descriptions on the wire and checked
-- contracts in the host. No optional or string-indexed bag of contracts exists.
data GuestEntry root contract
  = RootEntry { entryName :: Text, describedRoot :: root }
  | MandateEntry { entryName :: Text, policyBinding :: Text, policyRoot :: root }
  | ValidatorEntry { entryName :: Text, validatorContract :: root }
  | EvolutionEntry { entryName :: Text, evolutionContracts :: EvolutionContracts root }
  | InteractiveEntry { entryName :: Text, interactiveName :: Text, interactiveContracts :: InteractiveContracts contract }
  | RecipeEntry { entryName :: Text, recipeName :: Text, recipeContracts :: RecipeContracts root contract }
  | ToolEntry { entryName :: Text, toolName :: Text, toolDescription :: Text, toolContracts :: ToolContracts contract }
  | QueryEntry { entryName :: Text, queryContracts :: QueryContracts root contract }
  | ConnectorEntry { connectorIdentity :: ConnectorIdentity, connectorEntries :: ConnectorEntries contract }
  | ContractEntry { entryName :: Text, describedContract :: contract }
  deriving (Eq, Show, Functor, Foldable, Traversable)

-- A connector is complete by construction. Named invocations carry their own
-- contracts; no host workflow joins independent roles by connector strings.
data Invocation contract = Invocation { invocationName :: Text, invocationContract :: contract }
  deriving (Eq, Show, Functor, Foldable, Traversable)
data CapturedEntry contract = CapturedEntry
  { capturedName :: Text, capturedDescription :: Text, capturedInvocation :: Invocation (CapturedContracts contract) }
  deriving (Eq, Show, Functor, Foldable, Traversable)
data LiveQueryContracts contract = LiveQueryContracts contract contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
data LiveQueryEntry contract = LiveQueryEntry
  { liveQueryName :: Text, liveQueryDescription :: Text
  , liveQueryInvocation :: Invocation (LiveQueryContracts contract) }
  deriving (Eq, Show, Functor, Foldable, Traversable)
instance ToJSON contract => ToJSON (LiveQueryContracts contract) where
  toJSON (LiveQueryContracts config input output) = object
    ["config" .= config,"input" .= input,"output" .= output]
instance FromJSON contract => FromJSON (LiveQueryContracts contract) where
  parseJSON = exactObject "live query contracts" ["config","input","output"] $ \fields ->
    LiveQueryContracts <$> fields .: "config" <*> fields .: "input" <*> fields .: "output"
instance ToJSON contract => ToJSON (LiveQueryEntry contract) where
  toJSON (LiveQueryEntry name description invocation) = object
    ["name" .= name,"description" .= description,"invocation" .= invocation]
instance FromJSON contract => FromJSON (LiveQueryEntry contract) where
  parseJSON = exactObject "live query entry" ["name","description","invocation"] $ \fields ->
    LiveQueryEntry <$> fields .: "name" <*> fields .: "description" <*> fields .: "invocation"
data EventContracts contract = EventContracts contract contract contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
data DispatchContracts contract = DispatchContracts contract contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
data EventEntry contract = EventEntry
  { eventName :: Text, eventDescription :: Text, minimumPollInterval :: Seconds
  , eventPoll :: Invocation (EventContracts contract)
  , eventDispatch :: Maybe (Invocation (DispatchContracts contract), RepeatSafety) }
  deriving (Eq, Show, Functor, Foldable, Traversable)
instance ToJSON contract => ToJSON (EventContracts contract) where
  toJSON (EventContracts config request cursor reply) = object
    ["config" .= config,"request" .= request,"cursor" .= cursor,"reply" .= reply]
instance FromJSON contract => FromJSON (EventContracts contract) where
  parseJSON = exactObject "event contracts" ["config","request","cursor","reply"] $ \fields ->
    EventContracts <$> fields .: "config" <*> fields .: "request" <*> fields .: "cursor" <*> fields .: "reply"
instance ToJSON contract => ToJSON (DispatchContracts contract) where
  toJSON (DispatchContracts config request cursor) = object
    ["config" .= config,"request" .= request,"cursor" .= cursor]
instance FromJSON contract => FromJSON (DispatchContracts contract) where
  parseJSON = exactObject "dispatch contracts" ["config","request","cursor"] $ \fields ->
    DispatchContracts <$> fields .: "config" <*> fields .: "request" <*> fields .: "cursor"
instance ToJSON contract => ToJSON (EventEntry contract) where
  toJSON (EventEntry name description interval poll dispatch) = object
    ["name" .= name,"description" .= description,"minimumPollInterval" .= interval,
     "poll" .= poll,"dispatch" .= optionalValue dispatch]
instance FromJSON contract => FromJSON (EventEntry contract) where
  parseJSON = exactObject "event entry" ["name","description","minimumPollInterval","poll","dispatch"] $ \fields ->
    EventEntry <$> fields .: "name" <*> fields .: "description" <*> fields .: "minimumPollInterval"
      <*> fields .: "poll" <*> (fields .: "dispatch" >>= parseOptionalValue)
data ConnectorEntries contract
  = SourceEntries
      { configure :: Invocation contract
      , acquire :: Invocation (AcquisitionContracts contract)
      , login :: Maybe (Invocation contract)
      , methods :: [CapturedEntry contract]
      }
  | SinkEntries
      { configure :: Invocation contract
      , publish :: Invocation (SinkContracts contract)
      , defaults :: Invocation contract
      }
  | LiveEntries
      { configure :: Invocation contract, login :: Maybe (Invocation contract), liveQueries :: [LiveQueryEntry contract] }
  | EventEntries
      { configure :: Invocation contract, login :: Maybe (Invocation contract), eventMethods :: [EventEntry contract] }
  deriving (Eq, Show, Functor, Foldable, Traversable)

mapRoot :: (r -> s) -> GuestEntry r c -> GuestEntry s c
mapRoot f entry = case entry of
  RootEntry n r -> RootEntry n (f r)
  MandateEntry n b r -> MandateEntry n b (f r)
  ValidatorEntry n r -> ValidatorEntry n (f r)
  EvolutionEntry n c -> EvolutionEntry n (fmap f c)
  RecipeEntry n ref (RecipeContracts r i s) -> RecipeEntry n ref (RecipeContracts (f r) i s)
  QueryEntry n (QueryContracts r i o) -> QueryEntry n (QueryContracts (f r) i o)
  InteractiveEntry n ref c -> InteractiveEntry n ref c
  ToolEntry n ref doc c -> ToolEntry n ref doc c
  ConnectorEntry ident c -> ConnectorEntry ident c
  ContractEntry n c -> ContractEntry n c

entryNames :: GuestEntry root contract -> [Text]
entryNames (RootEntry name _) = [name]
entryNames (ConnectorEntry _ (SourceEntries config acquisition authentication captured)) =
  [invocationName config,invocationName acquisition] ++ maybe [] (pure . invocationName) authentication ++
  map (invocationName . capturedInvocation) captured
entryNames (ConnectorEntry _ (SinkEntries config publication options)) =
  [invocationName config,invocationName publication,invocationName options]
entryNames (ConnectorEntry _ (EventEntries config authentication events)) =
  [invocationName config] ++ maybe [] (pure . invocationName) authentication ++
  concat [invocationName poll : maybe [] (pure . invocationName . fst) dispatch |
    EventEntry _ _ _ poll dispatch <- events]
entryNames (ConnectorEntry _ (LiveEntries config authentication queries)) =
  [invocationName config] ++ maybe [] (pure . invocationName) authentication ++
  map (invocationName . liveQueryInvocation) queries
entryNames (MandateEntry name _ _) = [name]
entryNames (ValidatorEntry name _) = [name]
entryNames (EvolutionEntry name _) = [name]
entryNames (InteractiveEntry name _ _) = [name]
entryNames (RecipeEntry name _ _) = [name]
entryNames (ToolEntry name _ _ _) = [name]
entryNames (QueryEntry name _) = [name]
entryNames (ContractEntry name _) = [name]

instance ToJSON contract => ToJSON (Invocation contract) where
  toJSON (Invocation name contract) = object ["entryName" .= name,"contract" .= contract]
instance FromJSON contract => FromJSON (Invocation contract) where
  parseJSON = exactObject "invocation" ["entryName","contract"] $ \fields ->
    Invocation <$> fields .: "entryName" <*> fields .: "contract"
instance ToJSON contract => ToJSON (CapturedEntry contract) where
  toJSON (CapturedEntry name description invocation) = object
    ["name" .= name,"description" .= description,"invocation" .= invocation]
instance FromJSON contract => FromJSON (CapturedEntry contract) where
  parseJSON = exactObject "captured method" ["name","description","invocation"] $ \fields ->
    CapturedEntry <$> fields .: "name" <*> fields .: "description" <*> fields .: "invocation"
instance ToJSON contract => ToJSON (ConnectorEntries contract) where
  toJSON (SourceEntries config acquisition authentication captured) = object
    ["kind" .= String "source","configure" .= config,"acquire" .= acquisition,
     "login" .= optionalValue authentication,"methods" .= captured]
  toJSON (SinkEntries config publication options) = object
    ["kind" .= String "sink","configure" .= config,"publish" .= publication,"defaults" .= options]
  toJSON (EventEntries config authentication events) = object
    ["kind" .= String "event","configure" .= config,"login" .= optionalValue authentication,"events" .= events]
  toJSON (LiveEntries config authentication queries) = object
    ["kind" .= String "live","configure" .= config,"login" .= optionalValue authentication,"queries" .= queries]
instance FromJSON contract => FromJSON (ConnectorEntries contract) where
  parseJSON value = withObject "connector entries" (\fields -> do
    kind <- fields .: "kind"
    case kind :: Text of
      "source" -> exactObject "source connector" ["kind","configure","acquire","login","methods"]
        (\entry -> SourceEntries <$> entry .: "configure" <*> entry .: "acquire"
          <*> (entry .: "login" >>= parseOptionalValue) <*> entry .: "methods") value
      "sink" -> exactObject "sink connector" ["kind","configure","publish","defaults"]
        (\entry -> SinkEntries <$> entry .: "configure" <*> entry .: "publish" <*> entry .: "defaults") value
      "live" -> exactObject "live connector" ["kind","configure","login","queries"]
        (\entry -> LiveEntries <$> entry .: "configure" <*> (entry .: "login" >>= parseOptionalValue) <*> entry .: "queries") value
      "event" -> exactObject "event connector" ["kind","configure","login","events"]
        (\entry -> EventEntries <$> entry .: "configure" <*> (entry .: "login" >>= parseOptionalValue) <*> entry .: "events") value
      _ -> fail "Unknown connector kind") value

-- Defaults take an explicit empty request, shared by both sides of the boundary.
data SinkDefaultsInvocation = SinkDefaultsInvocation deriving (Eq, Show)
instance ToJSON SinkDefaultsInvocation where
  toJSON SinkDefaultsInvocation = object []
instance FromJSON SinkDefaultsInvocation where
  parseJSON = exactObject "sink defaults invocation" [] (const (pure SinkDefaultsInvocation))

data QueryContracts root contract = QueryContracts
  { rootContract :: root, argumentContract :: contract, resultContract :: contract }
  deriving (Eq, Show, Functor, Foldable, Traversable)

newtype EvolutionContracts contract = TargetEvolutionContracts contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
instance ToJSON contract => ToJSON (EvolutionContracts contract) where
  toJSON (TargetEvolutionContracts target) = object ["kind" .= String "target","target" .= target]
instance FromJSON contract => FromJSON (EvolutionContracts contract) where
  parseJSON value = withObject "evolution contracts" (\fields -> do
    kind <- fields .: "kind"
    case kind :: Text of
      "target" -> exactObject "target evolution contract" ["kind","target"]
        (\entry -> TargetEvolutionContracts <$> entry .: "target") value
      _ -> fail "Unknown evolution kind") value

data InteractiveContracts contract = InteractiveContracts contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
instance ToJSON contract => ToJSON (InteractiveContracts contract) where
  toJSON (InteractiveContracts input output) = object ["input" .= input,"output" .= output]
instance FromJSON contract => FromJSON (InteractiveContracts contract) where
  parseJSON = exactObject "interactive contracts" ["input","output"] $ \fields ->
    InteractiveContracts <$> fields .: "input" <*> fields .: "output"

data RecipeContracts root contract = RecipeContracts root contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)
instance (ToJSON root, ToJSON contract) => ToJSON (RecipeContracts root contract) where
  toJSON (RecipeContracts root input state) = object ["root" .= root,"input" .= input,"state" .= state]
instance (FromJSON root, FromJSON contract) => FromJSON (RecipeContracts root contract) where
  parseJSON = exactObject "recipe contracts" ["root","input","state"] $ \fields ->
    RecipeContracts <$> fields .: "root" <*> fields .: "input" <*> fields .: "state"

data ToolContracts contract = ToolContracts contract contract
  deriving (Eq, Show, Functor, Foldable, Traversable)

data CapturedMethodIdentity = CapturedMethodIdentity
  { pluginName :: Text, connectorName :: Text, methodName :: Text, methodDescription :: Text }
  deriving (Eq, Show)

data CapturedContracts contract = CapturedContracts
  { inputContract :: contract, payloadContract :: contract, outputContract :: contract }
  deriving (Eq, Show, Functor, Foldable, Traversable)

instance ToJSON contract => ToJSON (CapturedContracts contract) where
  toJSON (CapturedContracts input payload output) = object
    ["input" .= input,"payload" .= payload,"output" .= output]
instance FromJSON contract => FromJSON (CapturedContracts contract) where
  parseJSON = exactObject "captured contracts" ["input","payload","output"] $ \fields ->
    CapturedContracts <$> fields .: "input" <*> fields .: "payload" <*> fields .: "output"

instance ToJSON CapturedMethodIdentity where
  toJSON (CapturedMethodIdentity plugin connector method description) = object
    ["plugin" .= plugin,"connector" .= connector,"method" .= method,"description" .= description]
instance FromJSON CapturedMethodIdentity where
  parseJSON = exactObject "captured method" ["plugin","connector","method","description"] $ \fields ->
    CapturedMethodIdentity <$> fields .: "plugin" <*> fields .: "connector" <*> fields .: "method" <*> fields .: "description"

data DescribedRoot = DescribedRoot Vocabulary [Text] [(Text,Text,ProjectionDescription,Description)] deriving (Eq, Show)

instance ToJSON DescribedRoot where
  toJSON (DescribedRoot v sources ps) = object ["vocabulary" .= v,"loadedSources" .= sources,"projections" .= ps]
instance FromJSON DescribedRoot where
  parseJSON = exactObject "described root" ["vocabulary","loadedSources","projections"] $ \fields ->
    DescribedRoot <$> fields .: "vocabulary" <*> fields .: "loadedSources" <*> fields .: "projections"

type EntryDescription = GuestEntry DescribedRoot DescribedContract

data ExportKind = ExportType | ExportConstructor | ExportValue | ExportCoercion deriving (Eq, Ord, Show)
data ExportDescription = ExportDescription
  { exportName :: Text, exportSignature :: Text, exportOrigin :: Text
  , exportDocumentation :: Maybe Text, exportKind :: ExportKind
  } deriving (Eq, Show)

data ModuleDescription = ModuleDescription
  { moduleName :: Text, moduleSource :: Text, moduleDocumentation :: Maybe Text
  , moduleInstances :: [Text], moduleExports :: [ExportDescription]
  } deriving (Eq, Show)

data GuestDescription = GuestDescription
  { entries :: [EntryDescription], modules :: [ModuleDescription]
  } deriving (Eq, Show)

instance ToJSON DescribedContract where
  toJSON (DescribedContract description annotations sources) = object
    ["structure" .= description,"metadata" .= annotations,"loadedSources" .= sources]
instance FromJSON DescribedContract where
  parseJSON = exactObject "described contract" ["structure","metadata","loadedSources"] $ \fields ->
    DescribedContract <$> fields .: "structure" <*> fields .: "metadata" <*> fields .: "loadedSources"

instance (ToJSON root, ToJSON contract) => ToJSON (GuestEntry root contract) where
  toJSON (RootEntry name root) = object ["entryName" .= name,"kind" .= String "root","root" .= root]
  toJSON (MandateEntry name binding root) = object
    ["entryName" .= name,"kind" .= String "mandate","binding" .= binding,"root" .= root]
  toJSON (ValidatorEntry name root) = object ["entryName" .= name,"kind" .= String "validator","root" .= root]
  toJSON (EvolutionEntry name contracts) = object ["kind" .= String "evolution","entryName" .= name,"contracts" .= contracts]
  toJSON (InteractiveEntry entry name contracts) = object
    ["kind" .= String "interactive","entryName" .= entry,"name" .= name,"contracts" .= contracts]
  toJSON (RecipeEntry entry name contracts) = object
    ["entryName" .= entry,"kind" .= String "recipe","name" .= name,"contracts" .= contracts]
  toJSON (ToolEntry entry name description (ToolContracts input result)) = object
    ["entryName" .= entry,"kind" .= String "tool","name" .= name,"description" .= description,
     "input" .= input,"result" .= result]
  toJSON (QueryEntry name (QueryContracts root arguments result)) = object
    ["entryName" .= name,"kind" .= String "query","root" .= root,"arguments" .= arguments,"result" .= result]
  toJSON (ConnectorEntry ident selected) = object
    ["kind" .= String "connector","identity" .= ident,"entries" .= selected]
  toJSON (ContractEntry name value) = object ["entryName" .= name,"kind" .= String "contract","value" .= value]
instance (FromJSON root, FromJSON contract) => FromJSON (GuestEntry root contract) where
  parseJSON value = withObject "guest entry" (\fields -> do
    kind <- fields .: "kind"
    case kind :: Text of
      "root" -> exactObject "root entry" ["entryName","kind","root"]
        (\entry -> RootEntry <$> entry .: "entryName" <*> entry .: "root") value
      "mandate" -> exactObject "mandate entry" ["entryName","kind","binding","root"]
        (\entry -> MandateEntry <$> entry .: "entryName" <*> entry .: "binding" <*> entry .: "root") value
      "validator" -> exactObject "validator entry" ["entryName","kind","root"]
        (\entry -> ValidatorEntry <$> entry .: "entryName" <*> entry .: "root") value
      "evolution" -> exactObject "evolution entry" ["entryName","kind","contracts"]
        (\entry -> EvolutionEntry <$> entry .: "entryName" <*> entry .: "contracts") value
      "interactive" -> exactObject "interactive entry" ["kind","entryName","name","contracts"]
        (\entry -> InteractiveEntry <$> entry .: "entryName" <*> entry .: "name" <*> entry .: "contracts") value
      "recipe" -> exactObject "recipe entry" ["entryName","kind","name","contracts"]
        (\entry -> RecipeEntry <$> entry .: "entryName" <*> entry .: "name" <*> entry .: "contracts") value
      "tool" -> exactObject "tool entry" ["entryName","kind","name","description","input","result"]
        (\entry -> ToolEntry <$> entry .: "entryName" <*> entry .: "name" <*> entry .: "description"
          <*> (ToolContracts <$> entry .: "input" <*> entry .: "result")) value
      "query" -> exactObject "query entry" ["entryName","kind","root","arguments","result"]
        (\entry -> QueryEntry <$> entry .: "entryName" <*> (QueryContracts
          <$> entry .: "root" <*> entry .: "arguments" <*> entry .: "result")) value
      "connector" -> exactObject "connector entry" ["kind","identity","entries"]
        (\entry -> ConnectorEntry <$> entry .: "identity" <*> entry .: "entries") value
      "contract" -> exactObject "contract entry" ["entryName","kind","value"]
        (\entry -> ContractEntry <$> entry .: "entryName" <*> entry .: "value") value
      _ -> fail "Unknown guest entry kind") value

instance ToJSON ExportKind where
  toJSON kind = String (case kind of
    ExportType -> "type"; ExportConstructor -> "constructor"; ExportValue -> "value"; ExportCoercion -> "coercion")
instance FromJSON ExportKind where
  parseJSON = withText "export kind" $ \kind -> case kind of
    "type" -> pure ExportType
    "constructor" -> pure ExportConstructor
    "value" -> pure ExportValue
    "coercion" -> pure ExportCoercion
    _ -> fail "Unknown export kind"

instance ToJSON ExportDescription where
  toJSON (ExportDescription name signature origin documentation kind) = object
    ["name" .= name,"signature" .= signature,"origin" .= origin,
     "documentation" .= optionalValue documentation,"kind" .= kind]
instance FromJSON ExportDescription where
  parseJSON = exactObject "export" ["name","signature","origin","documentation","kind"] $ \fields ->
    ExportDescription <$> fields .: "name" <*> fields .: "signature" <*> fields .: "origin"
      <*> (fields .: "documentation" >>= parseOptionalValue) <*> fields .: "kind"

instance ToJSON ModuleDescription where
  toJSON (ModuleDescription name source documentation instances exports) = object
    ["name" .= name,"source" .= source,"documentation" .= optionalValue documentation,
     "instances" .= instances,"exports" .= exports]
instance FromJSON ModuleDescription where
  parseJSON = exactObject "module" ["name","source","documentation","instances","exports"] $ \fields ->
    ModuleDescription <$> fields .: "name" <*> fields .: "source" <*> (fields .: "documentation" >>= parseOptionalValue)
      <*> fields .: "instances" <*> fields .: "exports"

instance ToJSON GuestDescription where
  toJSON (GuestDescription selectedEntries selectedModules) = object
    ["entries" .= selectedEntries,"modules" .= selectedModules]
instance FromJSON GuestDescription where
  parseJSON = exactObject "guest description" ["entries","modules"] $ \fields ->
    GuestDescription <$> fields .: "entries" <*> fields .: "modules"

describeContract :: Description -> SchemaMetadata -> [Text] -> DescribedContract
describeContract = DescribedContract
