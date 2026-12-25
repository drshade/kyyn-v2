module Kyyn.Surfaces.Cli
  ( Invocation(..), Selection(..), OutputMode(..), Command(..)
  , KbCommand(..), RootCommand(..), EvolutionCommand(..), cliInfo, cliPrefs, parseArguments, progressMessage
  , GuestCommand(..), PluginCommand(..), ConnectorCommand(..), EvidenceCommand(..), ToolCommand(..), RecipeCommand(..)
  , SecretCommand(..), SecretArgument(..)
  , RunCommand(..), FlowCommand(..), TapCommand(..), GuideSelection(..)
  , SchemaCommand(..), AttributeCommand(..), AssertionCommand(..), QueryCommand(..), OutputCommand(..)
  ) where

import Kyyn.Domain.FlowInstance (FlowInstanceId, flowInstanceId, CancelScope(..))
import Kyyn.Domain.RecipeRun (RecipeRunId, recipeRunId)
import Kyyn.Domain.Evolution (EvolutionId, EvolutionName(..), EvolutionFilter(..), evolutionId, evolutionIdName)
import Kyyn.Domain.Git (GitRevision, gitRevision, GitUrl, gitUrl)
import Kyyn.Domain.Tap (TapName, tapName, qualifiedPlugin)
import Kyyn.Domain.Plugin (PluginName, ConnectorName(..), MethodName, methodName, pluginName, connectorName, pluginNameText)
import Kyyn.Domain.Evidence (EvidenceId(..), FetchId(..), SyncMode(..))
import qualified Data.Text as Text
import Kyyn.Domain.Recipe (RecipeId, recipeId)
import Kyyn.Domain.Recipe (DescriptionFormat(..))
import Data.Coerce (coerce)
import Kyyn.Domain.Secret (SecretName, secretName)
import Options.Applicative
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Types.Mandate (Principal, principal)

data Invocation = Invocation
  { selection :: Selection
  , output :: OutputMode
  , command :: Command
  } deriving (Eq, Show)

data Selection = Selection
  { kb :: FilePath
  , git :: Maybe FilePath
  , nix :: Maybe FilePath
  , caller :: LocalCaller
  } deriving (Eq, Show)

data OutputMode = Human | Json deriving (Eq, Show)

data Command = McpServe Bool [MethodName] | ShowMandate | WebServe Int (Maybe EvolutionId) | Guide | Kb KbCommand | Root RootCommand | Evolution EvolutionCommand | Guest (Maybe EvolutionId) GuestCommand | Plugin PluginCommand | Tap TapCommand | Evidence EvidenceCommand | Secret SecretCommand | Run RunCommand | Flow FlowCommand deriving (Eq, Show)
data FlowCommand = StartFlow RecipeId (Maybe String) (Maybe String) | ListFlows | ShowFlow FlowInstanceId
  | FulfilFlow FlowInstanceId (Maybe String) (Maybe String) String | AwaitFlow FlowInstanceId
  | CancelFlow FlowInstanceId CancelScope | RetryFlow FlowInstanceId
  | ClearFlows [FlowInstanceId] Bool | WorkFlows Bool deriving (Eq, Show)
data RunCommand = ListRuns (Maybe RecipeId) | ShowRun RecipeRunId | ClearRun RecipeRunId deriving (Eq, Show)
data SecretCommand = SetSecret SecretName (Maybe SecretArgument) | ListSecrets | ShowSecret SecretName | RemoveSecret SecretName deriving (Eq, Show)
newtype SecretArgument = SecretArgument String deriving Eq
instance Show SecretArgument where show _ = "<secret>"
data PluginCommand = InstallPlugin EvolutionId String (Maybe FilePath)
  | InstallAvailablePlugin EvolutionId TapName PluginName
  | SearchPlugins String
  | ListPlugins (Maybe EvolutionId)
  | ShowPlugin PluginName (Maybe EvolutionId)
  | ReadPluginGuide GuideSelection (Maybe EvolutionId)
  | Connector ConnectorCommand deriving (Eq, Show)
data GuideSelection = InstalledGuide PluginName | AvailableGuide TapName PluginName deriving (Eq, Show)
data TapCommand = ListTaps | AddTap TapName GitUrl | RemoveTap TapName | UpdateTaps (Maybe TapName) deriving (Eq, Show)
data ConnectorCommand
  = ListConnectors PluginName (Maybe EvolutionId)
  | ShowConnector PluginName ConnectorName (Maybe EvolutionId)
  | LoginConnector PluginName ConnectorName
  | ShowConnectorSchema PluginName (Maybe EvolutionId)
  | ListConnectorMethods PluginName ConnectorName (Maybe EvolutionId)
  | ShowConnectorMethod PluginName ConnectorName MethodName (Maybe EvolutionId)
  | QueryConnector PluginName ConnectorName MethodName String
  | ExecuteConnectorMethod PluginName ConnectorName MethodName String
  deriving (Eq, Show)
data EvidenceCommand
  = FetchConnector PluginName ConnectorName (Maybe String) SyncMode
  | ListCurrentEvidence PluginName ConnectorName
  | ShowCurrentEvidence PluginName ConnectorName EvidenceId
  | ShowAllEvidence PluginName ConnectorName (Maybe FetchId)
  | ClearEvidence PluginName ConnectorName
  deriving (Eq, Show)
data GuestCommand = ListGuestModules | ShowGuestModule String | ShowGuestSymbol String deriving (Eq, Show)
data KbCommand = InitKb | ShowKb deriving (Eq, Show)
data QueryCommand = ListQueries (Maybe EvolutionId) | ShowQuery String (Maybe EvolutionId)
  | ExecuteQuery String (Maybe String) (Maybe EvolutionId) deriving (Eq, Show)
data OutputCommand = ListOutputs | ShowOutput String | PreviewOutput String (Maybe String)
  | PublishOutput String (Maybe String) (Maybe String) deriving (Eq, Show)
data RootCommand = ShowRoot | CheckRoot | RootTool ToolCommand | RootRecipe RecipeCommand | RootQuery QueryCommand | RootOutput OutputCommand
  | RootSchema SchemaCommand | RootAttribute AttributeCommand | RootAssertion AssertionCommand deriving (Eq, Show)
data SchemaCommand = ListSchemas (Maybe EvolutionId) | ShowSchema String (Maybe EvolutionId) deriving (Eq, Show)
data AttributeCommand = ListAttributes (Maybe EvolutionId) | ShowAttribute String (Maybe EvolutionId) deriving (Eq, Show)
data AssertionCommand = ListAssertions String (Maybe EvolutionId) | ShowAssertion String String (Maybe EvolutionId)
  | ShowEntity String (Maybe EvolutionId) | ListEntities (Maybe EvolutionId)
  | ListProjections (Maybe EvolutionId) | ShowProjection String (Maybe EvolutionId)
  | ProjectionCoverage String (Maybe EvolutionId) deriving (Eq, Show)
data RecipeCommand = ListRecipes | ShowRecipe RecipeId
  | DescribeRecipe RecipeId DescriptionFormat
  | RunRecipe RecipeId (Maybe String) deriving (Eq, Show)
data ToolCommand = ListTools (Maybe EvolutionId) | ShowTool MethodName (Maybe EvolutionId)
  | ExecuteTool MethodName String deriving (Eq, Show)

data EvolutionCommand
  = NewEvolution EvolutionName (Maybe GitRevision) (Maybe RecipeId) Bool
  | ListEvolutions EvolutionFilter
  | ShowEvolution EvolutionId
  | ProposeAssertions EvolutionName String
  | CheckEvolution EvolutionId
  | ReadyEvolution EvolutionId
  | DraftEvolution EvolutionId
  | ReviewEvolution EvolutionId
  | AcceptEvolution EvolutionId
  deriving (Eq, Show)

cliInfo :: ParserInfo Invocation
cliInfo = info (invocation <**> helper)
  (fullDesc <> failureCode 2 <> progDesc "Inspect knowledge and prepare, check and accept evolutions")

parseArguments :: [String] -> ParserResult Invocation
parseArguments = execParserPure cliPrefs cliInfo

cliPrefs :: ParserPrefs
cliPrefs = prefs (showHelpOnEmpty <> showHelpOnError <> subparserInline)

progressMessage :: Command -> Maybe String
progressMessage request = case request of
  Flow StartFlow{} -> Just "Preparing the interactive flow..."
  Kb InitKb -> Just "Checking and initializing the knowledge base..."
  Plugin (InstallPlugin selectedId _ _) -> Just ("Installing plugin source into evolution " ++ evolutionIdName selectedId ++ "...")
  Evidence (FetchConnector plugin connector _ _) -> Just
    ("Checking the root and fetching " ++ pluginNameText plugin ++ "/" ++ coerce connector ++ "...")
  Root ShowRoot -> Just "Checking and reading the root..."
  Root CheckRoot -> Just "Checking the root..."
  Evolution (NewEvolution _ _ _ _) -> Just "Preparing an evolution workspace..."
  Evolution (ProposeAssertions _ _) -> Just "Checking proposed assertion edits..."
  Evolution (CheckEvolution selectedId) -> Just ("Evaluating and checking evolution " ++ evolutionIdName selectedId ++ "...")
  Evolution (ReviewEvolution _) -> Just "Checking proposal visibility..."
  Evolution (AcceptEvolution selectedId) -> Just ("Checking and accepting evolution " ++ evolutionIdName selectedId ++ "...")
  _ -> Nothing

invocation :: Parser Invocation
invocation = Invocation <$> selectionParser
  <*> flag Human Json (long "json" <> help "Write structured JSON results")
  <*> hsubparser
    (group "guide" "Read the bundled authoring guide (no KB required)" (pure Guide)
    <> group "mandate" "Inspect effective local permissions" (hsubparser
      (group "show" "Show this caller's mandate at the accepted root" (pure ShowMandate)))
    <> group "kb" "Create or inspect a knowledge base" (hsubparser
      (group "init" "Initialize an empty knowledge base and commit its validated root" (pure (Kb InitKb))
      <> group "show" "Read the accepted knowledge base manifesto" (pure (Kb ShowKb))))
    <> group "mcp" "Connect a local MCP client" (hsubparser
      (group "serve" "Serve the accepted KB over stdio (read-only by default)" (McpServe <$> switch
        (long "require-policy" <> help "Require --as and a working policy at launch and on every call")
        <*> many (option (eitherReader methodName)
          (long "allow-tool" <> metavar "NAME" <> help "Expose a named KB tool subject to --require-policy (repeatable)")))))
    <> group "web" "Serve KB-owned domain views" (hsubparser
      (group "serve" "Serve locally; preview live draft pages with --evolution"
        (WebServe <$> option auto (long "port" <> value 8080 <> metavar "PORT") <*> pluginEvolution)))
    <> group "root" "Inspect and check the accepted root" (Root <$> rootParser)
    <> group "tap" "Manage KB-local plugin catalogues" (Tap <$> tapParser)
    <> group "guest" "Explore the guest SDK, KB modules and generated bindings" guestParser
    <> group "plugin" "Manage plugins and connector configuration" (Plugin <$> hsubparser
      (group "install" "Install or replace a plugin from source HEAD in an evolution target"
        (pluginInstallParser)
       <> group "search" "Search synced tap catalogues (no network refresh)"
          (SearchPlugins <$> (maybe "" id <$> optional (strArgument (metavar "QUERY"))))
       <> group "list" "List installed plugin names" (ListPlugins <$> pluginEvolution)
       <> group "show" "Show vendored package details without compiling the plugin"
          (ShowPlugin <$> pluginArgument <*> pluginEvolution)
       <> group "guide" "Read the plugin's packaged guide without compiling it"
          (ReadPluginGuide <$> argument (eitherReader guideSelection) (metavar "PLUGIN|TAP/PLUGIN") <*> pluginEvolution)
       <> group "connector" "Inspect configured connectors" (Connector <$> connectorParser)))
    <> group "evidence" "Fetch and inspect current evidence" (Evidence <$> evidenceParser)
    <> group "flow" "Start and manage durable interactive flows" (Flow <$> flowParser)
    <> group "run" "Inspect and clear local recipe recordings" (Run <$> runParser)
    <> group "secret" "Manage checkout-local secrets" (Secret <$> secretParser)
    <> group "evolution" "Prepare and accept changes" (Evolution <$> evolutionParser))

flowParser :: Parser FlowCommand
flowParser = hsubparser
  (group "start" "Prepare and queue an accepted interactive recipe; does not run it"
    (StartFlow <$> argument (eitherReader recipeId) (metavar "RECIPE") <*> key
      <*> optional (strOption (long "input" <> metavar "DHALL")))
  <> group "list" "List stored instances without compiling the KB" (pure ListFlows)
  <> group "show" "Inspect an instance, pending waits and attempt links" (ShowFlow <$> ident)
  <> group "fulfil" "Queue a reply for validation by the worker"
    (FulfilFlow <$> ident <*> optional (strOption (long "wait" <> metavar "WAIT_ID" <> help "Omit when exactly one wait is open")) <*> key
      <*> strOption (long "reply" <> metavar "JSON" <> help "Reply value checked by the actual await codec"))
  <> group "await" "Wait for a terminal outcome; stop with diagnostics if blocked" (AwaitFlow <$> ident)
  <> group "cancel" "Cancel this instance; optionally include descendants"
    (CancelFlow <$> ident <*> flag ThisFlow FlowAndDescendants (long "descendants"))
  <> group "retry" "Explicitly allow a blocked attempt to run again" (RetryFlow <$> ident)
  <> group "clear" "Clear finished instances together with any referenced children" (ClearFlows <$> some ident <*> switch (long "descendants" <> help "Include all descendants; every selected instance must be finished"))
  <> group "worker" "Run the foreground worker; does not start Web or accept evolutions"
    (WorkFlows <$> switch (long "once" <> help "Visit each current instance once, then exit")))
  where
    ident = argument (eitherReader (flowInstanceId . Text.pack)) (metavar "FLOW_ID")
    key = optional (strOption (long "key" <> metavar "KEY" <> help "Stable caller key for idempotent retries; omitted means a fresh request"))

runParser :: Parser RunCommand
runParser = hsubparser
  (group "list" "List recorded recipe runs" (ListRuns <$> optional (option (eitherReader recipeId) (long "recipe" <> metavar "NAME")))
  <> group "show" "Show a recording and its events without running the guest" (ShowRun <$> runIdentity)
  <> group "clear" "Delete a stopped recording; keep its draft evolution" (ClearRun <$> runIdentity))
  where runIdentity = argument (eitherReader recipeRunId) (metavar "RUN_ID")

tapParser :: Parser TapCommand
tapParser = hsubparser
  (group "list" "List taps and their synced catalogue revisions" (pure ListTaps)
  <> group "add" "Declare a tap without fetching it" (AddTap <$> name <*> option (eitherReader gitUrl) (long "from" <> metavar "URL"))
  <> group "remove" "Remove a declaration, leaving installed plugins unchanged" (RemoveTap <$> name)
  <> group "update" "Download or refresh tap catalogues" (UpdateTaps <$> optional name))
  where name = argument (eitherReader tapName) (metavar "NAME")

pluginInstallParser :: Parser PluginCommand
pluginInstallParser = build <$> option (eitherReader evolutionId) (long "evolution" <> metavar "ID")
  <*> ((Left <$> ((,) <$> strOption (long "from" <> metavar "SOURCE" <> help "Local checkout directory or Git URL")
    <*> optional (strOption (long "path" <> metavar "SUBDIRECTORY"))))
    <|> (Right <$> argument (eitherReader qualifiedPlugin) (metavar "TAP/PLUGIN")))
  where
    build selectedId (Left (source,path)) = InstallPlugin selectedId source path
    build selectedId (Right (tap,name)) = InstallAvailablePlugin selectedId tap name

guideSelection :: String -> Either String GuideSelection
guideSelection input | '/' `elem` input = uncurry AvailableGuide <$> qualifiedPlugin input
                     | otherwise = InstalledGuide <$> pluginName input

secretParser :: Parser SecretCommand
secretParser = hsubparser
  (group "set" "Store a secret (omitted VALUE reads stdin or a hidden prompt)"
    (SetSecret <$> name <*> optional (SecretArgument <$> strArgument (metavar "VALUE")))
  <> group "list" "List secret names, never values" (pure ListSecrets)
  <> group "show" "Show a masked secret and its length" (ShowSecret <$> name)
  <> group "remove" "Remove a local secret" (RemoveSecret <$> name))
  where name = argument (eitherReader secretName) (metavar "NAME")

connectorParser :: Parser ConnectorCommand
connectorParser = hsubparser
  (group "list" "List a plugin's configured instances" (ListConnectors <$> plugin <*> evolution)
  <> group "query" "Run a fresh live query"
      (QueryConnector <$> plugin <*> instanceName <*> method
        <*> strOption (long "input" <> metavar "DHALL" <> help "Input value as a hermetic Dhall expression"))
  <> group "login" "Authenticate a configured connector" (LoginConnector <$> plugin <*> instanceName)
  <> group "show" "Show an instance's fetch options type" (ShowConnector <$> plugin <*> instanceName <*> evolution)
  <> group "schema" "Discover connector configuration schemas" (hsubparser
      (group "show" "Print the derived Dhall type for a plugin's configuration file" (ShowConnectorSchema <$> pluginArgument <*> evolution)))
  <> group "method" "Discover methods and invoke captured-evidence readers" (hsubparser
      (group "list" "List a connector instance's methods" (ListConnectorMethods <$> plugin <*> instanceName <*> evolution)
      <> group "show" "Show a method's description and Dhall input/result types" (ShowConnectorMethod <$> plugin <*> instanceName <*> method <*> evolution)
      <> group "execute" "Invoke a method over the latest fetched evidence"
        (ExecuteConnectorMethod <$> plugin <*> instanceName <*> method
          <*> strOption (long "input" <> metavar "DHALL" <> help "Input value as a hermetic Dhall expression")))))
  where
    plugin = pluginArgument
    instanceName = argument (eitherReader connectorName) (metavar "INSTANCE")
    method = argument (eitherReader methodName) (metavar "METHOD")
    evolution = optional (option (eitherReader evolutionId) (long "evolution" <> metavar "ID" <> help "Inspect an evolution target instead of the accepted root"))

pluginArgument :: Parser PluginName
pluginArgument = argument (eitherReader pluginName) (metavar "PLUGIN")

pluginEvolution :: Parser (Maybe EvolutionId)
pluginEvolution = optional (option (eitherReader evolutionId)
  (long "evolution" <> metavar "ID" <> help "Read an evolution target instead of the accepted root"))

evidenceParser :: Parser EvidenceCommand
evidenceParser = hsubparser
  (group "fetch" "Fetch evidence from an accepted connector instance" (FetchConnector <$> plugin <*> instanceName
    <*> optional (strOption (long "options" <> metavar "DHALL" <> help "Connector-specific fetch options as hermetic Dhall"))
    <*> flag ContinueSync RestartSync (long "restart-sync" <> help "Start a fresh sync while keeping existing evidence for comparison"))
  <> group "list" "List current evidence IDs and fingerprints" (ListCurrentEvidence <$> plugin <*> instanceName)
  <> group "show" "Show a current evidence payload and source references" (showEvidence <$> plugin <*> instanceName <*>
      ((Left <$> argument (eitherReader (\key -> if null key then Left "Evidence ID must not be empty" else Right (EvidenceId (Text.pack key)))) (metavar "ID"))
        <|> (Right <$> (flag' () (long "all" <> help "Show all payloads from one current capture") *>
          optional (option (eitherReader (\identifier -> if null identifier then Left "Fetch ID must not be empty" else Right (FetchId identifier)))
            (long "expect-fetch" <> metavar "ID" <> help "Refuse if the current fetch differs"))))))
  <> group "clear" "Clear one connector instance's evidence cache" (ClearEvidence <$> plugin <*> instanceName))
  where
    showEvidence p i = either (ShowCurrentEvidence p i) (ShowAllEvidence p i)
    plugin = pluginArgument
    instanceName = argument (eitherReader connectorName) (metavar "INSTANCE")

selectionParser :: Parser Selection
selectionParser = Selection
  <$> strOption (long "kb" <> metavar "PATH" <> value "." <> showDefault
      <> help "KB directory (may be inside a larger Git repository)")
  <*> optional (strOption (long "git" <> metavar "EXECUTABLE"
      <> help "Git executable override (default: locate Git on PATH)"))
  <*> optional (strOption (long "nix" <> metavar "EXECUTABLE"
      <> help "Nix executable override"))
  <*> (flag' LocalOperator (long "operator" <> help "Explicit trusted local access (unavailable to servers)")
    <|> Impersonate <$> principalOption "as" "Select a principal for the accepted root"
    <|> pure Unspecified)

principalOption :: String -> String -> Parser Principal
principalOption key description = option
  (eitherReader (either (Left . Text.unpack) Right . principal . Text.pack))
  (long key <> metavar "PRINCIPAL" <> help description)

rootParser :: Parser RootCommand
rootParser = hsubparser
  (group "show" "Inspect the accepted root at the selected revision" (pure ShowRoot)
  <> group "check" "Check the accepted root, including required examples" (pure CheckRoot)
  <> group "output" "Preview and publish registered outputs" (RootOutput <$> hsubparser
    (group "list" "List registered outputs" (pure ListOutputs)
    <> group "show" "Show renderer and sink contracts" (ShowOutput <$> strArgument (metavar "NAME"))
    <> group "preview" "Render without writing to the sink" (PreviewOutput <$> strArgument (metavar "NAME")
      <*> optional (strOption (long "input" <> metavar "DHALL" <> help "Typed query arguments")))
    <> group "publish" "Render and invoke the sink" (PublishOutput <$> strArgument (metavar "NAME")
      <*> optional (strOption (long "input" <> metavar "DHALL" <> help "Typed query arguments"))
      <*> optional (strOption (long "options" <> metavar "DHALL" <> help "Typed sink options")))))
  <> group "query" "Discover and execute snapshot queries" (RootQuery <$> hsubparser
    (group "list" "List registered queries" (ListQueries <$> checkedDraft)
    <> group "show" "Show query argument and result contracts" (ShowQuery <$> strArgument (metavar "NAME") <*> checkedDraft)
    <> group "execute" "Execute a query against the accepted root, or a draft with --evolution" (ExecuteQuery <$> strArgument (metavar "NAME")
      <*> optional (strOption (long "input" <> metavar "DHALL" <> help "Typed query arguments; omitted only for unit"))
      <*> checkedDraft)))
  <> group "schema" "Explore reachable root schema types" (RootSchema <$> hsubparser
    (group "list" "List reachable named types" (ListSchemas <$> workspace)
    <> group "show" "Show a type's structure and field roles" (ShowSchema <$> argument nonempty (metavar "TYPE") <*> workspace)))
  <> group "attribute" "Explore declared attributes" (RootAttribute <$> hsubparser
    (group "list" "List attributes and element types" (ListAttributes <$> workspace)
    <> group "show" "Show an attribute contract" (ShowAttribute <$> attribute <*> workspace)))
  <> group "entity" "Read an entity from the validated root" (RootAssertion <$> hsubparser
    (group "list" "List asserted subjects" (ListEntities <$> workspace)
    <> group "show" "Show every assertion for one entity" (ShowEntity <$> entity <*> workspace)))
  <> group "projection" "Inspect products on read" (RootAssertion <$> hsubparser
    (group "list" "List named projections" (ListProjections <$> workspace)
    <> group "show" "Show selection and inputs" (ShowProjection <$> projection <*> workspace)
    <> group "coverage" "Check availability of declared inputs" (ProjectionCoverage <$> projection <*> workspace)))
  <> group "assertion" "Read assertions from the validated root" (RootAssertion <$> hsubparser
    (group "list" "List all entities and values" (ListAssertions <$> attribute <*> workspace)
    <> group "show" "Show all values for an entity" (ShowAssertion <$> attribute <*> entity <*> workspace)))
  <> group "recipe" "Discover recipes and run authored flows" (RootRecipe <$> recipeParser)
  <> group "tool" "Discover and invoke KB-authored investigation helpers" (RootTool <$> hsubparser
    (group "list" "List registered KB tools" (ListTools <$> workspace)
    <> group "show" "Show a tool's description and Dhall types" (ShowTool <$> name <*> workspace)
    <> group "execute" "Execute an accepted KB tool" (ExecuteTool <$> name
      <*> strOption (long "input" <> metavar "DHALL" <> help "Input value as a hermetic Dhall expression")))))
  where
    attribute = argument nonempty (metavar "ATTRIBUTE")
    projection = argument nonempty (metavar "NAME")
    entity = argument nonempty (metavar "ENTITY")
    name = argument (eitherReader methodName) (metavar "TOOL")
    workspace = optional (option (eitherReader evolutionId) (long "evolution" <> metavar "ID" <> help "Inspect an evolution target"))
    checkedDraft = optional (option (eitherReader evolutionId) (long "evolution" <> metavar "ID"
      <> help "Use the evolution's last successfully checked candidate, not the accepted root"))

recipeParser :: Parser RecipeCommand
recipeParser = hsubparser
  (group "list" "List recipes in the accepted root" (pure ListRecipes)
  <> group "show" "Read a recipe's instructions" (ShowRecipe <$> recipe)
  <> group "describe" "Describe a closed flow without running its actions" (DescribeRecipe <$> recipe
    <*> (flag' Dot (long "dot" <> help "Render Graphviz DOT")
      <|> flag' Mermaid (long "mermaid" <> help "Render Mermaid") <|> pure Tree))
  <> group "run" "Run a closed recipe and save a draft evolution" (RunRecipe <$> recipe
    <*> optional (strOption (long "input" <> metavar "DHALL" <> help "Typed invocation arguments (may be omitted for unit input)"))))
  where
    recipe = argument (eitherReader recipeId) (metavar "RECIPE")

guestParser :: Parser Command
guestParser = hsubparser
  (group "module" "Explore public guest modules" (hsubparser
    (group "list" "List public modules" (scoped (pure ListGuestModules))
    <> group "show" "Show a module's exported types and functions"
      (scoped (ShowGuestModule <$> argument nonempty (metavar "MODULE")))))
  <> group "symbol" "Inspect an exported type or function" (hsubparser
    (group "show" "Show an exported symbol's signature and origin"
      (scoped (ShowGuestSymbol <$> argument nonempty (metavar "MODULE.SYMBOL"))))))
  where
    scoped parser = flip Guest <$> parser <*> optional (option (eitherReader evolutionId)
      (long "evolution" <> metavar "ID" <> help "Include the selected evolution workspace's generated bindings"))

evolutionParser :: Parser EvolutionCommand
evolutionParser = hsubparser
  (group "new" "Create a draft workspace from the selected head or explicit base"
      (NewEvolution <$> (EvolutionName <$> argument nonempty (metavar "NAME"))
        <*> optional (option (eitherReader gitRevision)
          (long "before" <> metavar "REVISION" <> help "Full Before commit ID (default: selected head)"))
        <*> optional (option (eitherReader recipeId)
          (long "recipe" <> metavar "RECIPE" <> help "Evolve assertions and the selected recipe's state"))
        <*> switch (long "input-types" <> help "Generate editable decoding types from stored data"))
  <> group "list" "List evolution workspaces"
      (ListEvolutions <$> flag AllEvolutions ExcludeDrafts
        (long "exclude-drafts" <> help "Omit work-in-progress drafts"))
  <> group "show" "Inspect lifecycle state and the available evolution report" (ShowEvolution <$> identity)
  <> group "propose" "Submit assertion-only changes as a principal"
      (ProposeAssertions <$> (EvolutionName <$> argument nonempty (metavar "NAME"))
        <*> strOption (long "input" <> metavar "DHALL" <> help "Self-contained assertion proposal with ordered steps"))
  <> group "check" "Evaluate the current workspace, save its candidate and validate it" (CheckEvolution <$> identity)
  <> group "ready" "Mark a workspace ready for acceptance" (ReadyEvolution <$> identity)
  <> group "draft" "Return a workspace to draft" (DraftEvolution <$> identity)
  <> group "review" "Review a checked assertion or source proposal" (ReviewEvolution <$> identity)
  <> group "accept" "Check and accept the saved candidate against its Before revision" (AcceptEvolution <$> identity))

identity :: Parser EvolutionId
identity = argument (eitherReader evolutionId) (metavar "ID")

nonempty :: ReadM String
nonempty = eitherReader $ \name ->
  if null name then Left "name must not be empty" else Right name

group :: String -> String -> Parser a -> Mod CommandFields a
group name description parser = Options.Applicative.command name
  (info (parser <**> helper) (progDesc description))
