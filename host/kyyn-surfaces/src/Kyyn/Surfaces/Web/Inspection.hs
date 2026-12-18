{-# LANGUAGE OverloadedRecordDot, OverloadedStrings #-}
module Kyyn.Surfaces.Web.Inspection
  ( InspectionRoute(..), renderVisible, renderInspection, renderInspectionError, pageDocument, inspectionLink, connectorFor, localRoute ) where

import qualified Data.Map.Strict as Map
import Kyyn.Domain.Evidence (Evidence(..), EvidencePayload(..), EvidenceId(..), EvidenceFingerprint(..), FetchSummary(..), FetchId(..), FetchReport(..))
import Kyyn.Domain.EvidenceIndex (EvidenceIndex(..))
import Kyyn.Domain.Blob (BlobRef(..), sdkBlobRefType)
import Kyyn.Domain.Plugin (pluginNameText, ConnectorName(..), ConnectorTypeName(..), BindingName(..), PackageIdentity(..), PluginOrigin(..), PluginRepository(..))
import Control.Monad (forM_, unless, when)
import Data.Algorithm.Diff (PolyDiff(..), getGroupedDiff)
import Data.Aeson (Value(..), encode, decodeStrict')
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString.Lazy as Lazy
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString as Bytes
import Lucid
import Network.HTTP.Types (urlEncode)
import Data.List (nub)
import Kyyn.Domain.Guest (ProjectionDescriptor(..))
import Kyyn.Surfaces.RootBrowsing (entityTitle,inputPaths)
import qualified Kyyn.Types.Projection as P
import qualified Kyyn.Domain.Vocabulary as V
import Kyyn.Types.Assertion.Snapshot (parseSnapshot)
import Kyyn.Domain.Contract
import Kyyn.Domain.DataType
import Kyyn.Domain.Diagnostic (Diagnostic(..), errorDiagnostic)
import Kyyn.Domain.Evolution
import Kyyn.Domain.EvolutionReport (EvolutionReport(..), PluginChange(..), SourceDelta(..), deltaPath, effectPaths, effectPlugin)
import Kyyn.Domain.EvolutionScope (reviewScope, effectClaim)
import Kyyn.Domain.Git (revisionName, gitUrlText, TreePath(..))
import Kyyn.Domain.Output (OutputDefinition(..), SinkReference(..))
import Kyyn.Domain.Inspection
import Kyyn.Domain.Recipe (RecipeDefinition(..), StoredRecipe(..), recipeDefinition)
import Kyyn.Domain.Root (Root(..), RootDefinition(..))
import Numeric.Natural (Natural)
import Kyyn.Domain.Query (ProjectionReport(..), QueryDefinition(..), QueryDescriptor(..))
import Kyyn.Domain.Tool (ToolDefinition(..), ToolDescriptor(..))
import Kyyn.Domain.Plugin (MethodName(..))
import Kyyn.Domain.Model (ModelConfiguration(..), ModelProvider(..))
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Domain.Secret (secretNameText)
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), Lifetime(..), FlowEntryRef(..), RecipeId(..))
import Kyyn.Types.Evidence (EvidenceRef(..))
import Kyyn.Domain.Path (relativeName, scopePath)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.StoredSnapshot (RecordedValue(..), RecordedRecipe(..))
import Kyyn.Surfaces.Result (provenanceText)
import Kyyn.Domain.Workspace (WorkspaceManifest(..), EvolutionState(..))
import qualified Kyyn.Types.Contract as Contract
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Types.SchemaMetadata

data InspectionRoute = IndexPage | ProjectionsPage | ProjectionPage Text | EntitiesPage | AttributesPage | EntityGraphPage K.EntityId | EvolutionPage EvolutionId | AttributePage K.AttributeId | EntityPage K.EntityId | EntityHistoryPage K.EntityId
  | RecordPage K.AttributeId K.EntityId | HistoryPage K.AttributeId K.EntityId | TypePage String
  | QueryPage String (Maybe Text) | ToolPage String | RecipePage Text | RecipeTypePage Text String
  | PluginPage Text | PluginTypePage Text Text Text String | OutputPage String | OutputTypePage String Text String
  | ConnectorPage Text Text | EvidencePage Text Text Text | CaptureTypePage Text Text Text String

-- Keep routing and data acquisition outside the HTML renderer.
type ProjectionRead = Maybe (Either [Diagnostic] ([Diagnostic],ProjectionReport))

renderInspection :: Maybe EvolutionId -> Either [Diagnostic] SnapshotInspection -> Either [Diagnostic] (V.CheckedVocabulary,Either [Diagnostic] Catalogue) -> ProjectionRead -> InspectionRoute
  -> ([RecordHistoryEntry],[Diagnostic]) -> [EvolutionSummary] -> Maybe EvolutionInspection -> Maybe DeclarationInspection -> LocalInspection -> CatalogueInspection -> Either [Diagnostic] (Html ())
renderInspection selected snapshot model records route history summaries evolution declaration local@(LocalInspection _ _ references) catalogue = do
  let facts = case snapshot of
        Right (SnapshotInspection _ _ _ raw _) -> either (const Nothing) Just (parseSnapshot raw)
        Left _ -> Nothing
  (title,body) <- case route of
    IndexPage -> Right ("Knowledge base", indexBody selected snapshot summaries >> catalogueIndex selected snapshot catalogue >> localIndex local)
    EvolutionPage identity -> case evolution of
      Just details -> Right ("Evolution " <> Text.pack (evolutionIdName identity), evolutionBody selected snapshot details references)
      Nothing -> missing "evolution" (evolutionIdName identity)
    EntityHistoryPage identity -> Right (K.entityKey identity,historyBody selected history)
    HistoryPage name identity -> Right (K.attributeKey name <> " / " <> K.entityKey identity, historyBody selected history)
    RecipeTypePage recipeName name -> do
      SnapshotInspection _ _ (Root _ _ _ recipes) _ _ <- snapshot
      contract <- case [contract | NamedRecipe (RecipeId actual) (StoredRecipe _ _ contract _) <- recipes, actual == recipeName] of
        [contract] -> Right contract
        _ -> missing "recipe" (Text.unpack recipeName)
      target <- case [typ | typ <- reachableTypes (rootType contract), haskellType typ == name] of
        typ:_ -> Right typ
        _ -> missing "recipe state type" name
      pure (Text.pack name, do
        p_ $ do
          toHtml ("State type for " :: Text)
          a_ [href_ (inspectionLink selected ["recipes",recipeName])] (toHtml recipeName)
        typeBody (recipeTypeLink selected recipeName) contract target)
    ConnectorPage plugin name -> do
      connector <- connectorFor local plugin name
      pure (plugin <> " / " <> name, connectorBody connector)
    EvidencePage plugin name _ -> do
      connector <- connectorFor local plugin name
      case local of
        LocalInspection _ (Just item) _ -> pure (plugin <> " / " <> name, evidenceItemBody connector item)
        _ -> missing "evidence" "item"
    CaptureTypePage plugin name role nameOfType -> do
      connector <- connectorFor local plugin name
      contract <- case role of
        "payload" -> Right (capturePayload connector)
        "report" -> do
          index <- connector.capture
          case index.report of
            Just (FetchReport contract _) -> Right contract
            Nothing -> missing "fetch report" (Text.unpack name)
        _ -> missing "capture contract" (Text.unpack role)
      target <- case [t | t <- reachableTypes (rootType contract), haskellType t == nameOfType] of
        t:_ -> Right t
        _ -> missing "capture type" nameOfType
      pure (Text.pack nameOfType, do
        localNotice
        p_ $ a_ [href_ (connectorLink connector)] "Connector"
        typeBody (captureTypeLink connector role) contract target)
    PluginPage name -> declared (Text.unpack name)
    OutputPage name -> declared name
    PluginTypePage plugin kind role name -> case declaration of
      Just (PluginInspection _ _ _ connectors) -> do
        contract <- case [c | ConnectorDeclarationInspection (ConnectorTypeName actual) _ contracts _ _ <- connectors,
          Text.pack actual == kind, (key,c) <- contracts, Text.pack key == role] of
          [c] -> Right c
          _ -> missing "plugin contract" (Text.unpack role)
        scopedType contract (pluginTypeLink selected plugin kind role) name
      _ -> missing "plugin" (Text.unpack plugin)
    OutputTypePage name role typ -> case declaration of
      Just (OutputInspection _ (QueryDescriptor _ _ input output)) -> do
        contract <- case role of "input" -> Right input; "result" -> Right output; _ -> missing "output contract" (Text.unpack role)
        scopedType contract (outputTypeLink selected name role) typ
      _ -> missing "output" name
    QueryPage name _ -> declared name
    ToolPage name -> declared name
    RecipePage name -> do
      (title,content) <- declared (Text.unpack name)
      pure (title, p_ (a_ [href_ ("/runs?recipe=" <> Text.decodeUtf8 (urlEncode True (Text.encodeUtf8 name)))] "Recorded runs") >> content)
    _ -> modelBody True selected (snapshot >>= assertionRows) model facts records route
  pure $ document selected snapshot title $ do
    case (snapshot,model) of
      (Left problems,Right _) -> do
        p_ (if selected == Nothing then "Accepted source only" else "Live target source only")
        p_ "Values, counts, graph and coverage are unavailable."
        diagnosticsBody problems
      _ -> mempty
    body
  where
    scopedType contract link name = case [t | t <- reachableTypes (rootType contract), haskellType t == name] of
      t:_ -> Right (Text.pack name,typeBody link contract t)
      _ -> missing "type" name
    declared name = do
      current <- snapshot
      case declaration of
        Just value -> Right (Text.pack name,declarationBody selected current value)
        Nothing -> missing "declaration" name
    missing kind name = Left [errorDiagnostic "inspection.unknown" ("Unknown " ++ kind ++ ": " ++ name)]

-- This renderer receives only public descriptors and the caller's read view.
-- It has no snapshot, source files, recipe state or historical reports.
renderVisible :: Text -> Maybe Text -> V.CheckedVocabulary -> K.Knowledge -> Catalogue -> [QueryDescriptor]
  -> InspectionRoute -> Maybe ProjectionReport -> Maybe Value -> Either [Diagnostic] (Html ())
renderVisible context purpose schema knowledge projections queries route report result = do
  (title,body) <- case route of
    IndexPage -> Right ("Knowledge base",do
      forM_ purpose (manifestoBody Nothing)
      h2_ "Business model"
      ul_ $ forM_ ["Entities","Attributes","Projections"] $ \label -> li_ $
        a_ [href_ (inspectionLink Nothing [Text.toLower label])] (toHtml label)
      h2_ "Queries"
      ul_ $ forM_ queries $ \(QueryDescriptor name description _ _) -> li_ $ do
        a_ [href_ (inspectionLink Nothing ["queries",Text.pack name])] (toHtml name)
        toHtml (" · " ++ description))
    QueryPage name supplied -> case [q | q@(QueryDescriptor n _ _ _) <- queries,n == name] of
      [QueryDescriptor _ description input output] -> Right (Text.pack name,do
        p_ (toHtml description)
        dl_ $ do
          dt_ "Input"; dd_ (toHtml (haskellType (rootType input)))
          dt_ "Result"; dd_ (toHtml (haskellType (rootType output)))
        form_ [method_ "get"] $ do
          input_ [name_ "input",value_ (fromMaybe "{=}" supplied), placeholder_ "Dhall input"]
          button_ [type_ "submit"] "Run query"
        forM_ result $ \value -> h2_ "Result" >> renderValue Nothing (contractShape output) value)
      _ -> Left [errorDiagnostic "inspection.unknown" "Unknown query"]
    _ -> modelBody False Nothing (Right (schema,K.assertions knowledge)) (Right (schema,Right projections))
      (Just knowledge) (fmap (Right . ([],)) report) route
  pure (pageWithNavigation False Nothing (Just (p_ [class_ "context"] (toHtml context))) title mempty body)

modelBody :: Bool -> Maybe EvolutionId -> Either [Diagnostic] (V.CheckedVocabulary,[K.Assertion])
  -> Either [Diagnostic] (V.CheckedVocabulary,Either [Diagnostic] Catalogue) -> Maybe K.Knowledge
  -> ProjectionRead -> InspectionRoute -> Either [Diagnostic] (Text,Html ())
modelBody showHistory selected snapshot model facts records route = case route of
    ProjectionsPage -> do
      (root,entries) <- model
      pure ("Projections",either diagnosticsBody (projectionIndex selected root facts) entries)
    ProjectionPage name -> do
      (root,entries) <- model
      case entries of
        Left issues -> pure (name,diagnosticsBody issues)
        Right ps -> case [(binding,plan,output) | ProjectionDescriptor n binding plan output <- ps,n == name] of
          [(binding,plan,output)] -> pure (name,projectionBody selected root binding plan output records)
          _ -> missing "projection" (Text.unpack name)
    AttributePage key -> do
      (root,entries) <- model
      contract@(V.CheckedAttribute binding _ card c) <- maybe (missing "attribute" (Text.unpack (K.attributeKey key))) Right (V.lookupAttribute key root)
      pure (K.attributeKey key,do
        p_ (toHtml (Text.unpack binding ++ " · " ++ show card ++ " " ++ haskellType (rootType c)))
        h2_ "Participating projections"
        either diagnosticsBody (attributeUses selected key) entries
        h2_ "Current assertions"
        forM_ facts (attributeBody selected contract . K.assertions))
    RecordPage key identity -> do
      (root,rows) <- snapshot
      let name = K.attributeKey key
          entityKeyText = K.entityKey identity
          matching = [v | K.Assertion e a v <- rows,e == identity,a == key]
      when (null matching) (missing "record" (Text.unpack entityKeyText))
      pure (name <> " / " <> entityKeyText,do
        p_ $ entityLink selected entityKeyText
        case V.lookupAttribute key root of
          Just (V.CheckedAttribute _ _ _ c) | not (null matching) -> do
            p_ $ a_ [href_ (inspectionLink selected ["attributes",name])] (toHtml name)
            forM_ matching (renderValue selected (contractShape c) . K.valueJSON)
          _ -> p_ "No current assertions for this pair."
        when showHistory $ p_ $ a_ [href_ (inspectionLink selected ["records",name,entityKeyText,"history"])] "View retained history")
    EntitiesPage | Left _ <- snapshot -> unavailable "Entities"
    EntityGraphPage _ | Left _ <- snapshot -> unavailable "Relationships"
    EntityPage _ | Left _ <- snapshot -> unavailable "Entity"
    EntitiesPage -> do
      (root,rows) <- snapshot
      pure ("Entities",entityDirectory selected root rows)
    AttributesPage -> do
      (root,_) <- model
      pure ("Attributes",case facts of
        Just k -> attributeDirectory selected root (K.assertions k)
        Nothing -> ul_ $ forM_ (V.rootSchema root) $ \(V.CheckedAttribute _ key card c) -> li_ $ do
          attributeLink selected key
          toHtml (" · " ++ show card ++ " " ++ haskellType (rootType c)))
    EntityGraphPage identity -> do
      (_,rows) <- snapshot
      pure ("Relationships",relationships True selected identity rows)
    EntityPage identity -> do
      (root,rows) <- snapshot
      let pairs = [(a,v) | K.Assertion e a v <- rows,e == identity]
          entityKeyText = K.entityKey identity
          title = entityKeyText <> maybe "" (" — " <>) (entityTitle root pairs)
      pure (title,do
        when (null pairs) (p_ "This entity has no current assertions.")
        dl_ $ forM_ pairs $ \(key,v) -> forM_ (V.lookupAttribute key root) $ \(V.CheckedAttribute _ _ _ c) -> do
          let name = K.attributeKey key
          dt_ $ a_ [href_ (inspectionLink selected ["records",name,entityKeyText])] (toHtml name)
          dd_ $ renderValue selected (contractShape c) (K.valueJSON v)
        unless (null pairs) $ forM_ facts $ \k -> do
          h2_ "Projections"
          either diagnosticsBody (entityUses selected k identity) (model >>= snd)
        relationships False selected identity rows
        when showHistory $ p_ $ a_ [href_ (inspectionLink selected ["entities",entityKeyText,"history"])] "View retained history")
    TypePage name -> do
      (root,_) <- snapshot
      (target,c) <- case [(t,contract) | V.CheckedAttribute _ _ _ contract <- V.rootSchema root,
          t@(Algebraic _ _ _) <- reachableTypes (rootType contract), haskellType t == name] of
        t:_ -> Right t
        _ -> missing "type" name
      pure (Text.pack name,do
        typeBody (inspectionLink selected . ("types":) . pure . Text.pack) c target
        h2_ "Used by attributes"
        ul_ $ forM_ (V.rootSchema root) $ \(V.CheckedAttribute _ key _ contract) ->
          when (name `elem` map haskellType (reachableTypes (rootType contract))) $
            li_ (attributeLink selected key))
    _ -> Left [errorDiagnostic "mandate.refused" "Unavailable in this read view"]
  where
    unavailable heading = do
      _ <- model
      pure (heading,when (selected /= Nothing) (p_ "Run evolution check before browsing draft entities."))
    missing kind name = Left [errorDiagnostic "inspection.unknown" ("Unknown " ++ kind ++ ": " ++ name)]

renderInspectionError :: Maybe EvolutionId -> [Diagnostic] -> Html ()
renderInspectionError selected diagnostics =
  document selected (Left diagnostics) "Page unavailable" (diagnosticsBody diagnostics)

stateLabel :: EvolutionState -> Text
stateLabel Draft = "Draft"
stateLabel Ready = "Ready for review"
stateLabel Accepted = "Accepted"

affordanceLabel :: Affordance -> Text
affordanceLabel Title = "title"
affordanceLabel Timeline = "timeline"
affordanceLabel Badge = "badge"

originLabel :: StepOrigin -> Text
originLabel Authored = "Authored change"
originLabel TargetProjection = "Target schema projection"

inspectionLink :: Maybe EvolutionId -> [Text] -> Text
inspectionLink selected segments = "/" <> Text.intercalate "/" (map escaped (keys segments)) <>
  maybe "" (\identity -> "?evolution=" <> escaped (Text.pack (evolutionIdName identity))) selected
  where
    escaped = Text.decodeUtf8 . urlEncode True . Text.encodeUtf8
    -- Browsers normalise even percent-encoded dot segments before dispatch.
    keys ("records":a:e:rest) = "records":key a:key e:rest
    keys (page:k:rest) | page `elem` ["attributes","entities","projections"] = page:key k:rest
    keys other = other
    key k | k == "." || k == ".." || "~" `Text.isPrefixOf` k = "~" <> k
          | otherwise = k

document :: Maybe EvolutionId -> Either [Diagnostic] SnapshotInspection -> Text -> Html () -> Html ()
document selected snapshot title content = pageDocument selected (Just banner) title mempty content
  where
    banner = p_ [class_ "context"] $ toHtml $ case snapshot of
      Right (SnapshotInspection revision draft _ _ _) -> maybe "Accepted KB" (\i -> "Draft " <> Text.pack (evolutionIdName i) <> " · last checked candidate") draft <>
        " · " <> Text.pack (revisionName revision)
      Left _ -> maybe "Accepted KB" (\i -> "Draft " <> Text.pack (evolutionIdName i)) selected

pageDocument :: Maybe EvolutionId -> Maybe (Html ()) -> Text -> Html () -> Html () -> Html ()
pageDocument = pageWithNavigation True

pageWithNavigation :: Bool -> Maybe EvolutionId -> Maybe (Html ()) -> Text -> Html () -> Html () -> Html ()
pageWithNavigation full selected banner title extraHead content = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    title_ (toHtml title)
    link_ [rel_ "stylesheet", href_ "/_inspection/vendor/prism.css"]
    script_ [src_ "/_inspection/vendor/prism.js", defer_ ""] ("" :: Text)
    script_ [src_ "/_inspection/inspection.mjs", type_ "module"] ("" :: Text)
    style_ ("body{font:16px/1.55 system-ui,sans-serif;max-width:1100px;margin:2rem auto;padding:0 1rem;color:#202832}a{color:#245a94}nav{display:flex;flex-wrap:wrap;gap:1rem}#entity-search{width:100%;padding:.7rem;font:inherit;box-sizing:border-box}#graph{overflow:auto;max-height:70vh}#graph button{cursor:pointer}#graph svg{display:block}h1{line-height:1.2}table{border-collapse:collapse;width:100%}td,th{text-align:left;padding:.5rem;border-bottom:1px solid #ddd;vertical-align:top}dt{font-weight:600}dd{margin-bottom:1rem}dd,td{overflow-wrap:anywhere}.text-value{white-space:pre-wrap;overflow-wrap:anywhere}pre{white-space:pre-wrap;overflow-wrap:anywhere;background:#f4f5f7;padding:1rem}details{margin:1rem 0}summary{cursor:pointer;overflow-wrap:anywhere}pre[class],code[class]{white-space:pre-wrap;overflow-wrap:anywhere}code[class]{text-shadow:none}.flow-viewport{overflow:auto;max-height:65vh;border:1px solid #ddd;margin:1rem 0}.flow-viewport svg{max-width:none!important;display:block}.flow-toolbar{display:flex;gap:.5rem}.flow-viewport [role=button]{cursor:pointer}.flow-viewport [role=button]:focus{outline:2px solid #245a94}#flow-mermaid{max-height:60vh;overflow:auto}.context{color:#556}.comparison{display:grid;grid-template-columns:1fr 1fr;gap:1rem;min-width:0}.comparison>div{min-width:0}pre.diff-added{background:#e5f5e8}pre.diff-removed{background:#fbe7e7}.diff-context pre{color:#667}@media(max-width:700px){.comparison{grid-template-columns:1fr}}" :: Text)
    extraHead
  body_ $ do
    nav_ $ do
      a_ [href_ (inspectionLink selected [])] "Index"
      a_ [href_ (inspectionLink selected ["entities"])] "Entities"
      a_ [href_ (inspectionLink selected ["attributes"])] "Attributes"
      a_ [href_ (inspectionLink selected ["projections"])] "Projections"
      when full $ do
        a_ [href_ "/kb/"] "Views"
        a_ [href_ "/runs"] "Runs"
        a_ [href_ "/flows"] "Flows"
      case selected of Nothing -> mempty; Just _ -> a_ [href_ "/"] "Accepted KB"
    maybe mempty id banner
    h1_ (toHtml title)
    content

manifestoBody :: Maybe EvolutionId -> Text -> Html ()
manifestoBody selected body = do
  h2_ (maybe "Manifesto" (const "Draft manifesto") selected)
  div_ [style_ "white-space:pre-wrap;overflow-wrap:anywhere"] (toHtml body)

indexBody :: Maybe EvolutionId -> Either [Diagnostic] SnapshotInspection -> [EvolutionSummary] -> Html ()
indexBody selected snapshot summaries = do
  case snapshot of
    Right (SnapshotInspection _ _ _ _ RootDefinition{manifesto=purpose}) -> forM_ purpose (manifestoBody selected)
    Left _ -> mempty
  h2_ "Business model"
  p_ $ do
    a_ [href_ (inspectionLink selected ["entities"])] "Entities"
    " · identities and relationships"
  p_ $ do
    a_ [href_ (inspectionLink selected ["attributes"])] "Attributes"
    " · what is recorded about each entity"
  p_ $ do
    a_ [href_ (inspectionLink selected ["projections"])] "Projections"
    " · how those attributes are read together"
  h2_ "Evolutions"
  ul_ $ forM_ summaries $ \(EvolutionSummary (EvolutionWorkspace _ identity) (EvolutionName name) state) -> li_ $ do
    a_ [href_ (inspectionLink selected ["evolutions",Text.pack (evolutionIdName identity)])] (toHtml name)
    toHtml (" · " <> stateLabel state)
  case snapshot of
    Left diagnostics -> diagnosticsBody diagnostics
    Right (SnapshotInspection _ _ (Root root _ _ recipes) _ (RootDefinition{queries=queries,tools=tools})) -> do
      h2_ "Attributes"
      ul_ $ forM_ (V.rootSchema root) $ \(V.CheckedAttribute _ key card c) -> li_ $ do
        a_ [href_ (inspectionLink selected ["attributes",K.attributeKey key])] (toHtml (K.attributeKey key))
        toHtml (" · " ++ show card ++ " " ++ haskellType (rootType c))
      h2_ "Types"
      ul_ $ forM_ (typeNames root) $ \name ->
        li_ $ a_ [href_ (inspectionLink selected ["types",Text.pack name])] (toHtml name)
      h2_ "Queries"
      ul_ $ forM_ queries $ \(QueryDefinition name description _ _ _ _ _) -> li_ $ do
        a_ [href_ (inspectionLink selected ["queries",Text.pack name])] (toHtml name)
        toHtml (" · " ++ description)
      h2_ "Tools"
      ul_ $ forM_ tools $ \(ToolDefinition (MethodName name) description _ _ _) -> li_ $ do
        a_ [href_ (inspectionLink selected ["tools",Text.pack name])] (toHtml name)
        toHtml (" · " ++ description)
      h2_ "Recipes"
      ul_ $ forM_ recipes $ \(NamedRecipe (RecipeId name) recipe@(StoredRecipe _ _ contract _)) -> li_ $ do
        a_ [href_ (inspectionLink selected ["recipes",name])] (toHtml name)
        toHtml (case recipeDefinition recipe of OpenRecipe lifetime _ _ -> Text.pack (" · " ++ lifetimePrefix lifetime ++ "instructions"); ClosedRecipe lifetime _ -> Text.pack (" · " ++ lifetimePrefix lifetime ++ "flow"))
        let ordinary = case recipeDefinition recipe of OpenRecipe lifetime _ _ -> lifetime == Ordinary; ClosedRecipe lifetime _ -> lifetime == Ordinary
        when ordinary $ do
          toHtml (" · State: " :: Text)
          let typ = rootType contract
              fullName = haskellType typ
              label = case typ of
                Algebraic typeName [] _ -> Text.takeWhileEnd (/= '.') (Text.pack typeName)
                _ -> Text.pack fullName
          a_ [href_ (recipeTypeLink selected name fullName), title_ (Text.pack fullName)] (toHtml label)

diagnosticsBody :: [Diagnostic] -> Html ()
diagnosticsBody diagnostics = forM_ diagnostics $ \(Diagnostic _ _ message _) -> p_ (toHtml message)

typeNames :: V.CheckedVocabulary -> [String]
typeNames root = nub [haskellType t | V.CheckedAttribute _ _ _ contract <- V.rootSchema root,
  t@(Algebraic _ _ _) <- reachableTypes (rootType contract)]

assertionRows :: SnapshotInspection -> Either [Diagnostic] (V.CheckedVocabulary,[K.Assertion])
assertionRows (SnapshotInspection _ _ (Root root _ _ _) raw _) =
  either (Left . pure . errorDiagnostic "inspection.snapshot" . Text.unpack)
    (Right . (root,) . K.assertions) (parseSnapshot raw)

attributeLink :: Maybe EvolutionId -> K.AttributeId -> Html ()
attributeLink selected key = a_ [href_ (inspectionLink selected ["attributes",K.attributeKey key])] (toHtml (K.attributeKey key))

attributeDirectory :: Maybe EvolutionId -> V.CheckedVocabulary -> [K.Assertion] -> Html ()
attributeDirectory selected root rows = do
  let counts = Map.fromListWith (+) [(a,1 :: Int) | K.Assertion _ a _ <- rows]
  table_ $ do
    thead_ $ tr_ (th_ "Attribute" >> th_ "Cardinality" >> th_ "Value type" >> th_ "Assertions")
    tbody_ $ forM_ (V.rootSchema root) $ \(V.CheckedAttribute _ key card c) -> tr_ $ do
      td_ (attributeLink selected key)
      td_ (toHtml (show card))
      td_ $ case rootType c of
        t@(Algebraic _ _ _) -> let name = Text.pack (haskellType t)
          in a_ [href_ (inspectionLink selected ["types",name])] (toHtml name)
        t -> toHtml (haskellType t)
      td_ (toHtml (show (Map.findWithDefault 0 key counts)))

entityDirectory :: Maybe EvolutionId -> V.CheckedVocabulary -> [K.Assertion] -> Html ()
entityDirectory selected root rows = do
  let groups = Map.fromListWith (++) [(e,[(a,v)]) | K.Assertion e a v <- reverse rows]
  p_ [id_ "entity-count"] (toHtml (show (Map.size groups) ++ " entities"))
  label_ [for_ "entity-search",hidden_ "hidden"] "Filter entities"
  input_ [id_ "entity-search",type_ "search",placeholder_ "Filter by key, title or attribute",hidden_ "hidden"]
  table_ $ do
    thead_ $ tr_ (th_ "Entity" >> th_ "Title" >> th_ "Attributes")
    tbody_ [id_ "subjects"] $ forM_ (Map.toAscList groups) $ \(e,pairs) -> tr_ $ do
      td_ (entityLink selected (K.entityKey e))
      td_ (toHtml (fromMaybe "" (entityTitle root pairs)))
      td_ $ forM_ (nub (map fst pairs)) $ \a -> attributeLink selected a >> " "

referenceLabel :: K.AttributeId -> [K.ReferenceStep] -> Text
referenceLabel a steps = K.attributeKey a <> foldMap step steps
  where
    step (K.Field field) = "." <> field
    step (K.Position i) = "[" <> Text.pack (show i) <> "]"
    step K.SomeValue = ".Some"
    step (K.Alternative name) = "." <> name

relationships :: Bool -> Maybe EvolutionId -> K.EntityId -> [K.Assertion] -> Html ()
relationships graph selected focus rows = do
  let subjects = Map.fromList [(e,()) | K.Assertion e _ _ <- rows]
      edges = [(e,a,referenceLabel a path,target) | K.Assertion e a v <- rows,
                (path,target) <- K.referencePaths v]
      key = K.entityKey
      link e = inspectionLink selected ["entities",key e]
      present e = Map.member e subjects
      graphLink = inspectionLink selected ["entities",key focus,"graph"]
  if graph then do
    p_ $ "Centred on " >> entityLink selected (key focus)
    div_ [id_ "graph",data_ "focus" (key focus)] mempty
    -- Keep expansions within this exact snapshot, even if the draft changes.
    pre_ [id_ "graph-data",hidden_ "hidden"] $ toHtml $ Text.decodeUtf8 $ Lazy.toStrict $
      encode [(key e,link e,label,key t,link t,present t) | (e,_,label,t) <- edges]
  else p_ $ a_ [href_ graphLink] "Explore relationship graph"
  h2_ "References"
  let adjacent = filter (\(e,_,_,t) -> e == focus || t == focus) edges
  if null adjacent then p_ "No incoming or outgoing references." else
    table_ $ do
      thead_ $ tr_ (th_ "From" >> th_ "Via" >> th_ "To")
      tbody_ $ forM_ adjacent $ \(e,a,label,t) -> tr_ $ do
        td_ (entityLink selected (key e))
        td_ $ a_ [href_ (inspectionLink selected ["records",K.attributeKey a,key e])] (toHtml label)
        td_ $ entityLink selected (key t) >> unless (present t) " (absent)"


entityLink :: Maybe EvolutionId -> Text -> Html ()
entityLink selected entityKeyText = a_ [href_ (inspectionLink selected ["entities",entityKeyText])] (toHtml entityKeyText)

attributeBody :: Maybe EvolutionId -> V.CheckedAttribute -> [K.Assertion] -> Html ()
attributeBody selected (V.CheckedAttribute _ key _ contract) rows = do
  let pairs = [(K.entityKey e,v) | K.Assertion e a v <- rows,a == key]
  when (null pairs) (p_ "No current assertions.")
  table_ $ do
    thead_ $ tr_ (th_ "Entity" >> th_ "Value" >> th_ "Record")
    tbody_ $ forM_ pairs $ \(e,v) -> tr_ $ do
      td_ $ entityLink selected e
      td_ $ renderValue selected (contractShape contract) (K.valueJSON v)
      td_ $ a_ [href_ (inspectionLink selected ["records",K.attributeKey key,e])] "Details"

renderValue :: Maybe EvolutionId -> Shape -> Value -> Html ()
renderValue selected shape value = case (shape,value) of
  (Record fields,Object values) -> dl_ $ forM_ fields $ \(name,inner) -> do
    dt_ (toHtml name)
    dd_ $ maybe (toHtml ("Unavailable" :: Text)) (renderValue selected inner) (Keys.lookup (Key.fromString name) values)
  (List inner,Array values) -> ul_ $ forM_ (toList values) (li_ . renderValue selected inner)
  (Optional inner,Object fields) -> case Keys.lookup "value" fields of
    Just payload -> renderValue selected inner payload
    Nothing -> toHtml ("None" :: Text)
  (Union arms,Object fields) -> do
    let tag = fromMaybe "" (Keys.lookup "tag" fields >>= asText)
    toHtml tag
    case (lookup (Text.unpack tag) arms,Keys.lookup "value" fields) of
      (Just (Just inner),Just payload) -> renderValue selected inner payload
      _ -> mempty
  (Scalar (ExactScalar Contract.BlobRefScalar),_) ->
    either (const (toHtml (scalarText value))) (\fields -> renderValue selected fields value) (shapeOf sdkBlobRefType)
  (Scalar TextScalar,String text) -> span_ [class_ "text-value"] (toHtml text)
  (Scalar (ExactScalar Contract.EntityIdScalar),String identity) -> entityLink selected identity
  _ -> toHtml (scalarText value)

scalarText :: Value -> Text
scalarText (String value) = value
scalarText (Object fields) | Just (String "Some") <- Keys.lookup "tag" fields,
  Just value <- Keys.lookup "value" fields = scalarText value
scalarText value = Text.decodeUtf8 (Lazy.toStrict (encode value))
asText :: Value -> Maybe Text
asText (String value) = Just value
asText _ = Nothing

roles :: CheckedContract -> DataType -> [(Text,Text,Text,Affordance)]
roles root selected = [(field,role,description,affordance) |
  FieldRole record field assigned <- assignments, Algebraic name _ _ <- [selected], record == Text.pack name,
  RoleDecl role description affordance <- declarations, role == assigned]
  where SchemaMetadata declarations assignments = metadataOf root

typeBody :: (String -> Text) -> CheckedContract -> DataType -> Html ()
typeBody link root target = do
  let documents = typeFields (Text.pack (haskellType target)) (descriptionOf root)
  case target of
    Algebraic _ _ _ -> mempty
    UnitType -> p_ "No state fields."
    other -> p_ (typeReference link other)
  forM_ [constructors | Algebraic _ _ constructors <- [target]] $ \constructors ->
    forM_ constructors $ \(Constructor name fields) -> do
      h2_ (toHtml name)
      unless (null fields) $ table_ $ do
        thead_ $ tr_ $ th_ "Field" >> th_ "Type" >> th_ "Description"
        tbody_ $ forM_ fields $ \(field,typ) -> tr_ $ do
          td_ (toHtml (fromMaybe "value" field))
          td_ (typeReference link typ)
          td_ $ toHtml $ fromMaybe "" (field >>= (\f -> lookup (Text.pack f) documents))
  forM_ (roles root target) $ \(field,role,description,affordance) ->
    p_ (toHtml (field <> " · " <> role <> " (" <> affordanceLabel affordance <> ") · " <> description))

-- Documentation is taken from the checked contract, not parsed from source.
typeFields :: Text -> Contract.Description -> [(Text,Text)]
typeFields wanted description = case description of
  Contract.NamedDescription _ inner
    | Text.pack (haskellType (descriptionType description)) == wanted -> fields inner
    | otherwise -> typeFields wanted inner
  Contract.RecordDescription _ _ entries -> concat [typeFields wanted inner | Contract.FieldDescription _ _ inner <- entries]
  Contract.SumDescription cases -> concat [typeFields wanted inner | Contract.CaseDescription _ _ _ entries <- cases, Contract.FieldDescription _ _ inner <- entries]
  Contract.ListDescription inner -> typeFields wanted inner
  Contract.OptionalDescription inner -> typeFields wanted inner
  Contract.CheckedDescription _ inner -> typeFields wanted inner
  Contract.DocumentedDescription _ inner -> typeFields wanted inner
  _ -> []
  where
    fields (Contract.RecordDescription _ _ entries) = [(name,doc) | Contract.FieldDescription name doc _ <- entries]
    fields (Contract.SumDescription cases) = [(name,doc) | Contract.CaseDescription _ _ _ entries <- cases, Contract.FieldDescription name doc _ <- entries]
    fields (Contract.DocumentedDescription _ inner) = fields inner
    fields (Contract.CheckedDescription _ inner) = fields inner
    fields inner = typeFields wanted inner

historyBody :: Maybe EvolutionId -> ([RecordHistoryEntry],[Diagnostic]) -> Html ()
historyBody selected (entries,issues) = do
  h2_ "Retained changes by evolution ID"
  p_ "These are accepted changes to this selection. Direct edits and removed reports may leave gaps."
  unless (null issues) $ do
    p_ (strong_ "History is incomplete.")
    diagnosticsBody issues
  when (null entries) (p_ "No matching changes in readable reports.")
  forM_ entries $ \(RecordHistoryEntry evolution number origin (Rationale reason evidence) delta) -> section_ $ do
    let name = Text.pack (evolutionIdName evolution)
        position = Text.pack (show number)
        link = inspectionLink selected ["evolutions",name] <> "#step-" <> position
    h3_ $ a_ [href_ link] (toHtml (name <> " · " <> position <> " · " <> originLabel origin))
    p_ (toHtml reason)
    forM_ evidence (evidenceBody [])
    changeBody selected Nothing delta

changeBody :: Maybe EvolutionId -> Maybe [K.Assertion] -> AssertionChange -> Html ()
changeBody selected current delta = do
  let (label,row) = case delta of Asserted x -> ("Asserted",x); Withdrawn x -> ("Withdrawn",x)
      K.Assertion e a value = row
      name = K.attributeKey a
      entityKeyText = K.entityKey e
  h4_ $ do
    toHtml (label <> " " :: Text)
    entityLink selected entityKeyText
    " / "
    a_ [href_ (inspectionLink selected ["records",name,entityKeyText,"history"])] (toHtml name)
  when (maybe False (any (\(K.Assertion key attr _) -> e == key && a == attr)) current) $
    a_ [href_ (inspectionLink selected ["records",name,entityKeyText])] "Current values"
  -- The recorded tags survive retirement of both the attribute and its schema.
  maybe (toHtml (scalarText (K.valueJSON value))) display (decodeStrict' (K.valueBytes value))
  where
    display :: Value -> Html ()
    display (Array nodes) = case toList nodes of
      [String "ref",String key] -> entityLink selected key
      [String "scalar",_,_,String text] -> toHtml text
      [String "some",x] -> display x
      [String "none"] -> "None"
      [String "case",String tag] -> toHtml tag
      [String "case",String tag,x] -> toHtml tag >> " " >> display x
      [String "blob",x] -> display x
      [String "list",Array xs] -> ul_ (forM_ xs (li_ . display))
      [String "record",Array fields] -> dl_ $ forM_ fields $ \entry -> case entry of
        Array pair | [String key,x] <- toList pair -> dt_ (toHtml key) >> dd_ (display x)
        _ -> toHtml (scalarText entry)
      _ -> toHtml (scalarText (Array nodes))
    display x = toHtml (scalarText x)

evolutionBody :: Maybe EvolutionId -> Either [Diagnostic] SnapshotInspection -> EvolutionInspection -> [(EvidenceRef,Either [Diagnostic] ())] -> Html ()
evolutionBody _ _ (UnreadableReport (EvolutionSummary _ (EvolutionName name) state) diagnostics) _ = do
  h2_ (toHtml name)
  p_ (toHtml (stateLabel state))
  h3_ (if state == Accepted then "Archived report unavailable" else "Saved candidate unavailable")
  diagnosticsBody diagnostics
evolutionBody selected snapshot (EvolutionInspection manifest@(WorkspaceManifest _ _ base _ explanation state _) source report changes) references = do
  p_ (toHtml explanation)
  p_ (toHtml (stateLabel state <> " · base " <> Text.pack (revisionName base)))
  forM_ (provenanceText manifest) (p_ . toHtml)
  p_ $ case source of
    RejectedScope -> "Saved proposal failed scope validation. Record links use the last successful check when available."
    SavedCapture -> "Source and report: saved capture."
    RetainedCapture Nothing -> "Archived report. Retained target unavailable."
    RetainedCapture (Just _) -> "Archived report. Only recorded paths compared with retained target."
    LiveWorkspace -> "Source: live workspace; no checked candidate."
  h2_ "Steps"
  case report of
    Nothing -> p_ "No checked step report."
    Just (EvolutionReport plugins steps scope _) -> do
      let (reviewed,unclaimed) = reviewScope scope
          renderEffect effect = do
            h4_ (toHtml (show (fmap relativeName (effectClaim effect))))
            forM_ (effectPlugin plugins effect) $ \(PluginChange _ old new _) ->
              comparison (originBody <$> old) (originBody <$> new)
            ul_ $ forM_ (effectPaths plugins effect) $ \path ->
              li_ (a_ [href_ ("#" <> anchor path)] (toHtml path))
      forM_ (zip3 [1 :: Int ..] steps reviewed) $ \(number,SnapshotStep origin (Rationale why evidence) changed,(effects,unmatched)) ->
        section_ [id_ ("step-" <> Text.pack (show number))] $ do
          h3_ (toHtml (Text.pack (show number) <> " · " <> originLabel origin))
          p_ (toHtml why)
          forM_ evidence (evidenceBody references)
          forM_ effects renderEffect
          forM_ unmatched $ \claim -> p_ (toHtml ("Unmatched declaration: " ++ show (fmap relativeName claim)))
          when (null changed && null effects && null unmatched) (p_ "No changes.")
          forM_ changed $ \change -> case change of
            KnowledgeChange delta -> changeBody selected (snd <$> either (const Nothing) Just (snapshot >>= assertionRows)) delta
            SnapshotRecipeChange (RecipeId name) before after -> h4_ (toHtml ("Recipe " <> name)) >> comparison (recipeBody selected <$> before) (recipeBody selected <$> after)
      unless (null unclaimed) $ do
        h3_ "Unclaimed changes"
        forM_ unclaimed renderEffect
  h2_ "Source changes"
  if null changes then p_ "No source changes." else forM_ changes $ \delta -> do
    let path = deltaPath delta
        name = relativeName path
        (before,after) = case delta of
          Added _ new -> (Nothing,Just new)
          Removed _ old -> (Just old,Nothing)
          Modified _ old new -> (Just old,Just new)
        size = maybe "absent" (\bytes -> show (Bytes.length bytes) ++ " bytes")
        decode bytes | Bytes.elem 0 bytes = Nothing
                     | otherwise = either (const Nothing) Just (Text.decodeUtf8' bytes)
    details_ [id_ (anchor name)] $ do
      summary_ $ do
        toHtml name
        case source of
          RetainedCapture (Just drift) | path `elem` drift -> strong_ " · retained target differs"
          _ -> pure ()
      case (traverse decode before,traverse decode after) of
        (Just old,Just new) -> sourceDiff (any (\ext -> Text.isSuffixOf ext (Text.pack name)) [".hs",".lhs"]) old new
        _ -> p_ (toHtml ("Binary file: " ++ size before ++ " → " ++ size after))
  where
    anchors = Map.fromList [(relativeName (deltaPath delta),"source-" <> Text.pack (show n)) | (n,delta) <- zip [1 :: Int ..] changes]
    anchor path = Map.findWithDefault "unknown-source" path anchors

evidenceBody :: [(EvidenceRef,Either [Diagnostic] ())] -> EvidenceRef -> Html ()
evidenceBody resolved ref@(EvidenceRef producer instanceName source references) = details_ $ do
  summary_ "Evidence"
  dl_ $ do
    dt_ "Producer"; dd_ (toHtml producer)
    dt_ "Instance"; dd_ (toHtml instanceName)
    dt_ "Source"; dd_ $ case lookup ref resolved of
      Just (Right ()) -> a_ [href_ (inspectionLink Nothing ["evidence",producer,instanceName,source])] (toHtml source)
      Just (Left diagnostics) -> toHtml source >> diagnosticsBody diagnostics
      Nothing -> toHtml source
    dt_ "References"; dd_ $ ul_ $ forM_ references (li_ . toHtml)

recipeBody :: Maybe EvolutionId -> RecordedRecipe -> Html ()
recipeBody selected (RecordedRecipe definition (RecordedValue shape value)) = do
  case definition of
    OpenRecipe lifetime instructions stateType -> do
      case lifetime of Ordinary -> pure (); Interactive _ -> p_ "Interactive"
      expandableText instructions
      p_ (toHtml ("State type: " <> Text.pack stateType))
    ClosedRecipe lifetime (FlowEntryRef flow) -> p_ (toHtml (Text.pack (lifetimePrefix lifetime) <> "flow: " <> flow))
  h5_ "State"
  renderValue selected shape value

comparison :: Maybe (Html ()) -> Maybe (Html ()) -> Html ()
comparison before after = div_ [class_ "comparison"] $ do
  div_ $ h4_ "Before" >> fromMaybe (p_ "Absent") before
  div_ $ h4_ "After" >> fromMaybe (p_ "Absent") after

sourceDiff :: Bool -> Maybe Text -> Maybe Text -> Html ()
sourceDiff hs Nothing (Just after) = h4_ "Added file" >> pre_ [class_ "diff-added"] (sourceCode hs after)
sourceDiff hs (Just before) Nothing = h4_ "Removed file" >> pre_ [class_ "diff-removed"] (sourceCode hs before)
sourceDiff hs (Just before) (Just after) = do
  -- Keep line endings in the comparison so a missing final newline is visible.
  forM_ (getGroupedDiff (Text.splitOn "\n" before) (Text.splitOn "\n" after)) $ \chunk -> case chunk of
    First removed -> pre_ [class_ "diff-removed"] (sourceCode hs (Text.unlines (map ("- " <>) removed)))
    Second added -> pre_ [class_ "diff-added"] (sourceCode hs (Text.unlines (map ("+ " <>) added)))
    Both unchanged _ -> details_ [class_ "diff-context"] $ do
      summary_ (toHtml (Text.pack (show (length unchanged)) <> " unchanged lines"))
      pre_ (sourceCode hs (Text.unlines unchanged))
sourceDiff _ Nothing Nothing = mempty

sourceCode :: Bool -> Text -> Html ()
sourceCode True text = code_ [class_ "language-haskell"] (toHtml text)
sourceCode False text = toHtml text

declarationBody :: Maybe EvolutionId -> SnapshotInspection -> DeclarationInspection -> Html ()
declarationBody selected (SnapshotInspection _ _ (Root root _ _ _) _ _) declaration = case declaration of
  PluginInspection plugin fingerprint origin connectors -> do
    originBody origin
    let PackageIdentity hash = fingerprint
    dl_ $ do dt_ "Package identity"; dd_ (toHtml hash)
    forM_ connectors $ \(ConnectorDeclarationInspection (ConnectorTypeName kind) connectorKind contracts methods instances) -> do
      h2_ (toHtml kind)
      p_ (case connectorKind of SourceKind -> "Source connector"; SinkKind -> "Sink connector"; EventKind -> "Event connector"; LiveKind -> "Live query connector")
      dl_ $ forM_ contracts $ \(role,contract) -> do
        dt_ (toHtml (Text.replace ":" " · " (Text.pack role)))
        dd_ (typeReference (pluginTypeLink selected (Text.pack (pluginNameText plugin)) (Text.pack kind) (Text.pack role)) (rootType contract))
      unless (null methods) $ do
        h3_ (case connectorKind of EventKind -> "Events"; LiveKind -> "Live queries"; _ -> "Captured methods")
        dl_ $ forM_ methods $ \(MethodName method,description) -> dt_ (toHtml method) >> dd_ (toHtml description)
      unless (null instances) $ do
        h3_ "Configured instances"
        forM_ instances $ \(ConnectorName name,BindingName binding,CheckedValue _ value) -> do
          h4_ (toHtml name)
          p_ $ toHtml ("Binding: " ++ binding)
          case lookup "configuration" contracts of
            Just contract -> renderValue selected (contractShape contract) value
            Nothing -> mempty
          when (connectorKind == SourceKind) $ p_ $ a_ [href_ (inspectionLink Nothing ["connectors",Text.pack (pluginNameText plugin),Text.pack name])] "Local evidence"
  OutputInspection (OutputDefinition name description query (SinkReference plugin (ConnectorName instanceName) (MethodName method))) (QueryDescriptor _ _ input output) -> do
    p_ (toHtml description)
    dl_ $ do
      dt_ "Renderer"; dd_ $ a_ [href_ (inspectionLink selected ["queries",Text.pack query])] (toHtml query)
      dt_ "Input"; dd_ (typeReference (outputTypeLink selected name "input") (rootType input))
      dt_ "Result"; dd_ (typeReference (outputTypeLink selected name "result") (rootType output))
      dt_ "Sink"; dd_ $ do
        a_ [href_ (inspectionLink selected ["plugins",Text.pack (pluginNameText plugin)])] (toHtml (pluginNameText plugin))
        toHtml (" / " ++ instanceName ++ " / " ++ method)
  QueryInspection (QueryDefinition _ _ implementation _ _ _ _) (QueryDescriptor _ description input output) source result -> do
    p_ (toHtml description)
    signature input output
    implementationBody implementation source
    case result of
      Nothing -> p_ "Add an input parameter to the URL to run this query."
      Just value -> h2_ "Result" >> renderValue selected (contractShape output) value
  ToolInspection (ToolDefinition _ _ _ _ implementation) (ToolDescriptor _ description input output) model source -> do
    p_ (toHtml description)
    signature input output
    h2_ "Model"
    case model of
      Nothing -> p_ "No model configured."
      Just (ModelConfiguration provider modelName credential) -> dl_ $ do
        dt_ "Provider"; dd_ $ toHtml (case provider of OpenAI -> "OpenAI" :: Text; Anthropic -> "Anthropic")
        dt_ "Model"; dd_ (toHtml modelName)
        dt_ "Secret reference"; dd_ (toHtml (secretNameText credential))
    implementationBody implementation source
  RecipeInspection name recipe@(StoredRecipe _ stateType contract (CheckedValue _ state)) flow -> do
    case recipeDefinition recipe of
      OpenRecipe _ instructions _ -> h2_ "Instructions" >> expandableText instructions
      ClosedRecipe _ (FlowEntryRef entry) -> do
        h2_ "Flow"
        p_ (toHtml entry)
        forM_ flow $ \diagram -> do
          div_ [id_ "recipe-flow"] mempty
          details_ [id_ "flow-source", open_ ""] $ do
            summary_ "Mermaid source"
            pre_ [id_ "flow-mermaid"] (toHtml diagram)
    case recipeDefinition recipe of
      ClosedRecipe (Interactive _) _ -> p_ "Progress belongs to each interactive instance."
      OpenRecipe (Interactive _) _ _ -> p_ "Progress belongs to each interactive instance."
      _ -> do
        h2_ "State type"
        a_ [href_ (recipeTypeLink selected name (haskellType (rootType contract)))] (toHtml stateType)
        h2_ "Current saved state"
        if contractShape contract == Record [] then p_ "No state fields." else
          details_ $ do
            summary_ "State"
            renderValue selected (contractShape contract) state
  where
    names = typeNames root
    typeLink :: String -> Html ()
    typeLink name = if name `elem` names
      then a_ [href_ (inspectionLink selected ["types",Text.pack name])] (toHtml name)
      else code_ (toHtml name)
    signature :: CheckedContract -> CheckedContract -> Html ()
    signature input output = dl_ $ do
      dt_ "Input"; dd_ (typeLink (haskellType (rootType input)))
      dt_ "Result"; dd_ (typeLink (haskellType (rootType output)))

implementationBody :: String -> ImplementationSource -> Html ()
implementationBody implementation (ImplementationSource name contents) = do
  h2_ "Implementation"
  p_ (toHtml implementation)
  h3_ (toHtml name)
  case contents of
    Just text -> pre_ $ code_ [class_ "language-haskell"] (toHtml text)
    Nothing -> p_ "This module is supplied by a dependency; its source is not in the captured KB."

expandableText :: Text -> Html ()
expandableText text
  | Text.length text <= 240 = pre_ (toHtml text)
  | otherwise = details_ [class_ "prompt"] $ do
      summary_ (toHtml (Text.take 240 text <> "…"))
      pre_ (toHtml text)

recipeTypeLink :: Maybe EvolutionId -> Text -> String -> Text
recipeTypeLink selected recipeName name = inspectionLink selected ["recipes",recipeName,"types",Text.pack name]

typeReference :: (String -> Text) -> DataType -> Html ()
typeReference link typ = case typ of
  Algebraic _ _ _ -> a_ [href_ (link (haskellType typ))] (toHtml (haskellType typ))
  ListType inner -> toHtml ("[" :: Text) >> typeReference link inner >> toHtml ("]" :: Text)
  OptionalType inner -> toHtml ("Maybe (" :: Text) >> typeReference link inner >> toHtml (")" :: Text)
  _ -> toHtml (haskellType typ)

localRoute :: InspectionRoute -> Bool
localRoute ConnectorPage{} = True
localRoute EvidencePage{} = True
localRoute CaptureTypePage{} = True
localRoute _ = False

connectorFor :: LocalInspection -> Text -> Text -> Either [Diagnostic] ConnectorInspection
connectorFor (LocalInspection result _ _) plugin name = do
  connectors <- result
  case [c | c <- connectors, Text.pack (pluginNameText c.plugin) == plugin,
    let ConnectorName actual = c.name, Text.pack actual == name] of
    [c] -> Right c
    _ -> Left [errorDiagnostic "inspection.unknown" "Unknown source connector instance"]

localNotice :: Html ()
localNotice = p_ [class_ "context"] "Local capture · accepted connector configuration"

connectorLink :: ConnectorInspection -> Text
connectorLink c = let ConnectorName name = c.name
  in inspectionLink Nothing ["connectors",Text.pack (pluginNameText c.plugin),Text.pack name]

captureTypeLink :: ConnectorInspection -> Text -> String -> Text
captureTypeLink c role name = connectorLink c <> "/types/" <> role <> "/" <> Text.decodeUtf8 (urlEncode True (Text.encodeUtf8 (Text.pack name)))

itemLink :: ConnectorInspection -> Text -> Text
itemLink c key = let ConnectorName name = c.name
  in inspectionLink Nothing ["evidence",Text.pack (pluginNameText c.plugin),Text.pack name,key]

capturePayload :: ConnectorInspection -> CheckedContract
capturePayload c = either (const c.payloadContract) (\index -> index.payloadContract) c.capture

localIndex :: LocalInspection -> Html ()
localIndex (LocalInspection result _ _) = do
  h2_ "Connectors"
  localNotice
  case result of
    Left diagnostics -> diagnosticsBody diagnostics
    Right [] -> p_ "No source connectors configured."
    Right connectors -> ul_ $ forM_ connectors $ \c -> li_ $ do
      let ConnectorName name = c.name; ConnectorTypeName kind = c.kind
      a_ [href_ (connectorLink c)] (toHtml (pluginNameText c.plugin ++ " / " ++ name))
      toHtml (" · " ++ kind)
      case c.capture of
        Left diagnostics -> diagnosticsBody diagnostics
        Right index -> fetchSummaryBody False index.latest

fetchSummaryBody :: Bool -> FetchSummary -> Html ()
fetchSummaryBody detailed (FetchSummary (FetchId identity) time added updated removed options) = do
  p_ (toHtml (time ++ " · " ++ show added ++ " added · " ++ show updated ++ " updated · " ++ show removed ++ " removed"))
  if detailed then do
    p_ (toHtml ("Fetch: " ++ identity))
    h3_ "Supplied options"
    maybe (p_ "None supplied.") (pre_ . toHtml) options
  else mempty

connectorBody :: ConnectorInspection -> Html ()
connectorBody c = do
  localNotice
  let ConnectorTypeName kind = c.kind; BindingName binding = c.binding; PackageIdentity identity = c.package
  dl_ $ do
    dt_ "Connector type"; dd_ (toHtml kind)
    dt_ "Binding"; dd_ (toHtml binding)
    dt_ "Producer package"; dd_ (toHtml identity)
  h2_ "Configuration"
  let CheckedValue _ configuration = c.configuration
  renderValue Nothing (contractShape c.configurationContract) configuration
  h2_ "Payload type"
  let name = haskellType (rootType (capturePayload c))
  a_ [href_ (captureTypeLink c "payload" name)] (toHtml name)
  h2_ "Latest fetch"
  case c.capture of
    Left diagnostics -> diagnosticsBody diagnostics
    Right index -> do
      fetchSummaryBody True index.latest
      forM_ index.report $ \(FetchReport contract (CheckedValue _ value)) -> do
        h2_ "Fetch report"
        let reportType = haskellType (rootType contract)
        p_ $ a_ [href_ (captureTypeLink c "report" reportType)] (toHtml reportType)
        renderValue Nothing (contractShape contract) value
      h2_ "Evidence"
      if Map.null index.items then p_ "No captured items." else table_ $ do
        thead_ $ tr_ $ th_ "Item" >> th_ "Fingerprint" >> th_ "Payload"
        tbody_ $ forM_ (Map.toAscList index.items) $ \(key,Evidence (EvidenceFingerprint fingerprint) _ payload) -> tr_ $ do
          td_ $ a_ [href_ (itemLink c key)] (toHtml key)
          td_ (toHtml fingerprint)
          td_ (toHtml (case payload of Available _ -> "Available" :: Text; Truncated -> "Truncated"))

evidenceItemBody :: ConnectorInspection -> EvidenceItemInspection -> Html ()
evidenceItemBody c (EvidenceItemInspection (EvidenceId key) (Evidence (EvidenceFingerprint fingerprint) refs payload) blobs) = do
  localNotice
  p_ $ a_ [href_ (connectorLink c)] "Connector and latest fetch"
  h2_ (toHtml key)
  dl_ $ do
    dt_ "Fingerprint"; dd_ (toHtml fingerprint)
    dt_ "Source references"; dd_ $ ul_ $ forM_ refs (li_ . toHtml)
  h2_ "Payload"
  case payload of
    Truncated -> p_ "Payload no longer retained locally."
    Available (CheckedValue _ value) -> renderValue Nothing (contractShape (capturePayload c)) value
  unless (null blobs) $ do
    h2_ "Blobs"
    forM_ blobs $ \(BlobRef digest size media name) -> dl_ $ do
      dt_ "Name"; dd_ (toHtml (fromMaybe "Unnamed" name))
      dt_ "Bytes"; dd_ (toHtml (show size))
      dt_ "Media type"; dd_ (toHtml media)
      dt_ "SHA-256"; dd_ (toHtml digest)

pluginTypeLink :: Maybe EvolutionId -> Text -> Text -> Text -> String -> Text
pluginTypeLink selected plugin kind role name = inspectionLink selected ["plugins",plugin,"types",kind,role,Text.pack name]

outputTypeLink :: Maybe EvolutionId -> String -> Text -> String -> Text
outputTypeLink selected output role name = inspectionLink selected ["outputs",Text.pack output,"types",role,Text.pack name]

originBody :: PluginOrigin -> Html ()
originBody (PluginOrigin repository path revision) = dl_ $ do
  dt_ "Repository"; dd_ $ toHtml $ case repository of
    LocalRepository scope -> scopePath scope
    RemoteRepository url -> gitUrlText url
  dt_ "Package path"; dd_ $ toHtml $ case path of WholeTree -> "."; Subtree p -> relativeName p
  dt_ "Pinned revision"; dd_ (toHtml (revisionName revision))

catalogueIndex :: Maybe EvolutionId -> Either [Diagnostic] SnapshotInspection -> CatalogueInspection -> Html ()
catalogueIndex selected snapshot (CatalogueInspection configuration) = do
  h2_ "Plugins"
  case configuration of
    Left diagnostics -> diagnosticsBody diagnostics
    Right (ConfigurationInspection plugins) -> do
      ul_ $ forM_ plugins $ \(plugin,_) -> li_ $
        a_ [href_ (inspectionLink selected ["plugins",Text.pack (pluginNameText plugin)])] (toHtml (pluginNameText plugin))
  case snapshot of
    Right (SnapshotInspection _ _ _ _ (RootDefinition{outputs=outputs})) -> do
      h2_ "Outputs"
      ul_ $ forM_ outputs $ \(OutputDefinition name description _ _) -> li_ $ do
        a_ [href_ (inspectionLink selected ["outputs",Text.pack name])] (toHtml name)
        toHtml (" · " ++ description)
    Left _ -> mempty

lifetimePrefix :: Lifetime -> String
lifetimePrefix Ordinary = ""
lifetimePrefix (Interactive _) = "Interactive "

type Catalogue = [ProjectionDescriptor]

projectionLink :: Maybe EvolutionId -> Text -> Html ()
projectionLink selected name = a_ [href_ (inspectionLink selected ["projections",name])] (toHtml name)

projectionIndex :: Maybe EvolutionId -> V.CheckedVocabulary -> Maybe K.Knowledge -> Catalogue -> Html ()
projectionIndex selected root facts entries = do
  p_ "A projection selects entities and reads their attributes. One entity can appear in several projections."
  when (null entries) (p_ "No projections registered in kb.dhall.")
  forM_ entries $ \(ProjectionDescriptor name binding plan _) -> do
    h2_ (projectionLink selected name)
    code_ (toHtml binding)
    let P.ProjectionDescription selector _ = P.description plan
    div_ ("Select " >> selectionBody selected root selector)
    coverageSummary facts plan

projectionBody :: Maybe EvolutionId -> V.CheckedVocabulary -> Text -> P.CheckedProjection -> CheckedContract -> ProjectionRead -> Html ()
projectionBody selected root binding plan output records = do
  let P.ProjectionDescription selector fields = P.description plan
      unavailable issues = p_ "Projected records unavailable." >> diagnosticsBody issues
  code_ (toHtml binding)
  details_ $ do
    summary_ "Selection and inputs"
    h3_ "Selection"
    div_ (selectionBody selected root selector)
    h3_ "Inputs"
    inputTree selected fields
  case records of
    Nothing -> p_ "Projected records unavailable."
    Just (Left issues) -> unavailable issues
    Just (Right (warnings,ProjectionReport rows missing count)) -> do
      unless (null warnings) (diagnosticsBody warnings)
      case rows of
        Left issues -> unavailable issues
        Right values -> do
          h2_ (toHtml ("Projected records (" ++ show (length values) ++ ")"))
          if null values then
            if null missing then p_ "No entities selected." else p_ "All selected entities are missing required inputs."
          else projectedTable selected (contractShape output) values
      unless (null missing) $ do
        h2_ (toHtml ("Incomplete (" ++ show (length missing) ++ ")"))
        table_ $ do
          thead_ $ tr_ (th_ "Entity" >> th_ "Missing inputs")
          tbody_ $ forM_ missing $ \(key,pairs) -> tr_ $ do
            td_ (entityLink selected (K.entityKey key))
            td_ (missingInputs selected pairs)
      computedInputs count

projectedTable :: Maybe EvolutionId -> Shape -> [(K.EntityId,CheckedValue)] -> Html ()
projectedTable selected shape rows = table_ $ do
  thead_ $ tr_ $ do
    th_ "Entity"
    case shape of
      Record fields -> forM_ fields (th_ . toHtml . fst)
      _ -> th_ "Value"
  tbody_ $ forM_ rows $ \(key,CheckedValue _ value) -> tr_ $ do
    td_ (entityLink selected (K.entityKey key))
    case (shape,value) of
      (Record fields,Object values) -> forM_ fields $ \(name,inner) ->
        td_ $ maybe "Unavailable" (renderValue selected inner) (Keys.lookup (Key.fromString name) values)
      _ -> td_ (renderValue selected shape value)

computedInputs :: Natural -> Html ()
computedInputs 0 = pure ()
computedInputs 1 = p_ "1 computed input"
computedInputs count = p_ (toHtml (show count ++ " computed inputs"))

coverageSummary :: Maybe K.Knowledge -> P.CheckedProjection -> Html ()
coverageSummary facts plan = do
  forM_ facts $ \k -> do
    let matches = P.selectedCoverage k plan
        complete = length [() | (_,P.Coverage P.Complete _) <- matches]
    p_ $ toHtml (show (length matches) ++ " selected · " ++ show complete ++ " complete · " ++
      show (length matches - complete) ++ " incomplete")
    computedInputs (P.opaqueCount plan)

missingInputs :: Foldable f => Maybe EvolutionId -> f P.Missing -> Html ()
missingInputs selected missing = forM_ missing $ \(P.Missing key attribute) -> div_ $ do
  entityLink selected (K.entityKey key)
  " · "
  attributeLink selected attribute

coverageCells :: Maybe EvolutionId -> P.Coverage -> Html ()
coverageCells selected (P.Coverage status count) = do
  td_ $ do
    case status of
      P.Complete -> "Complete"
      P.Incomplete _ -> "Incomplete"
      P.Outside -> "Outside"
    computedInputs count
  td_ $ case status of
    P.Incomplete missing -> missingInputs selected missing
    _ -> "—"

selectionBody :: Maybe EvolutionId -> V.CheckedVocabulary -> P.Selection -> Html ()
selectionBody selected root selector = case selector of
  P.AllSubjects -> "all asserted entities"
  P.Present a -> "entities with " >> attributeLink selected a
  P.Equals a v -> do
    attributeLink selected a
    " = "
    case V.lookupAttribute a root of
      Just (V.CheckedAttribute _ _ _ c) -> renderValue selected (contractShape c) (K.valueJSON v)
      Nothing -> code_ (toHtml (scalarText (K.valueJSON v)))
  P.Both l r -> selectionBody selected root l >> " and " >> selectionBody selected root r

inputTree :: Maybe EvolutionId -> [P.Input] -> Html ()
inputTree selected fields = ol_ $ forM_ fields $ \field -> li_ $ case field of
  P.Subject -> "Entity key"
  P.Required a -> "Required · " >> attributeLink selected a
  P.Optional a -> "Optional · " >> attributeLink selected a
  P.ManyValues a -> "All values · " >> attributeLink selected a
  P.Through a nested -> "Follow · " >> attributeLink selected a >> inputTree selected nested
  P.Computed -> "Computed"

attributeUses :: Maybe EvolutionId -> K.AttributeId -> Catalogue -> Html ()
attributeUses selected key entries = do
  let uses = [(name,path) | ProjectionDescriptor name _ plan _ <- entries,path <- inputPaths plan,last path == key]
  when (null uses) (p_ "No declared uses.")
  forM_ uses $ \(name,path) -> p_ $ do
    projectionLink selected name
    forM_ path $ \a -> " → " >> attributeLink selected a

entityUses :: Maybe EvolutionId -> K.Knowledge -> K.EntityId -> Catalogue -> Html ()
entityUses selected k key entries = do
  let matches = [(name,status) | ProjectionDescriptor name _ plan _ <- entries,let status = P.coverage k plan key,P.availability status /= P.Outside]
  if null matches then p_ "No registered projections select this entity." else table_ $ do
    thead_ $ tr_ (th_ "Projection" >> th_ "Declared inputs" >> th_ "Missing")
    tbody_ $ forM_ matches $ \(name,status) -> tr_ $ do
      td_ (projectionLink selected name)
      coverageCells selected status
