{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.RootStore (runRootStore, readDefinition) where

import Control.Monad (unless, forM)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString as Bytes
import Data.Foldable (toList)
import Data.List (nub, sort, isPrefixOf, isSuffixOf, stripPrefix)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Kyyn.Domain.StoragePath (encodeComponent)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Contract
import qualified Kyyn.Domain.Recipe as Value
import qualified Kyyn.Porcelain.Protocol.AssertionStore as Store
import qualified Kyyn.Types.Assertion as K
import Kyyn.Domain.Vocabulary (CheckedVocabulary, vocabularyId, lookupAttribute)
import Kyyn.Porcelain.Protocol.RecipePersistence (encodeStoredRecipes, decodeRecipes, decodeStoredRecipes)
import Kyyn.Domain.DataType (Shape(..), ScalarKind(..))
import Kyyn.Domain.Diagnostic (Diagnostic(..), DiagnosticLocation(..), errorDiagnostic)
import Kyyn.Domain.Path (RelativePath, relativePath, relativeName)
import Kyyn.Domain.Root
import Kyyn.Domain.Model (ModelConfiguration)
import Kyyn.Domain.View (ViewDefinition)
import Kyyn.Domain.Query (QueryDefinition(..), QueryDescriptor(..))
import Kyyn.Domain.Output (OutputDefinition(..), SinkReference(..))
import Kyyn.Domain.Tool (ToolDefinition(..))
import Kyyn.Domain.Plugin (methodName, qualifiedTypeName, pluginName, connectorName)
import Kyyn.Domain.Example (Example(..), ExampleRequirement(..))
import Kyyn.Domain.FileTree
import qualified Kyyn.Plumbing.Capability.DhallHandling as Dhall
import Kyyn.Porcelain.Capability.RootStore (RootStore(..))
import Kyyn.Porcelain.Protocol.Views (readViews)
import Kyyn.Porcelain.Protocol.ModelConfiguration (readModelConfiguration)
import Kyyn.Porcelain.Interpreter.MandateEvaluation (registration)
import Kyyn.Porcelain.Validated (validatedValue)

runRootStore :: Dhall.DhallHandling :> es => Eff (RootStore : es) a -> Eff es a
runRootStore = interpret $ \_ -> \case
  ReadViews tree -> readViews tree
  ReadRootRecipes tree -> decodeRecipes (lookup recipesLocation (files tree))
  ReadRecipeStates definitions tree -> decodeStoredRecipes definitions tree
  EncodeRootRecipes recipes -> encodeStoredRecipes recipes
  SameDocumentValue path before after
    | ".dhall" `isSuffixOf` relativeName path, Right old <- Text.decodeUtf8' before, Right new <- Text.decodeUtf8' after -> do
        first <- Dhall.inferValue old
        second <- Dhall.inferValue new
        pure (case (first, second) of (Right left, Right right) -> left == right; _ -> False)
    | otherwise -> pure False
  CheckRecipeValue contract value -> runExceptT $ do
    _ <- ExceptT (Dhall.encodeValue (contractShape contract) value)
    pure (CheckedValue (contractId contract) value)
  ReadRootDefinition code -> runExceptT $ do
    (definition,_,_) <- decodeDefinition True code
    pure definition
  CheckRootValue selected value -> pure $ do
    _ <- Store.decodeSnapshot selected value
    pure (CheckedValue (vocabularyId selected) value)
  MaterializeRoot contract code checked -> runExceptT (materialize contract code checked)
  LoadRootValueForChecking (Root selected snapshot _ _) -> pure $ do
    checked <- Store.loadChecked selected snapshot
    CheckedValue (vocabularyId selected) <$> Store.encodeSnapshot selected checked
  ReadAttribute checked key -> pure $ do
    let Root selected snapshot _ _ = validatedValue checked
    _ <- maybe (Left [errorDiagnostic "attribute.unknown" (Text.unpack (K.attributeKey key))]) Right (lookupAttribute key selected)
    k <- Store.checkedKnowledge <$> Store.loadChecked selected snapshot
    pure [(e,v) | K.Assertion e a v <- K.assertions k, a == key]
  ReadEntity checked key -> pure $ do
    let Root selected snapshot _ _ = validatedValue checked
    k <- Store.checkedKnowledge <$> Store.loadChecked selected snapshot
    pure [(a,v) | K.Assertion e a v <- K.assertions k, e == key]
  ReadExamples (Root _ _ code _) descriptors -> runExceptT (loadExamples code descriptors)
  EncodeExample example -> runExceptT (saveExample example)
  ExportRootFiles checked -> runExceptT $ do
    let Root _ assertionFiles code recipes = validatedValue checked
    recipeFiles <- ExceptT (encodeStoredRecipes recipes)
    liftChecked (fileTree (files recipeFiles ++ files assertionFiles ++ files code))

-- Decode the whole definition once for consumers that compare registrations.
readDefinition :: Dhall.DhallHandling :> es
  => FileTree -> Result es (RootDefinition, [ViewDefinition], Maybe ModelConfiguration)
readDefinition = decodeDefinition False

-- Evolution scope comparisons must refuse governed sources until they
-- include policy changes and provenance. Accepted reads can open them.
decodeDefinition :: Dhall.DhallHandling :> es
  => Bool -> FileTree -> Result es (RootDefinition, [ViewDefinition], Maybe ModelConfiguration)
decodeDefinition allowPolicy code = do
    (manifest,manifestSource) <- do
      path <- liftChecked (relativePath "kb.dhall")
      bytes <- maybe (problem "Missing kb.dhall") pure (lookup path (files code))
      source <- liftChecked (either (Left . show) Right (Text.decodeUtf8' bytes))
      inferred@(_,value) <- ExceptT (Dhall.inferValue source)
      policy <- ExceptT (pure (registration inferred))
      ensure (allowPolicy || policy == Nothing) "Governed evolution changes are not yet supported"
      fields <- record value
      ensure (not (Keys.member "schemaType" fields))
        "kb.dhall contains schemaType from before typed assertions. Convert this KB by hand. See ‘Convert an existing KB’ in kyyn-v2 guide."
      let unexpected = [Key.toString key | key <- Keys.keys fields, key `notElem`
            ["attributes","projections","mandates","schemaMetadata","validator","queries","tools","outputs","views","model"]]
      ensure (null unexpected) ("Unexpected kb.dhall fields: " ++ unwords unexpected)
      ensure (Keys.member "tools" fields)
        "Missing kb.dhall field tools. If this KB has no tools, include tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }"
      _ <- ExceptT (Dhall.decodeValue (Record ([("attributes",List (Scalar TextScalar))] ++ [(name, Scalar TextScalar) | name <- ["schemaMetadata", "validator"]] ++
        [("queries", List (Record [(name, Scalar TextScalar) | name <-
          ["name", "description", "implementation", "inputType", "inputMetadata", "resultType", "resultMetadata"]])),
         ("tools", List (Record [(name, Scalar TextScalar) | name <-
          ["name", "description", "implementation", "inputType", "resultType"]]))]))
          ("(" <> source <> ").{attributes,schemaMetadata,validator,queries,tools}"))
      pure (fields,source)
    model <- ExceptT (readModelConfiguration code)
    views <- ExceptT (readViews code)
    attrs <- field "attributes" manifest >>= list >>= traverse (fmap Text.unpack . text)
    metadataName <- field "schemaMetadata" manifest >>= text
    validatorName <- field "validator" manifest >>= text
    ensure (not (Text.null validatorName)) "No semantic validator declared in kb.dhall"
    registrations <- case Keys.lookup "projections" manifest of
      Nothing -> pure []
      Just value -> do
        _ <- ExceptT (Dhall.decodeValue (List (Record [("name",Scalar TextScalar),("implementation",Scalar TextScalar)]))
          ("(" <> manifestSource <> ").projections"))
        list value >>= traverse (\entry -> do
          fields <- record entry
          let get name = Text.unpack <$> (field name fields >>= text)
          (,) <$> get "name" <*> get "implementation")
    let projectionNames = map fst registrations
    ensure (all (not . null) projectionNames && length projectionNames == length (nub projectionNames))
      "Projection names must be nonempty and unique"
    declarations <- field "queries" manifest >>= list >>= traverse (\value -> do
      fields <- record value
      let get name = Text.unpack <$> (field name fields >>= text)
      QueryDefinition <$> get "name" <*> get "description" <*> get "implementation" <*>
        get "inputType" <*> get "inputMetadata" <*> get "resultType" <*> get "resultMetadata")
    let names = [name | QueryDefinition name _ _ _ _ _ _ <- declarations]
    ensure (all (not . null) names && length names == length (nub names)) "Query names must be nonempty and unique"
    tools <- field "tools" manifest >>= list >>= traverse (\value -> do
      fields <- record value
      let get name = Text.unpack <$> (field name fields >>= text)
      ToolDefinition <$> (get "name" >>= liftChecked . methodName) <*> get "description"
        <*> (get "inputType" >>= liftChecked . qualifiedTypeName)
        <*> (get "resultType" >>= liftChecked . qualifiedTypeName) <*> get "implementation")
    let toolNames = [name | ToolDefinition name _ _ _ _ <- tools]
    ensure (length toolNames == length (nub toolNames)) "Tool names must be unique"
    outputs <- case Keys.lookup "outputs" manifest of
      Nothing -> problem "Missing kb.dhall outputs field"
      Just value -> do
        let textShape = Scalar TextScalar
            sinkShape = Record [(name,textShape) | name <- ["plugin","instanceName","method"]]
        _ <- ExceptT (Dhall.decodeValue (List (Record [("name",textShape),("description",textShape),
          ("query",textShape),("sink",sinkShape)])) ("(" <> manifestSource <> ").outputs"))
        list value >>= traverse (\item -> do
          fields <- record item
          let get name = Text.unpack <$> (field name fields >>= text)
          sink <- field "sink" fields >>= record
          let selected name = Text.unpack <$> (field name sink >>= text)
          reference <- SinkReference <$> (selected "plugin" >>= liftChecked . pluginName)
            <*> (selected "instanceName" >>= liftChecked . connectorName) <*> (selected "method" >>= liftChecked . methodName)
          OutputDefinition <$> get "name" <*> get "description" <*> get "query" <*> pure reference)
    let outputNames = [name | OutputDefinition name _ _ _ <- outputs]
    ensure (all (not . null) outputNames && length outputNames == length (nub outputNames)) "Output names must be nonempty and unique"
    authored <- traverse (\(name,bytes) -> do
      path <- liftChecked (relativePath name)
      pure (path,bytes)) [(name,bytes) | (path,bytes) <- files code, Just name <- [stripPrefix "src/" (relativeName path)]]
    sources <- liftChecked (fileTree authored)
    pure (RootDefinition attrs (Text.unpack metadataName) (Text.unpack validatorName) declarations tools sources outputs registrations,views,model)

type Result es = ExceptT [Diagnostic] (Eff es)

problem :: String -> Result es a
problem = throwE . pure . errorDiagnostic "root.storage"

ensure :: Bool -> String -> Result es ()
ensure condition message = unless condition (problem message)

liftChecked :: Either String a -> Result es a
liftChecked = either problem pure

record :: Value -> Result es (Keys.KeyMap Value)
record (Object values) = pure values
record _ = problem "Expected record"

field :: String -> Keys.KeyMap Value -> Result es Value
field name = maybe (problem ("Missing field: " ++ name)) pure . Keys.lookup (Key.fromString name)

list :: Value -> Result es [Value]
list (Array values) = pure (toList values)
list _ = problem "Expected list"

text :: Value -> Result es Text
text (String value) = pure value
text _ = problem "Expected text"

encoded :: Text -> String
encoded = encodeComponent

encodeFile :: Dhall.DhallHandling :> es => String -> Shape -> Value -> Result es (RelativePath, Bytes.ByteString)
encodeFile name shape value = do
  path <- liftChecked (relativePath name)
  contents <- ExceptT (Dhall.encodeValue shape value)
  pure (path, Text.encodeUtf8 contents)

materialize :: Dhall.DhallHandling :> es => CheckedVocabulary -> FileTree -> Value.KnowledgeBase CheckedValue Value.StoredRecipe -> Result es Root
materialize selected code (Value.KnowledgeBase (CheckedValue identity value) recipes) = do
  _ <- ExceptT (encodeStoredRecipes recipes)
  ensure (identity == vocabularyId selected) "Checked value belongs to a different vocabulary"
  ensure (all (not . isRootMaterial . fst) (files code)) "Code snapshot overlaps root data"
  snapshot <- ExceptT (pure (Store.decodeSnapshot selected value >>= Store.exportChecked selected))
  pure (Root selected snapshot code recipes)

decodeFile :: Dhall.DhallHandling :> es => FileTree -> String -> Shape -> Result es Value
decodeFile tree name shape = do
  path <- liftChecked (relativePath name)
  contents <- maybe (problem ("Missing file: " ++ name)) pure (lookup path (files tree))
  source <- liftChecked (either (Left . show) Right (Text.decodeUtf8' contents))
  ExceptT (Dhall.decodeValue shape source)

exampleShape :: Shape
exampleShape = Record ([(name, Scalar TextScalar) | name <-
  ["name", "query", "explanation"]] ++
  [("requirement", Union [("Required",Nothing),("Illustrative",Nothing)])])

exampleDirectory :: String -> String
exampleDirectory name = "examples/" ++ encoded (Text.pack name) ++ "/"

saveExample :: Dhall.DhallHandling :> es => Example -> Result es FileTree
saveExample (Example name (QueryDescriptor queryName _ input result) (CheckedValue argId arguments)
    (CheckedValue resultId expected) requirement explanation) = do
  ensure (not (null name)) "Example name must not be empty"
  ensure (argId == contractId input && resultId == contractId result) "Example values belong to different query contracts"
  let prefix = exampleDirectory name
      metadata = object ["name" .= name, "query" .= queryName,
        "explanation" .= explanation, "requirement" .= object ["tag" .= show requirement]]
  manifest <- encodeFile (prefix ++ "example.dhall") exampleShape metadata
  args <- encodeFile (prefix ++ "arguments.dhall") (contractShape input) arguments
  expectedFile <- encodeFile (prefix ++ "expected.dhall") (contractShape result) expected
  liftChecked (fileTree [manifest,args,expectedFile])

loadExamples :: Dhall.DhallHandling :> es => FileTree -> [QueryDescriptor] -> Result es [Example]
loadExamples code descriptors = do
  let paths = [relativeName path | (path,_) <- files code,
        relativeName path == "examples" || "examples/" `isPrefixOf` relativeName path]
      directories = nub [takeWhile (/= '/') suffix | path <- paths, Just suffix <- [stripPrefix "examples/" path]]
      expectedPaths = ["examples/" ++ directory ++ "/" ++ file | directory <- directories,
        file <- ["example.dhall","arguments.dhall","expected.dhall"]]
  ensure (sort paths == sort expectedPaths) "Each example must contain exactly example.dhall, arguments.dhall and expected.dhall"
  forM directories $ \directory -> do
    let prefix = "examples/" ++ directory ++ "/"
    values <- decodeFile code (prefix ++ "example.dhall") exampleShape >>= record
    name <- Text.unpack <$> (field "name" values >>= text)
    let withLocation action = ExceptT $ do
          outcome <- runExceptT action
          pure (either (Left . map (\(Diagnostic level diagnosticCode message _) ->
            Diagnostic level diagnosticCode message (Just (ExampleLocation (Text.pack name))))) Right outcome)
    withLocation $ do
      ensure (not (null name) && prefix == exampleDirectory name) "Example name does not match its directory"
      queryName <- Text.unpack <$> (field "query" values >>= text)
      descriptor@(QueryDescriptor _ _ input result) <- case
        [d | d@(QueryDescriptor n _ _ _) <- descriptors, n == queryName] of
          [d] -> pure d
          _ -> problem ("Unknown query " ++ queryName ++ "; update the example")
      requirementTag <- field "requirement" values >>= record >>= field "tag" >>= text
      requirement <- case requirementTag of
        "Required" -> pure Required
        "Illustrative" -> pure Illustrative
        _ -> problem "Unknown example requirement"
      explanation <- Text.unpack <$> (field "explanation" values >>= text)
      arguments <- decodeFile code (prefix ++ "arguments.dhall") (contractShape input)
      expected <- decodeFile code (prefix ++ "expected.dhall") (contractShape result)
      pure (Example name descriptor (CheckedValue (contractId input) arguments)
        (CheckedValue (contractId result) expected) requirement explanation)
