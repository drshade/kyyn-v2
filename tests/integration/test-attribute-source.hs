-- Real compiler prepass and generated handle consumer, using the Cabal
-- package environment and a framed guest. No installed driver selection.
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (try, IOException)
import Control.Monad (unless, forM_)
import qualified Data.Aeson as J
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString.Lazy as L
import Data.Either (isLeft)
import System.Exit (ExitCode(..))
import qualified Data.ByteString as B
import qualified Kyyn.Plumbing.Protocol.Frame as Frame
import Kyyn.Plumbing.Protocol.Query (decodeAssertionReply)
import Kyyn.Types.Assertion.Snapshot (ReadAccess(..))
import Kyyn.Plumbing.Protocol.Validation (decodeReport)
import qualified Kyyn.Porcelain.Protocol.AssertionStore as Host
import Kyyn.Porcelain.Protocol.AssertionEvolution
import Kyyn.Types.Evolution (Rationale(..),Declaration(..),Subject(AttributeBinding))
import Kyyn.Types.SnapshotWire
import Kyyn.Types.StoredShape (StoredShape(..))
import Kyyn.Types.KnowledgeBase (Lifetime(..))
import Kyyn.Domain.Vocabulary (checkElements)
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.EvolutionScope (ScopeReport(..),SourceEffect(..),scopeProblems)
import Kyyn.Domain.Path (relativePath)
import Data.List.NonEmpty (NonEmpty(..))
import Kyyn.Types.Diagnostic
import Kyyn.Types.Wire (parseWire)
import qualified System.Process.Typed as Process
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Directory (withCurrentDirectory, createDirectory, doesFileExist)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess, callProcess)
import Kyyn.Build.Driver (prepareVocabulary)
import Kyyn.Build.Language (guestLanguageFlags)
import Kyyn.Build.Manifest (parseManifest)
import Kyyn.Types.Assertion
import Kyyn.Types.Vocabulary
import Kyyn.Types.SchemaMetadata

manifest :: T.Text -> T.Text -> T.Text
manifest refs annotations = T.unlines
  ["{ attributes = " <> refs, ", schemaMetadata = \"Schema." <> annotations <> "\""
  ,", validator = \"Validate.validate\""
  ,", queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text, inputMetadata : Text, resultMetadata : Text }"
  ,", outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }"
  ,", views = [] : List { name : Text, description : Text, path : Text }"
  ,", tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }"
  ,", model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text } }"]

main :: IO ()
main = do
  guest <- T.readFile "tests/integration/fixtures/assertions/Main.hs"
  withSystemTempDirectory "kyyn-vocabulary" $ \dir -> withCurrentDirectory dir (compileFixture guest)

compileFixture :: T.Text -> IO ()
compileFixture guest = do
  libdir <- takeWhile (/= '\n') <$> readProcess "ghc" ["--print-libdir"] ""
  createDirectory "src"
  T.writeFile "Main.hs" guest
  writeFile "src/Types.hs" (unlines
    ["module Types where", "import Kyyn.Schema", "import Data.Text (Text)", "import GHC.Generics (Generic)",
     "data Address = Address { street :: Text } deriving stock Generic deriving anyclass Contract"])
  writeFile "src/Schema.hs" (unlines
    ["module Schema where", "import Kyyn.Schema", "import Data.Text (Text)", "import Types",
     "type Label = AttributeDecl 'One Text",
     "manager :: AttributeDecl 'One EntityId", "manager = attribute \"manager\"",
     "rolesOf :: AttributeDecl 'Many Text", "rolesOf = attribute \"roles\"",
     "name :: Label", "name = attribute \"org-name\"",
     "addresses :: AttributeDecl 'Many Address", "addresses = attribute \"address\"",
     "duplicate :: Label", "duplicate = attribute \"org-name\"",
     "values :: Label", "values = attribute \"reserved\"",
     "badId :: Label", "badId = attribute \"\"",
     "poly :: AttributeDecl 'One a", "poly = attribute \"poly\"",
     "emptyMeta = SchemaMetadata [] []",
     "roles = SchemaMetadata [RoleDecl \"label\" \"Name\" Title] [AttributeRole \"org-name\" \"label\",FieldRole \"Types.Address\" \"street\" \"label\"]"])
  writeFile "src/Validate.hs" "module Validate where\nvalidate = unfinished\n"
  let build path refs meta = do
        T.writeFile "kb.dhall" (manifest refs meta)
        prepareVocabulary "ghc" libdir path ["-v0"] ["src"]
      reject path refs = do
        result <- try (build path refs "emptyMeta") :: IO (Either IOException ([FilePath],Vocabulary))
        present <- doesFileExist (path ++ "/Kyyn/Root.hs")
        unless (either (const True) (const False) result && not present) (fail ("accepted " ++ path))
      check label b = unless b (fail label)
  (sources,v) <- build "generated" "[\"Schema.name\",\"Schema.addresses\"]" "roles"
  check "schema closure" (sources == ["src/Schema.hs","src/Types.hs"])
  check "only selected exports" (map fst (attributes v) == ["Schema.addresses","Schema.name"])
  check "attribute title" (fmap attributeKey (entityTitle v) == Just "org-name")
  let entries = attributes v
      changed m xs = either (const False) ((/= vocabularyId v) . vocabularyId) (checkVocabulary m xs)
      checkBad m xs = either (const True) (const False) (checkVocabulary m xs)
      titles fields = SchemaMetadata [RoleDecl "t" "title" Title] fields
      title k = AttributeRole k "t"
  check "registration order" (checkVocabulary (metadata v) (reverse entries) == Right v)
  check "title participates" (changed (SchemaMetadata [RoleDecl "label" "Name" Title]
    [FieldRole "Types.Address" "street" "label"]) entries)
  check "cardinality participates" (changed (metadata v)
    [(n,Descriptor a (if c == Many then One else c) d) | (n,Descriptor a c d) <- entries])
  check "only reachable roles" ([elementMetadata (metadata v) d | (_,Descriptor _ _ d) <- entries] ==
    [SchemaMetadata [RoleDecl "label" "Name" Title] [FieldRole "Types.Address" "street" "label"],SchemaMetadata [] []])
  check "missing field" (checkBad (titles [FieldRole "Types.Address" "no" "t"]) entries)
  check "incompatible title role" (checkBad (SchemaMetadata [RoleDecl "t" "badge" Badge] [title "org-name"]) entries)
  check "renaming participates" (changed (metadata v) [("Other." <> bindingName n,d) | (n,d) <- entries])
  check "unknown title" (checkBad (titles [title "missing"]) entries)
  check "wrong title" (checkBad (titles [title "address"]) entries)
  check "Many text title" (checkBad (metadata v)
    [(n,Descriptor a Many d) | (n,Descriptor a _ d) <- entries])
  check "duplicate titles" (checkBad (titles [title "org-name",title "org-name"]) entries)
  check "wrong list type" (either (const True) (const False) (parseManifest (manifest "[] : List Bool" "emptyMeta")))
  check "reserved projection binding identifies the export" (case parseManifest
      (manifest "[\"Schema.subject\"]" "emptyMeta") of
    Left problem -> "Schema.subject" `T.isInfixOf` T.pack problem
    Right _ -> False)
  check "binding collision identifies both exports" (case parseManifest
      (manifest "[\"A.name\",\"B.name\"]" "emptyMeta") of
    Left problem -> all (\n -> n `T.isInfixOf` T.pack problem) ["A.name","B.name"]
    Right _ -> False)
  check "duplicate ID identifies both exports" (case checkVocabulary (metadata v)
      (entries ++ [("Schema.other",d) | ("Schema.name",d) <- entries]) of
    Left problem -> all (`T.isInfixOf` problem) ["org-name","Schema.name","Schema.other"]
    Right _ -> False)
  writeFile "Consumer.hs" (unlines
    ["module Consumer where", "import Kyyn.Root",
     "import Kyyn.Schema", "import Types", "import Data.Text (Text)",
     "a :: Attribute 'One Text", "a = name", "b :: Attribute 'Many Address", "b = addresses",
     "people :: EntityProjection (EntityId, Text, [Address])",
     "people = select (with name) ((,,) <$> subject <*> require name <*> collectMany addresses)",
     "keys :: Query [EntityId]", "keys = selectedEntities people"])
  callProcess "ghc" (guestLanguageFlags ++ ["-v0","-fno-code","-isrc","-igenerated","Consumer.hs"])
  (_,blank) <- build "empty" "[] : List Text" "emptyMeta"
  check "empty vocabulary" (null (attributes blank))
  writeFile "StateOnly.hs" (unlines
    ["module Main where","import Kyyn.Workspace.AssertionEdits","import Kyyn.Recipe","import Kyyn.Runtime.Json",
     "main = case decodeWith (proposalCodec textCodec) (record [(\"state\",encodeWith textCodec \"done\")]) of",
     "  Right (RecipeProposal [] \"done\") -> pure ()","  _ -> fail \"state-only proposal\""])
  callProcess "ghc" (guestLanguageFlags ++ ["-v0","-iempty","-outputdir","empty-build","StateOnly.hs","-o","state-only"])
  callProcess "./state-only" []
  reject "duplicate" "[\"Schema.name\",\"Schema.duplicate\"]"
  reject "badId" "[\"Schema.badId\"]"
  reject "poly" "[\"Schema.poly\"]"
  reject "reserved" "[\"Schema.values\"]"
  (_,runtime) <- build "runtime" "[\"Schema.name\",\"Schema.rolesOf\",\"Schema.manager\",\"Schema.addresses\"]" "roles"
  callProcess "ghc" (guestLanguageFlags ++ ["-v0","-isrc","-iruntime","Main.hs","-o","guest"])
  reject "runtime" "[\"Schema.values\"]"
  forM_ ["Kyyn/Root.hs","KyynGuestVocabulary.hs","Kyyn/Workspace/Target.hs","Kyyn/Workspace/AssertionEdits.hs","vocabulary.json"] $ \file -> do
    stale <- doesFileExist ("runtime/" ++ file)
    check ("stale output " ++ file) (not stale)
  exercise runtime
  createDirectory "src/Kyyn"
  writeFile "src/Kyyn/Root.hs" "module Kyyn.Root where\n"
  reject "collision" "[\"Schema.name\"]"
  putStrLn "Attribute discovery and generated bindings passed."

exercise :: Vocabulary -> IO ()
exercise selectedVocabulary = do
  v <- either (fail . show) pure (checkElements selectedVocabulary)
  let row e a x = J.toJSON [J.String e,J.String a,x]
      name = row "acme" "org-name" (J.String "Acme")
      role = row "acme" "roles" . J.String
      approved = role "approved"
      other = row "beta" "roles" (J.String "approved")
      valid = [name,approved,role "supplier",other]
      check label b = unless b (fail label)
      right x = either (fail . show) pure x
      invoke args raw = Process.setStdin (Process.byteStringInput input) (Process.proc "./guest" args)
        where input = L.fromChunks (Frame.encodeFrame (Frame.jsonFrame (L.toStrict (J.encode raw))))
      ask = request []
      request args raw = do
        output <- Process.readProcessStdout_ (invoke args raw)
        (Frame.Frame bytes "", "") <- Frame.readFrame (pure Nothing) (L.toStrict output) >>= either fail pure
        either fail pure (parseWire bytes)
  checked <- right (Host.decodeSnapshot v (J.toJSON valid))
  wire <- right (Host.encodeSnapshot v checked)
  check "host order" (wire == J.toJSON valid)
  -- A forged handle in pure validator code is a guest execution failure.
  -- No successful report or partial reply may escape on stdout.
  (ExitFailure _,out,err) <- Process.readProcess (invoke ["stale"] wire)
  check "invalid validator must fail closed" (L.null out && B.isInfixOf "inactive attribute: stale" (L.toStrict err))
  J.Object reply <- ask wire
  acme <- right (entityId "acme")
  roles <- right (attributeIdFromText "roles")
  names <- right (attributeIdFromText "org-name")
  Just answer <- pure (Keys.lookup "answer" reply)
  let decode = decodeAssertionReply v . L.toStrict . J.encode
      expected = J.toJSON (["acme","beta","approved","supplier","Acme","Acme"] :: [T.Text])
  check "guest order, membership and trace" (decode answer == Right
    (expected,[AttributeRead roles,EntityRead acme roles,EntityRead acme names,EntityRead acme names]))
  let invalid a e = J.object ["result" J..= expected,"trace" J..=
        [J.object ["tag" J..= J.String "Entity","attribute" J..= J.String a,"entity" J..= J.String e]]]
  check "unknown attribute in trace" (isLeft (decode (invalid "absent" "acme")))
  check "empty entity in trace" (isLeft (decode (invalid "roles" "")))
  let missing e a = Diagnostic Error "payee.missing" "Missing payee input" (Just (AssertionLocation e a Nothing))
  Just report <- pure (Keys.lookup "report" reply)
  check "ordered missing inputs" (decodeReport (L.toStrict (J.encode report)) ==
    Right (ValidationReport [missing "acme" "manager",missing "beta" "org-name",missing "beta" "manager"]))
  forM_ [reverse valid,[name,name],[name,row "acme" "org-name" (J.String "New")],
         [row "acme" "address" (J.Bool True)], [row "acme" "unknown" (J.String "x")],
         [row "acme" "manager" (J.String "alice")], [row "acme" "manager" (J.toJSON [J.String "bad"])]] $ \bad -> do
    let raw = J.toJSON bad
    check "host accepted malformed snapshot" (isLeft (Host.decodeSnapshot v raw))
    J.String problem <- ask raw
    check "missing guest rejection" (not (T.null problem))
  let why x = Rationale x []
      build rows recipes = do
        values <- traverse (right . parseRow . L.toStrict . J.encode) rows
        EvolutionSnapshot <$> right (knowledge values) <*> pure recipes
      run args snapshot = right (evolutionValue snapshot) >>= request args
      verify source = checkEvolution source v (why "Workspace")
  input <- build [row "acme" "old" (J.String "Acme")] []
  projected <- build [name] []
  final <- build [name,role "New"] []
  result <- run ["evolve"] input
  (steps,claims) <- right (verify Workspace input projected final result)
  check "step changes" ([length cs | SnapshotStep _ _ cs <- steps] == [2,0,3,2,0])
  check "old ID retained" (case steps of
    SnapshotStep Authored _ [KnowledgeChange (Withdrawn (Assertion _ old _)),KnowledgeChange (Asserted _)]:_ ->
      attributeKey old == "old"
    _ -> False)
  check "cancelled across steps" (
    [i | (i,_,_) <- changesFor acme names steps] == [1,3,4])
  check "no-op retained" (last steps == SnapshotStep Authored (why "No net change") [])
  check "wrong baseline" (isLeft (verify Workspace projected projected final result))
  check "wrong projection" (isLeft (verify Workspace input final final result))
  check "wrong candidate" (isLeft (verify Workspace input projected projected result))
  check "recipe cannot claim sources" (isLeft (verify (SelectedRecipe "review") input projected final result))
  let adjust f key obj = Keys.insert key (f (maybe (error "missing fixture field") id (Keys.lookup key obj))) obj
      alter f (J.Object root) = J.Object (adjust (\(J.Object body) ->
        J.Object (adjust (\(J.Array xs) -> J.toJSON (f (foldr (:) [] xs))) "steps" body)) "value" root)
      alter _ x = x
  check "middle gap" (isLeft (verify Workspace input projected final (alter (\xs -> take 2 xs ++ drop 3 xs) result)))
  path <- right (relativePath "kb.dhall")
  let scope = ScopeReport claims [SourceEffect c (path :| []) | c <- attributeChanges ["Schema.old"] ["Schema.name"]]
  check "rename scope" (null (scopeProblems scope) && not (null (scopeProblems (ScopeReport claims []))))
  check "registration order" (null (attributeChanges ["A.x","B.y"] ["B.y","A.x"]))
  let state s = [("review",RecipeWire (OpenWire Ordinary "Approve" "Data.Text.Text") (ValueWire StoredText (J.String s)))]
  initial <- build [name,approved] (state "new")
  candidate <- build [role "supplier"] (state "done")
  recipe <- run ["recipe"] initial
  (recipeSteps,recipeClaims) <- right (verify (SelectedRecipe "review") initial initial candidate recipe)
  check "proposal step and selected state" (all null recipeClaims && case recipeSteps of
    [SnapshotStep TargetProjection _ [],SnapshotStep Authored _ [KnowledgeChange (Withdrawn _),
      KnowledgeChange (Withdrawn _),KnowledgeChange (Asserted _)],SnapshotStep Authored _ [SnapshotRecipeChange{}]] -> True
    _ -> False)
  rejected <- run ["recipe"] candidate
  check "failed withdrawal has no output" (case rejected of
    J.Object o -> Keys.lookup "tag" o == Just (J.String "Rejected") && not (Keys.member "after" o)
    _ -> False)
  -- Construct continuous replies so only the intended boundary rejects each one.
  let material = either error id . evolutionValue
      observe origin before after = J.object
        ["origin" J..= J.String origin,"declarations" J..= ([] :: [J.Value]),
         "rationale" J..= J.object ["explanation" J..= J.String "Workspace","evidence" J..= ([] :: [J.Value])],
         "before" J..= material before,"after" J..= material after]
      projectOnly x = observe "target-projection" x x
      authored = observe "authored"
      response after observations = J.object ["tag" J..= J.String "Succeeded",
        "value" J..= J.object ["after" J..= material after,"steps" J..= observations]]
      refuse reason source before after observations = do
        let payload = response after observations
        check ("expected rejection: " ++ T.unpack reason) (case verify source before before after payload of
          Left issues -> any (\(Diagnostic _ _ msg _) -> reason `T.isInfixOf` msg) issues
          Right _ -> False)
      selected = SelectedRecipe "review"
      projection = projectOnly initial
  refuse "undeclared attribute" Workspace initial initial
    [projection,authored initial input,authored input initial]
  refuse "Projection reply included edits" ProjectionOnly initial initial
    [projection,authored initial initial]
  refuse "Only workspace evolutions may prepare" selected initial initial
    [authored initial initial,projection]
  let entry ident instructions value = (ident,RecipeWire (OpenWire Ordinary instructions "Data.Text.Text")
        (ValueWire StoredText (J.String value)))
      pair instructions value = build [name,approved]
        [entry "other" "Unrelated" value,entry "review" instructions "new"]
  baseline <- pair "Approve" "unchanged"
  changedOther <- pair "Approve" "overwritten"
  changedDefinition <- pair "Replacement" "unchanged"
  forM_ [changedOther,changedDefinition] $ \changed -> do
    let chain = [projectOnly baseline,authored baseline changed]
    _ <- right (verify Workspace baseline baseline changed (response changed chain))
    refuse "Recipe changed definitions or another recipe" selected baseline changed chain
