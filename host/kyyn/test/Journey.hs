-- Installed real-Git/Dhall/Nix guest journey: schema-changing evaluation and acceptance
-- in separate processes, source/fact deletion, archive review without cache,
-- inherited required examples, and previewed commit paths against the accepting commit. Needs KYYN_TEST_ROOT and KYYN_TEST_CLI.

{-# LANGUAGE AllowAmbiguousTypes, ScopedTypeVariables, TypeApplications #-}
module Main (main) where

import qualified Kyyn.Types.Caller as C
import Control.Monad (forM_, unless, void)
import Data.Aeson (Value(..), eitherDecode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Lazy as Lazy
import Data.List (isInfixOf, isPrefixOf, sort)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Effectful (runPureEff)
import Kyyn.Domain.Contract
import qualified Kyyn.Contract as Guest
import qualified Kyyn.Types.Contract as D
import Kyyn.Domain.Example
import Kyyn.Domain.FileTree (files)
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.Query (QueryDescriptor(..))
import Kyyn.Domain.Root (CheckedValue(..))
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import Kyyn.Porcelain.Capability.RootStore (encodeExample)
import Kyyn.Porcelain.Interpreter.RootStore (runRootStore)
import Kyyn.Plumbing.Interpreter.DhallHandling (runDhallHandling)
import System.Directory
import System.Environment (getEnv, getEnvironment)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), takeDirectory)
import System.IO (hSetBuffering, stdout, BufferMode(..))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode, CreateProcess(..))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  repository <- getEnv "KYYN_TEST_ROOT"
  executable <- getEnv "KYYN_TEST_CLI"
  environment <- getEnvironment
  let identity = [("GIT_AUTHOR_NAME","Ignored override"),("GIT_AUTHOR_EMAIL","ignored@example.invalid"),
        ("GIT_COMMITTER_NAME","Ignored override"),("GIT_COMMITTER_EMAIL","ignored@example.invalid")]
      fixtureEnvironment = identity ++ filter (\(key,_) -> key `notElem` map fst identity) environment
  withSystemTempDirectory "kyyn-installed-journey" $ \kb -> do
    let root = kb </> "root"
        fixture = repository </> "host/kyyn/test/journey"
        git arguments = do
          (status,output,errors) <- readCreateProcessWithExitCode
            ((proc "git" arguments) {cwd = Just kb, env = Just fixtureEnvironment}) ""
          unless (status == ExitSuccess) (fail (show arguments ++ errors))
          pure (filter (/= '\n') output)
        gitLines arguments = do
          (status,output,errors) <- readCreateProcessWithExitCode
            ((proc "git" arguments) {cwd = Just kb, env = Just fixtureEnvironment}) ""
          unless (status == ExitSuccess) (fail (show arguments ++ errors))
          pure (lines output)
        commitPaths response = [(text "change" entry, text "reason" entry, text "path" entry)
          | entry <- array (at ["result","commit","paths"] response)]
          where text key entry = case at [key] entry of String value -> Text.unpack value; _ -> ""
        cli :: ExitCode -> [String] -> IO Value
        cli expected arguments = do
          putStrLn ("kyyn " ++ unwords arguments)
          (status,output,errors) <- readCreateProcessWithExitCode
            ((proc executable (["--kb",kb,"--json"] ++ arguments)) {env = Just fixtureEnvironment}) ""
          unless (status == expected) (fail (show arguments ++ "\n" ++ show status ++ "\n" ++ output ++ errors))
          either fail pure (eitherDecode (Lazy.fromStrict (Text.encodeUtf8 (Text.pack output))))
        ok = cli ExitSuccess
        create label = do
          response <- ok ["evolution","new",label]
          identifier <- textAt ["result","id"] response
          workspace <- textAt ["result","path"] response
          pure (identifier,workspace)
    void (git ["init","-b","main"])
    void (git ["config","user.name","Configured fixture λ"])
    void (git ["config","user.email","fixture@example.invalid"])
    void (ok ["kb","init"])
    copyTree (repository </> "examples/todos") kb
    writeUtf8 (root </> "kb.dhall") (manifest "TodoSchemaV1")
    copyFile (fixture </> "Queries.hs") (root </> "src/Queries.hs")
    saveExample root "receipts-title" "titleFor" (described @Text.Text) (String "todo-002") (String "Check receipts")
    void (git ["add","."])
    void (git ["commit","-m","Initial todos with a required example"])
    before <- git ["rev-parse","HEAD"]
    void (ok ["root","check"])

    (first,workspace) <- create "simplify-todos"
    assert "First evolution did not use a numbered slug" (first == "000001-simplify-todos")
    void (ok ["evolution","ready",first])
    void (git ["config","user.name",""])
    missingIdentity <- cli (ExitFailure 1) ["--nix",kb </> "missing-runtime","evolution","accept",first]
    assert "Missing identity did not refuse before runtime loading"
      (any (\diagnostic -> at ["code"] diagnostic == String "git.identity") (array (at ["diagnostics"] missingIdentity)))
    void (git ["config","user.name","Configured fixture λ"])
    void (ok ["evolution","draft",first])
    let target = workspace </> "target"
    removeFile (target </> "src/TodoSchemaV1.hs")
    copyFile (fixture </> "TodoSchemaV2.hs") (target </> "src/TodoSchemaV2.hs")
    forM_ ["Queries.hs","Validate.hs"] $ \name -> do
      source <- Text.unpack . Text.decodeUtf8 <$> Bytes.readFile (target </> "src" </> name)
      writeUtf8 (target </> "src" </> name) (replace "TodoSchemaV1" "TodoSchemaV2" source)
    writeUtf8 (target </> "kb.dhall") (manifest "TodoSchemaV2")
    saveExample target "report-done" "isDone" (described @Bool) (String "todo-001") (Bool True)
    createDirectoryIfMissing True (workspace </> "change/Input")
    copyFile (fixture </> "InputTodo.hs") (workspace </> "change/Input/Todo.hs")
    copyFile (fixture </> "Migrate.hs") (workspace </> "change/Evolution.hs")
    evaluated <- ok ["evolution","check",first]
    let report = at ["result","report"] evaluated
    assert "Preparation, projection and two target edits were not reported" (length (array (at ["steps"] report)) == 4)
    unchanged <- git ["rev-parse","HEAD"]
    assert "Evaluation changed HEAD" (before == unchanged)
    void (ok ["evolution","ready",first])
    let migration = commitPaths evaluated
    assert "Check omitted a changed fact, replaced source or the retained workspace from the planned commit"
      (all (`elem` migration)
        [ ("modified","knowledge","root/assertions.jsonl")
        , ("deleted","source","root/src/TodoSchemaV1.hs"), ("added","source","root/src/TodoSchemaV2.hs")
        , ("added","workspace","evolutions/" ++ first ++ "/result.dhall") ])
    accepted <- ok ["evolution","accept",first]
    after <- git ["rev-parse","HEAD"]
    parent <- git ["rev-parse","HEAD^"]
    assert "Acceptance did not create one step" (parent == before && after /= before)
    accepting <- textAt ["result","acceptingCommit"] accepted
    assert "Reported acceptance differs from Git" (accepting == after)
    actualIdentity <- git ["log","-1","--format=%an <%ae>|%cn <%ce>"]
    assert "Acceptance ignored configured Git identity or used environment overrides"
      (actualIdentity == "Configured fixture λ <fixture@example.invalid>|Configured fixture λ <fixture@example.invalid>")
    void (git ["config","user.name",""])
    retried <- cli (ExitFailure 1) ["--nix",kb </> "missing-runtime","evolution","accept",first]
    assert "Accepted retry did not refuse before identity/runtime access"
      (any (\diagnostic -> at ["code"] diagnostic == String "acceptance.not-ready") (array (at ["diagnostics"] retried)))
    void (git ["config","user.name","Configured fixture λ"])
    commitMessage <- git ["log","-1","--format=%s"]
    assert "Commit omitted the evolution name" ("simplify-todos" `isInfixOf` commitMessage)
    oldCurrent <- doesFileExist (root </> "src/TodoSchemaV1.hs")
    inputArchived <- doesFileExist (workspace </> "change/Input/Todo.hs")
    assert "Schema replacement lost its input helper or retained old current source" (not oldCurrent && inputArchived)

    renameDirectory (kb </> ".kyyn") (kb </> "discarded-cache")
    archived <- ok ["--nix",kb </> "missing-runtime","evolution","show",first]
    assert "Archived rationale/report changed" (at ["result","report"] archived == report)
    reopened <- ok ["root","show"]
    assert "Wrong accepted facts" (at ["result","value"] reopened == expectedFacts)

    -- A hand-formatted recipe file is rewritten by the next acceptance without changing its value.
    let handFormatted = root </> "recipes.dhall"
    encoded <- Bytes.readFile handFormatted
    Bytes.writeFile handFormatted (Text.encodeUtf8 (Text.pack "-- formatted by hand\n") <> encoded)
    void (git ["commit","-am","Format recipe definitions by hand"])
    formatted <- git ["rev-parse","HEAD"]

    (second,secondWorkspace) <- create "remove-report"
    assert "Accepted workspace did not count toward the sequence" (second == "000002-remove-report")
    copyFile (fixture </> "Delete.hs") (secondWorkspace </> "change/Evolution.hs")
    -- An authored file rewritten to an equal value is a source edit, not a formatting-only rewrite.
    authored <- Bytes.readFile (secondWorkspace </> "target/kb.dhall")
    Bytes.writeFile (secondWorkspace </> "target/kb.dhall")
      (Text.encodeUtf8 (Text.pack "let declared = ") <> authored <> Text.encodeUtf8 (Text.pack " in declared\n"))
    checkedDeletion <- cli (ExitFailure 1) ["evolution","check",second]
    assert "Deletion did not reach inherited-example validation"
      (any (\diagnostic -> at ["location","name"] diagnostic == String "report-done")
        (array (at ["diagnostics"] checkedDeletion)))
    void (ok ["evolution","ready",second])
    rejected <- cli (ExitFailure 1) ["evolution","accept",second]
    assert "Inherited example did not explain rejection"
      (any (\diagnostic -> at ["location","name"] diagnostic == String "report-done")
        (array (at ["diagnostics"] rejected)))
    stillAfter <- git ["rev-parse","HEAD"]
    assert "Rejected acceptance moved HEAD" (stillAfter == formatted)

    -- Deliberately retire the assertion along with the fact; this is authored input.
    removeDirectoryRecursive (secondWorkspace </> "target/examples/report-done")
    checkedSecond <- ok ["evolution","check",second]
    shownSecond <- ok ["evolution","show",second]
    let planned = commitPaths checkedSecond
    assert "Show and check disagree about the planned commit" (planned == commitPaths shownSecond && not (null planned))
    assert "Planned commit misclassified the deletion, formatting-only rewrite or retired example"
      (("modified","knowledge","root/assertions.jsonl") `elem` planned
        && ("modified","formatting-only","root/recipes.dhall") `elem` planned
        && ("modified","source","root/kb.dhall") `elem` planned
        && any (\(change,reason,path) -> change == "deleted" && reason == "source" && "root/examples/report-done/" `isPrefixOf` path) planned
        && length [() | (_,"knowledge",_) <- planned] == 1)
    -- A symlinked note cannot be captured, for any user: the failed preview keeps the report and outcome, and omits the commit.
    let notes = secondWorkspace </> "notes"
    createDirectoryIfMissing True notes
    createFileLink (secondWorkspace </> "manifest.dhall") (notes </> "linked.md")
    unreadable <- ok ["evolution","show",second]
    removeDirectoryRecursive notes
    assert "A failed commit preview changed the report or was not reported as a warning"
      (at ["result","report"] unreadable == at ["result","report"] shownSecond && at ["result","commit"] unreadable == Null
        && [at ["severity"] diagnostic | diagnostic <- array (at ["diagnostics"] unreadable)] == [String "Warning", String "Warning"]
        && take 1 [at ["code"] diagnostic | diagnostic <- array (at ["diagnostics"] unreadable)] == [String "evolution.commit-preview-unavailable"])
    void (ok ["evolution","accept",second])
    actual <- gitLines ["diff-tree","-r","--no-commit-id","--name-status","HEAD"]
    let letter change = case change of "added" -> "A"; "modified" -> "M"; _ -> "D"
    assert "Planned commit paths differ from the accepting commit"
      (sort [letter change ++ "\t" ++ path | (change,_,path) <- planned] == sort actual)
    remaining <- Bytes.readFile (root </> "assertions.jsonl")
    removedExample <- doesDirectoryExist (root </> "examples/report-done")
    assert "Acceptance failed to remove fact/example files" (not (Text.encodeUtf8 (Text.pack "todo-001") `Bytes.isInfixOf` remaining) && not removedExample)
    final <- ok ["root","show"]
    let finalFacts = toJSON (drop 1 (array expectedFacts))
    assert "Wrong facts after deletion" (at ["result","value"] final == finalFacts)
    putStrLn "Installed CLI schema migration, archive/cache independence, inherited-example refusal, deliberate deletion and planned commit paths passed."

saveExample :: FilePath -> String -> String -> D.Description -> Value -> Value -> IO ()
saveExample destination name query resultType arguments expected = do
  input <- right (checkContract (described @Text.Text) (SchemaMetadata [] []))
  result <- right (checkContract resultType (SchemaMetadata [] []))
  tree <- right (runPureEff (runDhallHandling (runRootStore (encodeExample
    (Example name (QueryDescriptor query "" input result) C.Anonymous
      (CheckedValue (contractId input) arguments) (CheckedValue (contractId result) expected)
      Required "Keep this behaviour when evolving the KB.")))))
  forM_ (files tree) $ \(path,bytes) -> do
    let target = destination </> relativeName path
    createDirectoryIfMissing True (takeDirectory target)
    Bytes.writeFile target bytes

manifest :: String -> String
manifest schema = "{ model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text }, outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }, views = [] : List { name : Text, description : Text, path : Text }, attributes = [" ++ show (schema ++ ".todo") ++ "]" ++
  ", schemaMetadata = " ++ show (schema ++ ".metadata") ++
  ", validator = \"Validate.validate\", queries = [" ++ declaration "titleFor" "Result" ++
  "," ++ declaration "isDone" "DoneResult" ++ "], tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text } }"
  where
    declaration name result = "{ name = " ++ show name ++ ", description = \"Todo query\", implementation = " ++
      show ("Queries." ++ name) ++ ", inputType = \"Queries.Input\", inputMetadata = \"Queries.metadata\", resultType = " ++
      show ("Queries." ++ result) ++ ", resultMetadata = \"Queries.metadata\" }"

expectedFacts :: Value
expectedFacts = toJSON
  [ fact "todo-001" "Write sales report λ" "Done"
  , fact "todo-002" "Check receipts" "Open"
  , fact "todo-003" "Review sales report" "Open" ]
  where
    fact :: String -> String -> String -> Value
    fact identity title status = toJSON [toJSON identity, toJSON ("todo" :: String),
      toJSON [toJSON ("record" :: String), toJSON
        [[toJSON ("status" :: String), toJSON ["case", status]], [toJSON ("title" :: String),toJSON title]]]]

at :: [Text.Text] -> Value -> Value
at [] value = value
at (key:rest) (Object values) = maybe Null (at rest) (Keys.lookup (Key.fromText key) values)
at _ _ = Null

array :: Value -> [Value]
array (Array values) = foldr (:) [] values
array _ = []

textAt :: [Text.Text] -> Value -> IO String
textAt path value = case at path value of
  String text -> pure (Text.unpack text)
  other -> fail ("Missing string at " ++ show path ++ ": " ++ show other)

assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

writeUtf8 :: FilePath -> String -> IO ()
writeUtf8 path = Bytes.writeFile path . Text.encodeUtf8 . Text.pack

copyTree :: FilePath -> FilePath -> IO ()
copyTree source target = do
  createDirectoryIfMissing True target
  names <- listDirectory source
  forM_ names $ \name -> do
    directory <- doesDirectoryExist (source </> name)
    if directory then copyTree (source </> name) (target </> name)
      else copyFile (source </> name) (target </> name)

replace :: String -> String -> String -> String
replace old new input
  | take (length old) input == old = new ++ replace old new (drop (length old) input)
replace old new (x:xs) = x : replace old new xs
replace _ _ [] = []

described :: forall a. Guest.Contract a => D.Description
described = case Guest.compileContract (Guest.contract @a) of
  Left problem -> error (show problem)
  Right (Guest.CompiledContract description _) -> description
