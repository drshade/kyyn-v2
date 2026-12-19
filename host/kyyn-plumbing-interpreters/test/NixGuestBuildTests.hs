-- Real Nix build from a captured, pre-locked KB: output retention, immutable
-- describe/invoke, unchanged lock, and refusal to repair an incomplete lock.
{-# LANGUAGE GHC2021, OverloadedStrings, OverloadedRecordDot #-}
module Main (main) where

import Control.Monad (forM_, unless)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import Data.Aeson (object, (.=), encode, Value(..), toJSON)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Lazy as Lazy
import Data.List (isInfixOf)
import Data.Either (isLeft)
import Effectful (runEff)
import System.Environment (getArgs, getEnvironment)
import System.Directory (doesPathExist)
import System.IO.Temp (withSystemTempDirectory)
import Kyyn.Domain.Path
import Kyyn.Domain.FileTree (files, fileTree)
import Kyyn.Domain.Guest (checkedEntries, checkedModules)
import qualified Kyyn.Types.Guest as G
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Snapshot (parseSnapshot)
import Kyyn.Plumbing.Protocol.Mandate (ReadDecision(..), decodeMandateReply, changeRequest, checkVerdict)
import Kyyn.Types.Mandate (Acting(..), principal, Purpose(..))
import qualified Kyyn.Plumbing.Capability.FileSystem as FileSystem
import Kyyn.Plumbing.Capability.GuestCompilation
import Kyyn.Plumbing.Capability.GuestExecution
import Kyyn.Plumbing.Capability.GuestInspection
import qualified Kyyn.Plumbing.Capability.SchemaInspection as Schema
import Kyyn.Plumbing.Interpreter.GuestCompilation
import Kyyn.Plumbing.Interpreter.GuestExecution
import Kyyn.Plumbing.Interpreter.GuestInspection
import Kyyn.Plumbing.Interpreter.SchemaInspection
import Kyyn.Plumbing.Interpreter.FileSystem
import Kyyn.Plumbing.Interpreter.ProcessExecution
import Kyyn.Plumbing.Interpreter.Failure

main :: IO ()
main = do
  arguments <- getArgs
  (fixture,nix,system) <- case arguments of
    [source,compiler,system] -> (,,) <$> right (directoryScope source) <*> pure compiler <*> pure system
    _ -> fail "Expected LOCKED_FIXTURE_DIRECTORY NIX_EXECUTABLE SYSTEM"
  environment <- getEnvironment
  originalLock <- Bytes.readFile (scopePath fixture ++ "/flake.lock")
  withSystemTempDirectory "kyyn-host-nix-build" $ \directory -> do
    scope <- right (directoryScope directory)
    cache <- right (directoryScope (directory ++ "/retained"))
    captured <- runEff . runFailure . runFileSystemIO scope $ FileSystem.readTree fixture
    tree <- right captured
    sources <- right (guestSources RootEntries (files tree))
    let settings = GuestBuildEnvironment nix system environment cache Nothing
        runWith config action = runEff . runFailure . runProcessExecutionIO . runFileSystemIO scope
          . runGuestExecution environment . runGuestInspection . runGuestCompilation config . runSchemaInspection $ action
        run action = runWith settings action
    result <- run $ runExceptT $ do
      program <- ExceptT (compileGuest sources)
      description <- ExceptT (describeGuest program)
      pure (program,description)
    (program,description) <- right result >>= right
    unless (concatMap G.entryNames (checkedEntries description) == ["validate","total"]) (fail "Wrong built entries")
    unless (program.identity.sourcesDigest == sourceIdentity sources) (fail "Capture identity changed")
    reused <- runWith settings { nixExecutable = "/not-a-nix-executable" } (compileGuest sources) >>= right >>= right
    unless (reused == program) (fail "Retained real Nix output was not reused across interpreter instances")
    retained <- doesPathExist program.retentionRoot
    unless retained (fail "Nix output is not retained")
    -- The compilation scope has already been removed; invocation uses its store output.
    invoked <- run (executeCompiledEntry "validate" program (Lazy.toStrict (encode (object
      ["operation" .= ("invoke" :: String),"context" .= G.NoCaller,"entry" .= ("validate" :: String),
       "argument" .= ([] :: [Value])]))))
    response <- right invoked
    unless (response == "[]") (fail "Built guest validation failed")
    unchanged <- Bytes.readFile (scopePath fixture ++ "/flake.lock")
    unless (unchanged == originalLock) (fail "Host changed the authored lock")
    schemaSelection <- right (Schema.schemaSource [(p,if relativeName p == "src/Queries.hs"
      then "module Queries where\nunfinished =\n" else bytes) | (p,bytes) <- files tree])
    schema <- run (Schema.inspectSchema schemaSelection) >>= right >>= right
    unless (map relativeName schema.rootSources == ["src/Annotations.hs","src/LanguageDefaults.hs","src/Main.hs"])
      (fail "Host schema inspection lost a declaration or included unfinished sources")
    -- Module-export discovery: exactly the selected modules, without the Root's entries.
    let moduleExports code names = do
          selected <- right (guestSources (DiscoveryEntries (ModuleExports names)) (files code))
          described <- run (runExceptT (ExceptT (compileGuest selected) >>= ExceptT . describeGuest)) >>= right >>= right
          unless (null (checkedEntries described)) (fail "Module-export discovery returned Root entries")
          pure (checkedModules described)
    api <- moduleExports tree ["Queries","Kyyn.Root","Data.Maybe"]
    unless (map G.moduleName api == ["Queries","Kyyn.Root","Data.Maybe"])
      (fail "Host API inspection changed selected modules")
    unfinished <- right (fileTree [(p,if relativeName p `elem` ["kb.dhall","src/Main.hs"]
      then "unfinished" else bytes) | (p,bytes) <- files tree])
    independent <- moduleExports unfinished ["Data.Maybe"]
    unless (map G.moduleName independent == ["Data.Maybe"])
      (fail "Unrelated broken Root blocked library discovery")
    invalid <- right (guestSources RootEntries [(p,if relativeName p == "kb.dhall"
      then "(" <> bytes <> ") // { projections = [{ name = \"inventory\", implementation = \"Queries.total\" }] }"
      else bytes) | (p,bytes) <- files tree])
    wrongType <- run (compileGuest invalid) >>= right
    unless (isLeft wrongType) (fail "Query accepted as an EntityProjection")
    -- A registered policy is a checked export, never a fallback to an
    -- unrestricted guest when its name or signature cannot be resolved.
    policyPath <- right (relativePath "src/Access.hs")
    let policy = "module Access where\nimport Kyyn.Mandate\nimport Kyyn.Schema\nimport Kyyn.Root (items)\n\
          \policy :: Policy\n\
          \policy (Direct who) _ | principalKey who == \"alice\" = Just (mempty { knowledge = DataMandate (intersection (forAttribute items) (forEntities ((== \"a\") . entityKey))) (forEntities ((== \"a\") . entityKey)) universal, createEvolutions = True })\n\
          \policy (OnBehalfOf actor _) _ | principalKey actor == \"assistant\" = Just fullAccess\n\
          \policy _ _ = Nothing\n"
        withPolicy binding = right (guestSources RootEntries ((policyPath,policy) :
          [(p,if relativeName p == "kb.dhall" then "(" <> bytes <> ") // { mandates = Some \"" <> binding <> "\" }"
             else bytes) | (p,bytes) <- files tree]))
    badPolicy <- withPolicy "Queries.total"
    invalidPolicy <- run (compileGuest badPolicy) >>= right
    unless (isLeft invalidPolicy) (fail "Registered non-policy silently accepted")
    governed <- withPolicy "Access.policy"
    governedProgram <- run (compileGuest governed) >>= right >>= right
    selected <- run (describeGuest governedProgram) >>= right >>= right
    unless ([b | G.MandateEntry _ b _ <- checkedEntries selected] == ["Access.policy"])
      (fail "Policy binding missing from checked catalogue")
    let item key = toJSON [String key,String "items",toJSON [String "record",toJSON
          [[String "amount",toJSON [String "scalar",String "decimal",toJSON [String "100"],String "12.34"]]]]]
        raw = toJSON [item "a",item "b"]
    accepted <- right (parseSnapshot raw)
    expected <- right (parseSnapshot (toJSON [item "a"]))
    let readFor acting = do
          let request = G.MandateRead acting raw
          bytes <- run (executeCompiledEntry "mandates" governedProgram
            (Lazy.toStrict (encode (G.Invoke G.mandateEntryName G.NoCaller (toJSON request))))) >>= right
          right (decodeMandateReply accepted bytes)
    who <- right (principal "alice")
    actor <- right (principal "assistant")
    alice <- readFor (Direct who)
    unknown <- readFor (Direct actor)
    delegated <- readFor (OnBehalfOf actor who)
    unless (alice == ReadDecision expected [] False True False
      && delegated == ReadDecision expected [] False False False
      && unknown == ReadDecision K.empty [] False False False)
      (fail "Policy returned unexpected facts or permissions")
    let checked purpose changes = do
          request <- right (changeRequest who accepted purpose changes)
          bytes <- run (executeCompiledEntry "mandates" governedProgram
            (Lazy.toStrict (encode (G.Invoke G.mandateEntryName G.NoCaller (toJSON request))))) >>= right
          pure (checkVerdict request bytes)
        own = K.difference expected K.empty
        other = K.difference accepted expected
    right =<< checked Submit [own]
    right =<< checked Review [own]
    forM_ [(Accept,[]),(Accept,[own]),(Review,[other]),(Submit,[own,other,K.difference expected accepted])] $
      \(purpose,changes) -> do
        verdict <- checked purpose changes
        unless (isLeft verdict) (fail "Policy approved an unauthorised action")
    pairPath <- right (relativePath "src/Pair.hs")
    let pair = "module Pair where\nimport Kyyn.Root\npair = select allEntities ((,) <$> subject <*> subject)\n"
    unsupported <- right (guestSources RootEntries ((pairPath,pair) :
      [(p,if relativeName p == "kb.dhall"
        then "(" <> bytes <> ") // { projections = [{ name = \"unsupportedPair\", implementation = \"Pair.pair\" }] }"
        else bytes) | (p,bytes) <- files tree]))
    tupleResult <- run (compileGuest unsupported) >>= right
    case tupleResult of
      Left issues | all (\needle -> needle `isInfixOf` show issues) ["unsupportedPair","Pair.pair","multiple positional fields are unsupported"] -> pure ()
      _ -> fail ("Expected a located tuple contract rejection: " ++ show tupleResult)
    incomplete <- right (guestSources RootEntries [(p,if relativeName p == "flake.lock"
      then "{\"version\":7,\"root\":\"root\",\"nodes\":{\"root\":{}}}" else bytes) | (p,bytes) <- files tree])
    rejected <- run (compileGuest incomplete) >>= right
    unless (isLeft rejected) (fail "Host repaired an incomplete lock")
  putStrLn "Real host Nix build, retention, describe/invoke and frozen-lock checks passed."

right :: Show e => Either e a -> IO a
right = either (fail . show) pure
