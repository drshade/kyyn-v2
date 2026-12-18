{-# LANGUAGE OverloadedStrings #-}
-- Semantic comparison of captured code, with no compiler or Git handlers.
module EvolutionScopeTests (evolutionScopeTests) where

import Control.Monad (unless, forM_)
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Text as Text
import Effectful (runPureEff)
import Kyyn.Domain.Diagnostic (Diagnostic(Diagnostic))
import Kyyn.Domain.EvolutionReport (PluginChange(..), SourceDelta(..))
import Kyyn.Domain.EvolutionScope
import Kyyn.Domain.FileTree (fileTree)
import Kyyn.Domain.Git (TreePath(WholeTree), gitRevision)
import Kyyn.Domain.Path (directoryScope, relativePath)
import Kyyn.Domain.Plugin (PluginOrigin(..), PluginRepository(..), pluginName)
import Kyyn.Domain.StoragePath (encodeComponent)
import Kyyn.Plumbing.Interpreter.DhallHandling (runDhallHandling)
import Kyyn.Plumbing.Protocol.Plugin (encodeOrigin)
import Kyyn.Porcelain.Interpreter.EvolutionScope (checkScope)
import Kyyn.Types.Evolution (Declaration(..), Subject(..))

evolutionScopeTests :: ByteString -> IO ()
evolutionScopeTests manifest = do
  let path = either error id . relativePath
      tree entries = either error id (fileTree [(path p,b) | (p,b) <- entries])
      code definition entries = tree (("kb.dhall",definition):entries)
      check before after claims = runPureEff (runDhallHandling (checkScope before after claims))
      compareTrees before after claims = either (fail . show) pure (check before after claims)
      assert label value = unless value (fail label)
      base = code manifest []
      override fields = "(" <> manifest <> ") // { " <> fields <> " }"
      query name = "{ name = \"" <> name <> "\", description = \"Test\", implementation = \"Q.run\", inputType = \"Q.In\", inputMetadata = \"Q.input\", resultType = \"Q.Out\", resultMetadata = \"Q.output\" }"
      queries x y = "queries = [" <> query x <> "," <> query y <> "]"
      target = code (override (queries "one" "two" <> ", model = Some { provider = < OpenAI | Anthropic >.OpenAI, model = \"fixture\", credential = \"TEST\" }")) []
      declarations = [[],[Add (Query "one"),Add (Query "two")],[Add ModelConfiguration]]
      kb = path "kb.dhall" :| []
      registration ref = "{ name = \"person\", implementation = \"" <> ref <> "\" }"
      registered refs = code (override ("projections = [" <> refs <> "]")) []
      initial = registered (registration "People.person")
      revised = registered (registration "People.contact")
  let first = code (override "manifesto = \"One\"") []
      second = code (override "manifesto = \"Two\"") []
      mixed = code (override "manifesto = \"Two\", validator = \"New.validate\"") []
  forM_ [(base,first,Add),(first,second,Modify),(second,base,Remove)] $ \(before,after,change) -> do
    let claim = change Manifesto
    (observed,_,_) <- compareTrees before after [[claim]]
    assert "manifesto change lost" (observed == ScopeReport [[claim]] [SourceEffect claim kb])
    (unclaimed,_,_) <- compareTrees before after [[Modify DefinitionSource]]
    assert "manifesto change hidden" (not (null (scopeProblems unclaimed)))
  (combined,_,_) <- compareTrees base mixed [[Add Manifesto,Modify ValidatorBinding]]
  assert "mixed manifesto edit" (null (scopeProblems combined))
  case check base (code (override "manifesto = True") []) [] of
    Left _ -> pure ()
    Right _ -> fail "non-text manifesto accepted"
  let governed ref = code (override ("mandates = Some \"" <> ref <> "\"")) []
      installed = governed "Access.policy"
      replacement = governed "Other.policy"
      disabled = code (override "mandates = None Text") []
  forM_ [(base,installed,Add),(disabled,installed,Add),(installed,replacement,Modify),
         (installed,disabled,Remove),(installed,base,Remove)] $ \(before,after,change) -> do
    let claim = change MandateBinding
    (observed,_,_) <- compareTrees before after [[claim]]
    assert "policy registration lost" (observed == ScopeReport [[claim]] [SourceEffect claim kb])
    (unclaimed,_,_) <- compareTrees before after []
    assert "unclaimed policy change" (not (null (scopeProblems unclaimed)))
  (spelling,_,_) <- compareTrees base disabled [[Modify DefinitionSource]]
  assert "absent and None are the same policy" (null (scopeProblems spelling))
  forM_ [(base,initial,Add),(initial,revised,Modify),(revised,base,Remove)] $ \(before,after,change) -> do
    let claim = change (ProjectionBinding "person")
    (observed,_,_) <- compareTrees before after [[claim]]
    assert "projection binding lost" (observed == ScopeReport [[claim]] [SourceEffect claim kb])
  assert "duplicate projection accepted" (case check base
    (registered (registration "People.person" <> "," <> registration "People.contact")) [] of
      Left _ -> True
      Right _ -> False)
  (report@(ScopeReport retained effects),_,_) <- compareTrees base target declarations
  assert "registration or model lost" (retained == declarations && null (scopeProblems report) &&
    length effects == 3 && all (\claim -> SourceEffect claim kb `elem` effects) (concat declarations))
  (incomplete@(ScopeReport _ observed),_,_) <- compareTrees base target [[],[Add (Query "one")]]
  assert "claims controlled observation" (observed == effects && length (scopeProblems incomplete) == 2)
  let edited = code (override "validator = \"New.validate\", views = [{ name = \"summary\", description = \"Test\", path = \"views/home/index.html\" }]") [("views/home/index.html","page")]
  (viewReport,_,_) <- compareTrees edited base [[Modify ValidatorBinding,Remove (View "summary"),Remove (Page (path "views/home/index.html"))]]
  assert "registration removal, page removal and validator change conflated" (null (scopeProblems viewReport))
  (cosmetic,_,_) <- compareTrees (code (override (queries "one" "two")) []) (code (override (queries "two" "one")) []) []
  assert "registration order changed semantics" (cosmetic == ScopeReport [] [SourceEffect (Modify DefinitionSource) kb])
  (unchanged,_,_) <- compareTrees base base [[Modify DefinitionSource]]
  assert "identical definition justified a declaration" (length (scopeProblems unchanged) == 1)
  forM_ [("base",tree [],base),("target",base,code "True" [])] $ \(side,before,after) ->
    assert "unreadable definition treated as empty" (case check before after [] of
      Left (Diagnostic _ _ message _ : _) -> (side <> " kb.dhall") `Text.isInfixOf` message
      _ -> False)
  let example = "examples/" ++ encodeComponent "weekly review" ++ "/"
      old = code manifest [("src/Old.hs","old"),(example ++ "expected.dhall","old"),("assertions.jsonl","old")]
      new = code manifest [("src/A/B.lhs","new"),(example ++ "arguments.dhall","new"),("recipes.dhall","new"),
        ("views/home/index.html","page"),("flake.nix","build"),("flake.lock","lock"),("support","support"),
        ("plugins/config/mail.dhall","config")]
      shared = [Add (Module "A.B"),Add (Page (path "views/home/index.html")),Add (SupportingFile (path "support"))]
      exclusive = [Remove (Module "Old"),Modify (Example "weekly review"),Add BuildDefinition,Add DependencyLock,
        Add (PluginConfiguration "mail")]
  (filesReport@(ScopeReport _ changes),_,fileDiff) <- compareTrees old new [shared,[],exclusive ++ shared]
  assert "file classification or cross-step sharing" (null (scopeProblems filesReport) &&
    sort (map effectClaim changes) == sort (exclusive ++ shared))
  let (reviewed,unclaimed) = reviewScope filesReport
  assert "shared effects should appear under both rationales in declaration order"
    (null unclaimed && map (map effectClaim . fst) reviewed == [shared,[],exclusive ++ shared])
  assert "materialised files leaked into the source diff" (length fileDiff == 9)
  assert "example paths lost" (SourceEffect (Modify (Example "weekly review"))
    (path (example ++ "arguments.dhall") :| [path (example ++ "expected.dhall")]) `elem` changes)
  let one = Add (Query "one")
      problems steps = [message | Diagnostic _ _ message _ <- scopeProblems (ScopeReport steps [SourceEffect one kb])]
  forM_ [([[one,one]],"duplicate"),([[one],[],[one]],"steps 1, 3"),
         ([[Modify (Query "one")]],"step 1"),([[one],[Remove (Query "one")]],"conflicting")] $ \(steps,expected) ->
    assert "scope problem lost step or path" (any (\m -> Text.isInfixOf expected m && Text.isInfixOf "kb.dhall" m) (problems steps))
  let conflict = Remove (Query "one")
      observedQuery = SourceEffect one kb
  assert "conflicting declarations must not verify an observed change"
    (reviewScope (ScopeReport [[one],[conflict]] [observedQuery]) ==
      ([([],[one]),([],[conflict])],[observedQuery]))
  let stale = ScopeReport [[Add (Page (path "views/home/index.html"))]] []
  assert "stale page diagnostic exposes internal path type" (case scopeProblems stale of
    [Diagnostic _ _ message _] -> "Page \"views/home/index.html\"" `Text.isInfixOf` message && "step" `Text.isInfixOf` message
    _ -> False)
  directory <- either fail pure (directoryScope "/fixture")
  revision <- either fail pure (gitRevision (replicate 40 'a'))
  name <- either fail pure (pluginName "mail")
  let origin = PluginOrigin (LocalRepository directory) WholeTree revision
  bytes <- either (fail . show) pure (runPureEff (runDhallHandling (encodeOrigin origin)))
  let package content = code manifest [("plugins/packages/mail/origin.dhall",bytes),("plugins/packages/mail/source/M.hs",content)]
      packageName = PluginPackage "mail"
  (packageReport,plugins,packageDiff) <- compareTrees (package "old") (package "new") [[Modify packageName]]
  assert "package paths or provenance lost" (packageReport == ScopeReport [[Modify packageName]] [PackageEffect (Modify packageName)]
    && packageDiff == [Modified (path "plugins/packages/mail/source/M.hs") "old" "new"]
    && plugins == [PluginChange name (Just origin) (Just origin) [path "source/M.hs"]])
  forM_ [(base,package "new",Add packageName),(package "old",base,Remove packageName)] $ \(before,after,operation) -> do
    (scope,_,_) <- compareTrees before after [[operation]]
    assert "package presence lost" (scope == ScopeReport [[operation]] [PackageEffect operation])
  forM_ [[],[[Remove packageName]]] $ \claims -> do
    (scope,_,_) <- compareTrees base (package "new") claims
    assert "missing or wrong package claim passed" (not (null (scopeProblems scope)))
  putStrLn "Independent evolution source comparison and declaration matching passed."
