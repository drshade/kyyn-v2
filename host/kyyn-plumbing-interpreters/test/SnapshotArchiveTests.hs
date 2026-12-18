-- Hermetic report archive: heterogeneous changed values retain inferred
-- types, including unused empty/None annotations, without an old Root contract.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import qualified Kyyn.Types.Assertion as K
import Kyyn.Domain.Vocabulary (checkElements)
import Kyyn.Types.Vocabulary (checkVocabulary)
import Kyyn.Types.KnowledgeBase (Lifetime(..), RecipeId(..))
import Control.Monad (unless)
import Data.Aeson.Types (parseEither)
import Data.Aeson (object, (.=), Value(..))
import qualified Data.ByteString as Bytes
import Data.List (isInfixOf)
import Kyyn.Domain.Diagnostic (Diagnostic(..))
import Data.Either (isLeft)
import Effectful (runPureEff)
import Kyyn.Domain.Evolution (evolutionId)
import Kyyn.Domain.DataType (Shape(..), ScalarKind(..))
import Kyyn.Domain.StoredSnapshot
import Kyyn.Domain.EvolutionScope (ScopeReport(..), SourceEffect(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..), SourceDelta(..))
import Kyyn.Domain.Path (relativePath)
import Data.List.NonEmpty (NonEmpty(..))
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.Recipe (RecipeDefinition(..))
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import Kyyn.Types.Evolution (Rationale(..), Declaration(..), Subject(..), declarationValue)
import Kyyn.Types.Wire (encodeWire, parseWire)
import Kyyn.Plumbing.Protocol.ScopeArchive (parseDeclaration)
import Kyyn.Plumbing.Interpreter.DhallHandling (runDhallHandling)
import Kyyn.Plumbing.Protocol.SnapshotArchive

main :: IO ()
main = do
  row <- right (K.parseRow "[\"acme\",\"retired\",\"Ours\"]")
  target <- right (checkVocabulary (SchemaMetadata [] []) []) >>= right . checkElements
  identity <- right (evolutionId "000001-archive")
  let text = Scalar TextScalar
      old = RecordedValue (Record [("id",text),("value",Scalar IntegerScalar)])
        (object ["id" .= String "one","value" .= String "7"])
      new = RecordedValue (Record [("id",text),("value",Record [("amount",Scalar IntegerScalar),("note",text)])])
        (object ["id" .= String "one","value" .= object ["amount" .= String "7","note" .= String "migrated"]])
      none shape = RecordedValue (Optional shape) (object ["tag" .= String "None"])
      state = RecordedValue (Record [("seen",List text)]) (object ["seen" .= ([] :: [String])])
      reason = Rationale "Archive migration" []
      saved = RecordedRecipe (OpenRecipe Ordinary "Review" "State")
      steps = [SnapshotStep Authored reason
        [KnowledgeChange (Withdrawn row),
         SnapshotRecipeChange (RecipeId "optional") (Just (saved (none text))) (Just (saved (none (Scalar BoolScalar)))),
         SnapshotRecipeChange (RecipeId "migrate") (Just (saved old)) (Just (saved new)),
         SnapshotRecipeChange (RecipeId "review") Nothing (Just (RecordedRecipe (OpenRecipe Ordinary "Review" "State") state))],
        SnapshotStep TargetProjection reason []]
      encode = runPureEff . runDhallHandling . encodeAssertionArchive identity target
      decode = runPureEff . runDhallHandling . decodeAssertionArchive
      path = either error id . relativePath
      modulePath = path "src/Review.hs"
      pagePath = path "views/old.html"
      file = path "binary"
      claim = Modify (Module "Review")
      scope = ScopeReport [[claim,Add (Query "stale"),Add (ProjectionBinding "tasks"),Modify (AttributeBinding "Schema.todo")],[]]
        [SourceEffect claim (modulePath :| []), SourceEffect (Remove (Page pagePath)) (pagePath :| []),
         SourceEffect (Add (SupportingFile file)) (file :| [])]
      deltas = [Modified modulePath "before" "after", Removed pagePath "", Added file (Bytes.pack [0,255,1])]
      report = EvolutionReport [] steps scope deltas
      throughWire declaration = encodeWire (declarationValue id declaration) >>= parseWire . Bytes.concat >>= parseEither parseDeclaration
  assert "guest path claim lost" (throughWire (Add (Page "views/old.html")) == Right (Add (Page pagePath)))
  assert "guest singleton lost" (throughWire (Modify ValidatorBinding) == Right (Modify ValidatorBinding))
  assert "guest name lost" (throughWire (Remove (Query "obsolete")) == Right (Remove (Query "obsolete")))
  assert "unsafe claim path accepted" (isLeft (throughWire (Add (SupportingFile "../outside"))))
  vocabulary <- right (checkVocabulary (SchemaMetadata [] []) []) >>= right . checkElements
  let retired = EvolutionReport []
        [SnapshotStep Authored reason [KnowledgeChange (Withdrawn row)],SnapshotStep TargetProjection reason []]
        (ScopeReport [[Remove (AttributeBinding "Schema.retired")],[]] []) []
      restore = runPureEff . runDhallHandling . decodeAssertionArchive
  archived <- right (runPureEff (runDhallHandling (encodeAssertionArchive identity vocabulary retired)))
  assert "retired assertion lost" (restore archived == Right (identity,vocabulary,retired))
  bytes <- right (encode report)
  assert "ordinary report gained a policy dependency" (not ("MandateBinding" `Bytes.isInfixOf` bytes))
  assert "ordinary report gained a manifesto dependency" (not ("Manifesto" `Bytes.isInfixOf` bytes))
  let kb = path "kb.dhall"
      purposeReport = EvolutionReport [] steps (ScopeReport [[],[]]
        [SourceEffect (Add Manifesto) (kb :| [])]) [Modified kb "before" "after"]
      both = EvolutionReport [] steps (ScopeReport [[Remove Manifesto,Add MandateBinding],[]] []) []
      policyReport = EvolutionReport [] steps (ScopeReport [[],[]]
        [SourceEffect (Add MandateBinding) (kb :| [])]) [Modified kb "before" "after"]
      claimOnly = EvolutionReport [] steps (ScopeReport [[Remove MandateBinding],[]] []) []
  mapM_ (\sample -> do
    encoded <- right (encode sample)
    assert "definition report changed" (decode encoded == Right (identity,target,sample))) [policyReport,claimOnly,purposeReport,both]
  (owner,contract,restored) <- right (decode bytes)
  assert "archive identity/target changed" (owner == identity && contract == target)
  assert "stored shape/value report changed" (restored == report)
  repeated <- right (encode restored)
  assert "archive bytes are nondeterministic" (bytes == repeated)
  let emptyReport = EvolutionReport [] [] (ScopeReport [] []) []
      reject label reportScope diff = assert label (isLeft (encode (EvolutionReport [] steps reportScope diff)))
  empty <- right (encode emptyReport)
  (_,_,emptySteps) <- right (decode empty)
  assert "empty catalogue cannot roundtrip" (emptySteps == emptyReport)
  reject "duplicate delta" scope (deltas ++ deltas)
  reject "missing delta" scope (drop 1 deltas)
  reject "missing claims" (ScopeReport [] []) []
  reject "projection claim" (ScopeReport [[],[claim]] []) []
  reject "invalid package link" (ScopeReport [[],[]] [PackageEffect (Add (PluginPackage "mail"))]) []
  reject "mismatched paths" (ScopeReport [[],[]] [SourceEffect claim (file :| [])]) [Added file "x"]
  assert "imported report accepted" (isLeft (decode "./external.dhall"))
  assert "truncated report accepted" (isLeft (decode (Bytes.take (Bytes.length bytes `div` 2) bytes)))
  case decode "{ steps = [] : List { changes : List < Fact : Text | Field : Text | Recipe : Text > } }" of
    Left (Diagnostic _ _ message _ : _) | "predates typed assertions" `isInfixOf` show message -> pure ()
    _ -> fail "Old report omitted the typed assertion diagnostic"
  assert "wrong report format accepted" (isLeft (decode "{ format = \"other\" }"))
  putStrLn "Structural report archives roundtrip deterministically without historical contracts"
assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
