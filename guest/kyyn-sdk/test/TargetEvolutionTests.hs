-- Complete pure preparation/projection/edit boundary with compiled target codecs.
{-# LANGUAGE DataKinds, OverloadedStrings, TypeApplications #-}
module Main (main) where

import Kyyn.Types.KnowledgeBase (Lifetime(..), NamedRecipe(..), RecipeId(..), Recipe(..))
import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Data.Text as Text
import qualified Kyyn.AssertionEdit as A
import qualified Kyyn.AssertionQuery as Q
import qualified Kyyn.Types.Assertion as K
import Kyyn.Attribute (attribute, AttributeDecl, descriptor, bind)
import Kyyn.Types.Vocabulary (checkVocabulary)
import Kyyn.Runtime.AssertionEvolution (evaluateEvolution, prepare, identityEvolution)
import Kyyn.Evolution (assertions,zoom)
import Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..))
import Kyyn.Types.Evidence (EvidenceRef(EvidenceRef))
import Kyyn.Types.Diagnostic (Diagnostic(Diagnostic), DiagnosticLocation(SourceLocation))
import Kyyn.Types.SchemaMetadata
import Kyyn.Types.GuestBuild (RecipeReference(..))
import Kyyn.Evolution.Stored
import Kyyn.Evolution.Target (declare, edit, step)
import Kyyn.Evolution.Preparation (runPlan, withSources, retireRecipe)
import Kyyn.Runtime.TargetEvolution
import Kyyn.Runtime.Bindings (recipeType)
main :: IO ()
main = do
  count <- right (encodeStored (0 :: Integer))
  state <- right (encodeStored False)
  stateType <- right (recipeType @Bool "Current.State")
  total <- right (bind (attribute "total" :: AttributeDecl 'K.One Integer))
  v <- right (checkVocabulary (SchemaMetadata [] []) [("Schema.total",descriptor total)])
  e <- right (K.entityId "one")
  row <- right (K.parseRow "[\"one\",\"total\",[\"scalar\",\"integer\",[],\"0\"]]")
  let recipe = StoredRecipe (OpenAgent Ordinary "Review") (Just "Current.State") state
      working = A.Working v (K.assert K.One row K.empty)
      initial = Snapshot working [NamedRecipe (RecipeId "weekly") recipe]
      reason = Rationale "Target migration" []
      run = evaluateEvolution [Q.Handle total] [RecipeBinding (OpenState "Current.State") stateType] reason
  (result,steps) <- right (run identityEvolution initial)
  assert "identity changed input" (result == initial)
  assert "explicit target projection" (case steps of
    [Observation TargetProjection _ [] before after] -> before == initial && before == after
    _ -> False)
  let set why n = A.migrateAttribute @Integer why "total" total (\_ _ -> Right [n])
      mutate = edit reason (zoom assertions (A.assert e total 4))
      evolution = prepare (set reason 3) mutate
  (changed,observations) <- right (run evolution initial)
  (_,Snapshot (A.Working _ k) _,_) <- right (runPlan (pure ()) changed)
  typed <- right (Q.openRoot v [Q.Handle total] k)
  assert "typed edit" (Q.runQueryOn typed (Q.lookupOne e total) == Just 4)
  assert "step origins/order lost" ([origin | Observation origin _ [] _ _ <- observations] == [Authored,TargetProjection,Authored])
  assert "chain broken" (and [after == before |
    (Observation _ _ _ _ after,Observation _ _ _ before _) <- zip observations (drop 1 observations)])
  let schema = [Modify (Module "Schema")]
      registration = [Add (Query "totals"), Remove (View "old")]
      why = Rationale "Review totals" [EvidenceRef "source" "connection" "items" ["one"]]
      setTotal = set why
      readTotal = sum . map snd <$> A.readAttributeValues @Integer "total"
      scoped = withSources schema $ do
        original <- readTotal
        setTotal (original + 3)
        readTotal
      mixed = step why registration (zoom assertions $ do
        original <- A.queryEdit (Q.lookupOne e total)
        A.assert e total (maybe 1 (+1) original))
      page = [Add (Page "views/totals.html")]
      proposal = prepare (scoped >> pure ()) (mixed <> declare reason page)
  (computed,_,_) <- right (runPlan scoped initial)
  assert "withSources discarded read result" (computed == 3)
  (final,claimed) <- right (run proposal initial)
  assert "claims changed the data result" (final == changed)
  assert "step scope, rationale or data boundaries lost" (case claimed of
    [Observation Authored a ds start prepared,
     Observation TargetProjection b [] input projected,
     Observation Authored c ms previous edited,
     Observation Authored d ps before after] ->
       (a,b,c,d) == (why,reason,why,reason) && (ds,ms,ps) == (schema,registration,page)
         && start == initial && prepared == input && projected == previous
         && previous /= edited && edited == before && before == after
    _ -> False)
  (_,_,nested) <- right (runPlan (setTotal 1 >> withSources schema (withSources page (setTotal 2))) initial)
  assert "nested claims lost or attached to earlier mutation" (case nested of
    [Observation Authored _ [] _ _,Observation Authored _ ds _ _] -> ds == schema ++ page
    _ -> False)
  let rejectsClaims label action = assert label (case run action initial of
        Left (EvolutionFailure [Diagnostic _ "evolution.declarations" _ (Just (SourceLocation file line column))]) ->
          "TargetEvolutionTests.hs" `Text.isSuffixOf` file && line > 0 && column > 0
        _ -> False)
  rejectsClaims "invalid step path" (prepare (pure ()) (step reason [Add (Page "../page")] (pure ())))
  rejectsClaims "invalid preparation path" (prepare (withSources [Remove (SupportingFile "/absolute")] (setTotal 1)) mempty)
  mapM_ (\bad -> rejectsClaims "invalid declare path" (prepare (pure ()) (declare reason [Modify (Page bad)])))
    ["", ".", "/abs", "a//b", "a/../b", "a/", "a:b", "a\\b", "a\0b"]
  rejectsClaims "empty declare" (prepare (pure ()) (declare reason []))
  rejectsClaims "empty withSources" (prepare (withSources [] (setTotal 1)) mempty)
  rejectsClaims "read counted as mutation" (prepare (withSources schema (readTotal >> pure ())) mempty)
  rejectsClaims "two mutations accepted" (prepare (withSources schema (setTotal 1 >> setTotal 2)) mempty)
  let reject label snapshot = assert label (isLeft (run identityEvolution snapshot))
  reject "empty recipe ID accepted" (Snapshot working [NamedRecipe (RecipeId "") recipe])
  reject "duplicate recipe IDs accepted" (Snapshot working (replicate 2 (NamedRecipe (RecipeId "weekly") recipe)))
  rogue <- right (K.parseRow "[\"one\",\"unknown\",true]")
  reject "unknown attribute" (Snapshot (A.Working v (K.assert K.One rogue K.empty)) [])
  let withState name x = Snapshot working
        [NamedRecipe (RecipeId "weekly") (StoredRecipe (OpenAgent Ordinary "Review") (Just name) x)]
      obsolete = withState "Absent.State" state
  reject "unresolved recipe retained" obsolete
  reject "wrong recipe state accepted" (withState "Current.State" count)
  _ <- right (run (prepare (retireRecipe reason (RecipeId "weekly")) mempty) obsolete)
  putStrLn "Target projection and edit checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
