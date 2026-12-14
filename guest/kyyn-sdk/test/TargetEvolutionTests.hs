-- Complete pure preparation/projection/edit boundary with compiled target codecs.
-- Exercises empty collection defaults, explicit residual fields, retained recipe
-- checks and edited output invariants. No compiler discovery or host publication.
{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies, OverloadedStrings, TypeApplications #-}
module Main (main) where

import Kyyn.Types.KnowledgeBase (Lifetime(..))
import Control.Monad (unless)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Kyyn.Contract (Contract)
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..))
import Kyyn.Types.Evidence (EvidenceRef(EvidenceRef))
import Kyyn.Types.Diagnostic (Diagnostic(Diagnostic), DiagnosticLocation(SourceLocation))
import Kyyn.Types.SchemaMetadata
import Kyyn.Types.GuestBuild (RecipeReference(..))
import Kyyn.Types.KnowledgeBase (Recipe(..), RecipeId(..))
import Kyyn.Evolution.Stored
import Kyyn.Evolution.Target
import Kyyn.Evolution.Preparation
import Kyyn.Runtime.TargetEvolution
import Kyyn.Runtime.Bindings (recipeType)
import qualified Kyyn.Recipe.Internal as Typed
import Kyyn.Edit (get, put)

data Root = Root { people :: [Fact Text], additional :: [Fact Text], total :: Integer }
  deriving stock (Eq, Show, Generic) deriving anyclass Contract

main :: IO ()
main = do
  value <- right (encodeFact (Fact (FactId "one") ("Ada" :: Text)))
  count <- right (encodeStored (0 :: Integer))
  state <- right (encodeStored False)
  stateType <- right (recipeType @Bool "Current.State")
  let metadata = SchemaMetadata [] [] [CollectionDecl "people" "people" [], CollectionDecl "additional" "additional" []]
      recipe = StoredRecipe (OpenAgent Ordinary "Review") (Just "Current.State") state
      initial = StoredSnapshot [("total",count)] [("people",[Fact (FactId "one") value])] [Fact (FactId "weekly") recipe]
      reason = Rationale "Target migration" []
  binding <- right (targetBinding @Root metadata [RecipeBinding (OpenState "Current.State") stateType])
  (result,steps) <- right (evaluateEvolution binding reason identityEvolution initial)
  assert "target empty collection not introduced" (case result of
    Typed.KnowledgeBase (Root [_] [] 0) [_] -> True
    _ -> False)
  assert "target projection is not explicitly observed" (case steps of
    [Observation TargetProjection _ [] before (StoredSnapshot _ collections _)] ->
      before == initial && lookup "additional" collections == Just []
    _ -> False)
  let mutate = edit reason $ do
        Typed.KnowledgeBase (Root facts extras _) recipes <- get
        put (Typed.KnowledgeBase (Root facts extras 4) recipes)
      evolution = prepare (putField reason (TargetField "total") (3 :: Integer)) mutate
  (changed,observations) <- right (evaluateEvolution binding reason evolution initial)
  assert "typed edits not applied after preparation" (case changed of Typed.KnowledgeBase (Root _ _ 4) _ -> True; _ -> False)
  assert "step origins/order lost" ([origin | Observation origin _ [] _ _ <- observations] == [Authored,TargetProjection,Authored])
  assert "chain broken" (and [after == before |
    (Observation _ _ _ _ after,Observation _ _ _ before _) <- zip observations (drop 1 observations)])
  let schema = [Modify (Module "Schema")]
      registration = [Add (Query "totals"), Remove (View "old")]
      why = Rationale "Review totals" [EvidenceRef "source" "connection" "items" ["one"]]
      setTotal n = putField why (TargetField "total") (n :: Integer)
      scoped = withSources schema $ do
        original <- readField @Integer "total"
        setTotal (original + 3)
        readField @Integer "total"
      mixed = step why registration $ do
        Typed.KnowledgeBase (Root facts extras n) recipes <- get
        put (Typed.KnowledgeBase (Root facts extras (n + 1)) recipes)
      page = [Add (Page "views/totals.html")]
      proposal = prepare (scoped >> pure ()) (mixed <> declare reason page)
  (computed,_,_) <- right (runPreparation scoped initial)
  assert "withSources discarded read result" (computed == 3)
  (final,claimed) <- right (evaluateEvolution binding reason proposal initial)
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
  (_,_,nested) <- right (runPreparation (setTotal 1 >> withSources schema (withSources page (setTotal 2))) initial)
  assert "nested claims lost or attached to earlier mutation" (case nested of
    [Observation Authored _ [] _ _,Observation Authored _ ds _ _] -> ds == schema ++ page
    _ -> False)
  let rejectsClaims label action = assert label (case evaluateEvolution binding reason action initial of
        Left (EvolutionFailure [Diagnostic _ "evolution.declarations" _ (Just (SourceLocation file line column))]) ->
          "TargetEvolutionTests.hs" `Text.isSuffixOf` file && line > 0 && column > 0
        _ -> False)
  rejectsClaims "invalid step path" (prepare (pure ()) (step reason [Add (Page "../page")] (pure ())))
  rejectsClaims "invalid preparation path" (prepare (withSources [Remove (SupportingFile "/absolute")] (setTotal 1)) mempty)
  mapM_ (\bad -> rejectsClaims "invalid declare path" (prepare (pure ()) (declare reason [Modify (Page bad)])))
    ["", ".", "/abs", "a//b", "a/../b", "a/", "a:b", "a\\b", "a\0b"]
  rejectsClaims "empty declare" (prepare (pure ()) (declare reason []))
  rejectsClaims "empty withSources" (prepare (withSources [] (setTotal 1)) mempty)
  rejectsClaims "read counted as mutation" (prepare (withSources schema (readField @Integer "total" >> pure ())) mempty)
  rejectsClaims "two mutations accepted" (prepare (withSources schema (setTotal 1 >> setTotal 2)) mempty)
  let reject label snapshot = assert label (isLeft (evaluateEvolution binding reason identityEvolution snapshot))
  reject "missing residual field defaulted" (StoredSnapshot [] [("people",[])] [])
  reject "extra residual field ignored" (StoredSnapshot [("total",count),("extra",count)] [] [])
  reject "old collection silently dropped" (StoredSnapshot [("total",count)] [("old",[])] [])
  reject "member/envelope mismatch accepted" (StoredSnapshot [("total",count)] [("people",[Fact (FactId "wrong") value])] [])
  reject "duplicate members accepted" (StoredSnapshot [("total",count)] [("people",replicate 2 (Fact (FactId "one") value))] [])
  reject "unresolved recipe retained" (StoredSnapshot [("total",count)] []
    [Fact (FactId "weekly") (StoredRecipe (OpenAgent Ordinary "Review") (Just "Absent.State") state)])
  reject "wrong recipe state accepted" (StoredSnapshot [("total",count)] []
    [Fact (FactId "weekly") (StoredRecipe (OpenAgent Ordinary "Review") (Just "Current.State") count)])
  let obsolete = StoredSnapshot [("total",count)] []
        [Fact (FactId "weekly") (StoredRecipe (OpenAgent Ordinary "Review") (Just "Absent.State") state)]
  _ <- right (evaluateEvolution binding reason (prepare (retireRecipe reason (RecipeId "weekly")) mempty) obsolete)
  assert "invalid typed output accepted" (isLeft (evaluateEvolution binding reason
    (prepare (pure ()) (edit reason $ do
      Typed.KnowledgeBase (Root _ extras n) recipes <- get
      put (Typed.KnowledgeBase (Root (replicate 2 (Fact (FactId "one") "Ada")) extras n) recipes))) initial))
  putStrLn "Target projection and edit checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
