{-# LANGUAGE OverloadedStrings #-}
-- | The guest supplies observations. Only the host derives the changes.
module Kyyn.Porcelain.Protocol.AssertionEvolution
  ( checkEvolution, readReply, states, attributeChanges, EvolutionSource(..) ) where

import Control.Monad (unless, forM_)
import Data.Aeson (Value, (.:))
import Data.Aeson.Types (parseEither, Parser)
import Data.Bifunctor (first)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic, ValidationReport(..))
import Kyyn.Domain.EvolutionScope (Claim)
import Kyyn.Domain.Recipe (RecipeDefinition(..), checkRecipeDefinitions)
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.StoredSnapshot
import Kyyn.Plumbing.Protocol.Validation (parseReport)
import Kyyn.Porcelain.Protocol.AssertionStore (checkKnowledge)
import Kyyn.Plumbing.Protocol.ScopeArchive (parseDeclaration)
import Data.Aeson (Object, withObject, withArray, Key)
import qualified Data.Aeson.KeyMap as Keys
import Data.List (sort)
import Data.Foldable (toList)
import Kyyn.Types.Evidence (EvidenceRef(..))
import Kyyn.Types.Evolution (Declaration(..), Subject(..), Rationale(..))
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..), FlowEntryRef(..))
import Kyyn.Types.SnapshotWire
import Kyyn.Domain.Vocabulary (CheckedVocabulary)

data EvolutionSource = Workspace | SelectedRecipe Text | ProjectionOnly deriving Eq

-- Compare the two manifest registrations, even when old source cannot compile.
attributeChanges :: [Text] -> [Text] -> [Claim]
attributeChanges before after =
  map (Remove . AttributeBinding) (removed before after) ++ map (Add . AttributeBinding) (removed after before)
  where removed a b = Set.toAscList (Set.difference (Set.fromList a) (Set.fromList b))

-- Independent input, projection and candidate supplied by the caller.
checkEvolution :: EvolutionSource -> CheckedVocabulary -> Rationale -> EvolutionSnapshot
  -> EvolutionSnapshot -> EvolutionSnapshot -> Value -> Either [Diagnostic] ([SnapshotStep],[[Claim]])
checkEvolution source vocabulary explanation input projected candidate raw = do
  (final,steps) <- readReply source raw
  unless (final == candidate) (bad "Candidate differs from the guest result")
  case [(why,b,a) | (TargetProjection,why,_,b,a) <- steps] of
    [(why,EvolutionSnapshot before _,after@(EvolutionSnapshot k _))] -> do
      unless (why == explanation && after == projected) (bad "Unexpected target projection")
      unless (before == k) (bad "Projection changed assertions")
    _ -> bad "Expected exactly one target projection"
  let prior = input : [a | (_,_,_,_,a) <- steps]
      next = [b | (_,_,_,b,_) <- steps] ++ [candidate]
  unless (prior == next) (bad "Discontinuous evolution observations")
  let (preparation,typed) = break (\(origin,_,_,_,_) -> origin == TargetProjection) steps
  unless (source == Workspace || null preparation) (bad "Only workspace evolutions may prepare data")
  unless (source /= ProjectionOnly || length typed == 1) (bad "Projection reply included edits")
  forM_ prior $ \snapshot -> do
    _ <- checkRecipeDefinitions [NamedRecipe key definition | NamedRecipe key (RecordedRecipe definition _) <- states snapshot]
    pure ()
  forM_ typed $ \(_,_,_,_,EvolutionSnapshot k _) -> do
    _ <- checkKnowledge vocabulary k
    pure ()
  case source of
    SelectedRecipe selected -> do
      let EvolutionSnapshot _ initial = input
          fixed xs = [(name,definition) | (name,RecipeWire definition _) <- xs]
      unless (selected `elem` map fst initial && input == projected) (bad "Recipe requires its selected input")
      forM_ prior $ \(EvolutionSnapshot _ recipes) ->
        unless (fixed recipes == fixed initial && filter ((/= selected) . fst) recipes == filter ((/= selected) . fst) initial)
          (bad "Recipe changed definitions or another recipe")
    _ -> pure ()
  pure ([SnapshotStep origin reason (changes old new) | (origin,reason,_,old,new) <- steps],
        [claims | (_,_,claims,_,_) <- steps])
  where
    problem = pure . errorDiagnostic "evolution.observation"
    bad = Left . problem
    changes old@(EvolutionSnapshot k _) new@(EvolutionSnapshot k' _) =
      snapshotChanges (StoredSnapshot k (states old)) (StoredSnapshot k' (states new))

readReply :: EvolutionSource -> Value -> Either [Diagnostic] (EvolutionSnapshot,[(StepOrigin,Rationale,[Claim],EvolutionSnapshot,EvolutionSnapshot)])
readReply source raw = first (pure . errorDiagnostic "evolution.observation") (parseEither parseReply raw) >>= id
  where
    mode = case source of Workspace -> AdHocSource; SelectedRecipe _ -> RecipeSource; ProjectionOnly -> ProjectionSource
    parseReply = exact "Evolution reply" ["tag","value"] $ \o -> do
      tag <- o .: "tag" :: Parser Text
      payload <- o .: "value"
      case tag of
        "Rejected" -> do
          ValidationReport diagnostics <- parseReport payload
          if null diagnostics then fail "Missing rejection diagnostic" else pure (Left diagnostics)
        "Succeeded" -> exact "Result" ["after","steps"] (\fields -> do
          result <- fields .: "after" >>= parseEvolutionSnapshot
          steps <- fields .: "steps" >>= traverse (parseObservationWith parseEvolutionSnapshot mode)
          pure (Right (result,steps))) payload
        _ -> fail "Unknown evolution reply"

states :: EvolutionSnapshot -> [NamedRecipe RecordedRecipe]
states (EvolutionSnapshot _ recipes) =
  [NamedRecipe (RecipeId name) (RecordedRecipe (method definition) (RecordedValue (inferredShape shape) value))
  | (name,RecipeWire definition (ValueWire shape value)) <- recipes]
  where
    method (OpenWire lifetime instructions name) = OpenRecipe lifetime instructions (T.unpack name)
    method (ClosedWire lifetime flow) = ClosedRecipe lifetime (FlowEntryRef flow)

data ObservationSource = AdHocSource | RecipeSource | ProjectionSource deriving Eq

parseObservationWith :: (Value -> Parser snapshot) -> ObservationSource -> Value
  -> Parser (StepOrigin,Rationale,[Claim],snapshot,snapshot)
parseObservationWith parseSnapshot source = exact "Observation" ["origin","rationale","declarations","before","after"] $ \fields -> do
  label <- fields .: "origin" :: Parser Text
  origin <- case label of "authored" -> pure Authored; "target-projection" -> pure TargetProjection; _ -> fail "Unknown observation origin"
  claims <- fields .: "declarations" >>= list parseDeclaration
  unless (null claims || (origin == Authored && source == AdHocSource))
    (fail "Only authored ad hoc steps can carry source declarations")
  (origin,,claims,,) <$> (fields .: "rationale" >>= rationale) <*>
    (fields .: "before" >>= parseSnapshot) <*> (fields .: "after" >>= parseSnapshot)
  where
    rationale = exact "Rationale" ["explanation","evidence"] $ \fields ->
      Rationale <$> fields .: "explanation" <*> (fields .: "evidence" >>= list evidence)
    evidence = exact "Evidence" ["producer","connector","source","externalReferences"] $ \fields ->
      EvidenceRef <$> fields .: "producer" <*> fields .: "connector" <*> fields .: "source" <*> fields .: "externalReferences"

list :: (Value -> Parser a) -> Value -> Parser [a]
list parser = withArray "List" (traverse parser . toList)

exact :: String -> [Key] -> (Object -> Parser a) -> Value -> Parser a
exact label expected parse = withObject label $ \fields -> do
  unless (sort (Keys.keys fields) == sort expected) (fail (label ++ ": unexpected/missing fields"))
  parse fields
