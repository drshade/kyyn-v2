{-# LANGUAGE NoFieldSelectors, DataKinds, DeriveAnyClass, DerivingStrategies, DeriveGeneric, GADTs, OverloadedStrings, OverloadedRecordDot, ScopedTypeVariables, TypeApplications #-}
module Kyyn.AssertionEdit
  ( assert, retract, withdrawOne, queryEdit, AssertionEdit(..), applyAssertionEdit
  , Preparation, Working(..), readAttributeValues, removeAttribute, migrateAttribute
  , Evolution(..), prepareWith, prepare, identityEvolution
  ) where

import Control.Monad (unless, when)
import Control.Monad.Trans.State.Strict (StateT(..))
import Data.List (groupBy)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Kyyn.AssertionQuery (Root(..), Query, runLocally)
import Kyyn.Attribute (Attribute, attributeId, descriptor, encodeValue)
import qualified Kyyn.Attribute as H
import Kyyn.Contract (Contract(..), CompiledContract(..), Codec(..), compileContract)
import Kyyn.Edit (Edit)
import Kyyn.Evolution.Preparation (Plan, readSnapshot, mutateSnapshot)
import Kyyn.Evolution.Stored (Snapshot(..), failure)
import Kyyn.Evolution.Target (TargetEdits)
import Kyyn.Types.Assertion (EntityId, AttributeId, Assertion(..), Knowledge, Cardinality(..), Descriptor(..))
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Value (loadValue)
import Kyyn.Types.Diagnostic (Diagnostic(..), DiagnosticLocation(..), Severity(..))
import Kyyn.Types.Evolution (EvolutionFailure(..), Rationale)
import Kyyn.Types.Vocabulary (Vocabulary, attributes)

located :: EntityId -> AttributeId -> Either Text a -> Either EvolutionFailure a
located e a = either (\msg -> Left (EvolutionFailure [Diagnostic Error "evolution.assertion" msg
  (Just (AssertionLocation (K.entityKey e) (K.attributeKey a) Nothing))])) Right

change :: EntityId -> Attribute c a -> (Knowledge -> Either Text Knowledge) -> Edit Root ()
change e h operation = StateT $ \(Root declared k) -> do
  let a = attributeId h
  result <- located e a $ do
    unless (Map.lookup a declared == Just (descriptor h)) (Left "inactive attribute")
    operation k
  pure ((),Root declared result)

assert :: EntityId -> Attribute c a -> a -> Edit Root ()
assert e h x = change e h (H.assert e h x)

retract :: EntityId -> Attribute c a -> a -> Edit Root ()
retract e h x = change e h (H.retract e h x)

withdrawOne :: EntityId -> Attribute 'One a -> Edit Root ()
withdrawOne e h = change e h (H.withdrawOne e h)

queryEdit :: Query a -> Edit Root a
queryEdit q = StateT $ \root -> do
  (answer,_) <- either failure Right (runLocally root q)
  pure (answer,root)

data AssertionEdit a = Assert { subject :: EntityId, value :: a } | Retract { subject :: EntityId, value :: a }
  deriving stock (Generic,Eq,Show)
  deriving anyclass Contract

applyAssertionEdit :: Attribute c a -> AssertionEdit a -> Edit Root ()
applyAssertionEdit h (Assert e x) = assert e h x
applyAssertionEdit h (Retract e x) = retract e h x

-- Preparation can read obsolete attributes without projecting the entire input.
data Working = Working Vocabulary Knowledge deriving (Eq,Show)
type Preparation = Plan Working

data Evolution root where
  Evolution :: Preparation root a -> (a -> TargetEdits root) -> Evolution root

prepareWith :: Preparation root a -> (a -> TargetEdits root) -> Evolution root
prepareWith = Evolution

prepare :: Preparation root () -> TargetEdits root -> Evolution root
prepare action edits = Evolution action (const edits)

identityEvolution :: Evolution root
identityEvolution = prepare (pure ()) mempty

sourceKey :: Text -> Either EvolutionFailure AttributeId
sourceKey = either failure Right . K.attributeIdFromText

readValues :: forall a. Contract a => AttributeId -> Knowledge -> Either EvolutionFailure [(EntityId,a)]
readValues key k = do
  compiled <- either (failure . T.pack . show) Right (compileContract (contract @a))
  traverse (\(e,v) -> do
    x <- located e key (loadValue compiled.description v >>= compiled.codec.decode)
    pure (e,x)) [(e,v) | Assertion e a v <- K.assertions k, key == a]

readAttributeValues :: Contract a => Text -> Preparation root [(EntityId,a)]
readAttributeValues name = readSnapshot $ \(Snapshot (Working _ k) _) ->
  sourceKey name >>= (\key -> readValues key k)

replace :: AttributeId -> [Assertion] -> Knowledge -> Either EvolutionFailure Knowledge
replace key added k = either failure Right (K.knowledge
  ([row | row@(Assertion _ a _) <- K.assertions k, key /= a] ++ added))

removeAttribute :: Rationale -> Text -> Preparation root ()
removeAttribute why name = mutateSnapshot why $ \(Snapshot (Working v k) recipes) -> do
  key <- sourceKey name
  result <- replace key [] k
  when (k == result) (failure ("No assertions for " <> name))
  pure (Snapshot (Working v result) recipes)

migrateAttribute :: Contract a => Rationale -> Text -> Attribute c b
  -> (EntityId -> [a] -> Either EvolutionFailure [b]) -> Preparation root ()
migrateAttribute why name h convert = mutateSnapshot why $ \before@(Snapshot (Working v k) recipes) -> do
  key <- sourceKey name
  let target@(Descriptor dest card _) = descriptor h
  unless (target `elem` map snd (attributes v)) (failure ("Inactive destination " <> K.attributeKey dest))
  inputs <- readValues key k
  let group [] = pure []
      group entries@((e,_):_) = do
        outputs <- convert e (map snd entries)
        located e dest $ do
          when (card == One && length outputs > 1) (Left "multiple values for One")
          rows <- traverse (fmap (Assertion e dest) . encodeValue h) outputs
          _ <- K.knowledge rows
          pure rows
  if null inputs then pure before else do
    when (dest /= key && any (\(Assertion _ a _) -> dest == a) (K.assertions k))
      (failure ("Populated destination " <> K.attributeKey dest))
    rows <- traverse group (groupBy (\x y -> fst x == fst y) inputs)
    result <- replace key (concat rows) k
    pure (Snapshot (Working v result) recipes)
