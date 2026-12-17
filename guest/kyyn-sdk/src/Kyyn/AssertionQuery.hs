{-# LANGUAGE DeriveFunctor, DataKinds, GADTs, GeneralizedNewtypeDeriving, OverloadedStrings #-}
-- | Snapshot capabilities for generated attribute bindings.
module Kyyn.AssertionQuery
  ( Query, Projection, Missing(..), project, require, include, entityExists
  , lookupOne, values, entities, having, referencing, runQueryOn, attributeId
  , projectSelected, describe, Root(..), openRoot, runLocally, CheckedHandle(..)
  , subject, optionalOne, collectMany, through
  , Population, allEntities, with, whereValue, both
  , EntityProjection, select, selectedEntities, atEntity
  ) where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, modify', runStateT)
import Data.List (group, sortOn)
import qualified Data.Map.Strict as Map
import Data.List.NonEmpty (NonEmpty(..))
import Data.Text (Text)
import Kyyn.Attribute (Attribute, attributeId, descriptor, decodeValue, encodeValue)
import qualified Kyyn.Attribute as H
import Kyyn.Types.Assertion (AttributeId, EntityId, Cardinality(..), Descriptor(..), Assertion(..), Knowledge)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Snapshot (ReadAccess(..), checkRows)
import Kyyn.Types.Projection (Missing(..))
import qualified Kyyn.Types.Projection as P
import Kyyn.Types.Program (Program, request, interpretProgram)
import Kyyn.Types.Vocabulary (Vocabulary, attributes)

data Root = Root (Map.Map AttributeId Descriptor) Knowledge

data CheckedHandle where
  Handle :: Attribute c a -> CheckedHandle

-- Check every registered codec, including attributes the query never reads.
openRoot :: Vocabulary -> [CheckedHandle] -> Knowledge -> Either Text Root
openRoot vocabulary handles k = do
  let ordered = sortOn (\(Handle h) -> attributeId h) handles
  unless ([descriptor h | Handle h <- ordered] == map snd (attributes vocabulary))
    (Left "attribute handles disagree with the selected vocabulary")
  let codecs = [(a,card,\v -> () <$ decodeValue h v)
               | Handle h <- ordered, let Descriptor a card _ = descriptor h]
      declared = Map.fromDistinctAscList [(a,d) | (_,d@(Descriptor a _ _)) <- attributes vocabulary]
  case checkRows codecs (zip [1..] (K.assertions k)) of
    (_,problem):_ -> Left problem
    [] -> Right (Root declared k)

data SnapshotRead a where
  ReadValues :: EntityId -> Attribute c v -> SnapshotRead [v]
  ScanAttribute :: Attribute c v -> Maybe v -> SnapshotRead [EntityId]
  Subjects :: SnapshotRead [EntityId]
  Exists :: EntityId -> SnapshotRead Bool

newtype Query a = Query (Program SnapshotRead a) deriving (Functor,Applicative,Monad)

lookupOne :: EntityId -> Attribute 'One a -> Query (Maybe a)
lookupOne e h = firstValue <$> Query (request (ReadValues e h))
  where firstValue [] = Nothing
        firstValue (v:_) = Just v

values :: EntityId -> Attribute 'Many a -> Query [a]
values e h = Query (request (ReadValues e h))

entityExists :: EntityId -> Query Bool
entityExists = Query . request . Exists

entities :: Attribute c a -> Query [EntityId]
entities h = Query (request (ScanAttribute h Nothing))

having :: Attribute c a -> a -> Query [EntityId]
having h v = Query (request (ScanAttribute h (Just v)))

referencing :: Attribute c EntityId -> EntityId -> Query [EntityId]
referencing = having

-- Keep the product structure available without executing the functions
-- it contains. The subject is supplied only when interpreting a read.
data Projection a where
  Pure :: a -> Projection a
  Apply :: Projection (b -> a) -> Projection b -> Projection a
  Subject :: Projection EntityId
  Required :: Attribute 'One a -> Projection a
  Optional :: Attribute 'One a -> Projection (Maybe a)
  ManyValues :: Attribute 'Many a -> Projection [a]
  Through :: Attribute 'One EntityId -> Projection a -> Projection a
  Computed :: (EntityId -> Query a) -> Projection a

instance Functor Projection where
  fmap f = Apply (Pure f)

instance Applicative Projection where
  pure = Pure
  (<*>) = Apply

subject :: Projection EntityId
subject = Subject

require :: Attribute 'One a -> Projection a
require = Required

optionalOne :: Attribute 'One a -> Projection (Maybe a)
optionalOne = Optional

collectMany :: Attribute 'Many a -> Projection [a]
collectMany = ManyValues

through :: Attribute 'One EntityId -> Projection a -> Projection a
through = Through

include :: (EntityId -> Query a) -> Projection a
include = Computed

project :: EntityId -> Projection a -> Query (Either (NonEmpty Missing) a)
project e projection = case projection of
  Pure x -> pure (Right x)
  Apply f x -> combine <$> project e f <*> project e x
  Subject -> pure (Right e)
  Required h -> maybe (missing h) Right <$> lookupOne e h
  Optional h -> Right <$> lookupOne e h
  ManyValues h -> Right <$> values e h
  Through h next -> lookupOne e h >>= maybe (pure (missing h)) (\target -> project target next)
  Computed f -> Right <$> f e
  where
    missing :: Attribute 'One b -> Either (NonEmpty Missing) a
    missing h = Left (Missing e (attributeId h) :| [])
    combine (Left a) (Left b) = Left (a <> b)
    combine a b = a <*> b

data Population where
  AllSubjects :: Population
  Present :: Attribute c a -> Population
  Equals :: Attribute c a -> a -> Population
  Both :: Population -> Population -> Population

allEntities :: Population
allEntities = AllSubjects

with :: Attribute c a -> Population
with = Present

whereValue :: Attribute c a -> a -> Population
whereValue = Equals

both :: Population -> Population -> Population
both = Both

data EntityProjection a = Selection Population (Projection a)

select :: Population -> Projection a -> EntityProjection a
select = Selection

selectedEntities :: EntityProjection a -> Query [EntityId]
selectedEntities (Selection population _) = members population
  where
    members AllSubjects = Query (request Subjects)
    members (Present h) = entities h
    members (Equals h x) = having h x
    members (Both a b) = intersectSorted <$> members a <*> members b
    -- Both scans return distinct keys in ascending order.
    intersectSorted xs@(x:xt) ys@(y:yt) = case compare x y of
      LT -> intersectSorted xt ys
      EQ -> x : intersectSorted xt yt
      GT -> intersectSorted xs yt
    intersectSorted _ _ = []

-- Internal batch adapter. The checked host already selected the population.
projectSelected :: EntityProjection a -> EntityId -> Query (Either (NonEmpty Missing) a)
projectSelected (Selection _ p) e = project e p

atEntity :: EntityProjection a -> EntityId -> Query (Maybe (Either (NonEmpty Missing) a))
atEntity selection@(Selection _ p) e = do
  keys <- selectedEntities selection
  if e `elem` keys then Just <$> project e p else pure Nothing

-- Inspect syntax without running a user function or a snapshot query.
describe :: EntityProjection a -> Either Text P.ProjectionDescription
describe (Selection population productRead) =
  P.ProjectionDescription <$> selector population <*> pure (inputs productRead [])
  where
    selector AllSubjects = Right P.AllSubjects
    selector (Present h) = Right (P.Present (attributeId h))
    selector (Equals h v) = P.Equals (attributeId h) <$> encodeValue h v
    selector (Both a b) = P.Both <$> selector a <*> selector b
    inputs :: Projection b -> [P.Input] -> [P.Input]
    inputs (Pure _) = id
    inputs (Apply f x) = inputs f . inputs x
    inputs Subject = (P.Subject :)
    inputs (Required h) = (P.Required (attributeId h) :)
    inputs (Optional h) = (P.Optional (attributeId h) :)
    inputs (ManyValues h) = (P.ManyValues (attributeId h) :)
    inputs (Through h next) = (P.Through (attributeId h) (inputs next []) :)
    inputs (Computed _) = (P.Computed :)

type Interpreter = StateT [ReadAccess] (Either Text)

runLocally :: Root -> Query a -> Either Text (a,[ReadAccess])
runLocally (Root declared k) (Query program) = do
  (answer,trace) <- runStateT (interpretProgram step program) []
  pure (answer,reverse trace)
  where
    active :: Attribute c a -> Interpreter ()
    active h = unless (Map.lookup (attributeId h) declared == Just (descriptor h))
      (lift (Left ("inactive attribute: " <> K.attributeKey (attributeId h))))
    step :: SnapshotRead x -> Interpreter x
    step (ReadValues e h) = do
      active h
      modify' (EntityRead e (attributeId h) :)
      lift (H.values e h k)
    step (ScanAttribute h selection) = do
      active h
      modify' (AttributeRead (attributeId h) :)
      target <- lift (traverse (encodeValue h) selection)
      pure [e | e:_ <- group [s | Assertion s a v <- K.assertions k,
                                a == attributeId h, maybe True (== v) target]]
    step Subjects = do
      mapM_ (\a -> modify' (AttributeRead a :)) (Map.keys declared)
      pure [e | e:_ <- group [s | Assertion s _ _ <- K.assertions k]]
    step (Exists e) = probe (Map.elems declared)
      where
        probe [] = pure False
        probe (Descriptor a _ _:rest) = do
          modify' (EntityRead e a :)
          if null (K.values e a k) then probe rest else pure True

-- Generated handles have already been checked when opening the snapshot.
runQueryOn :: Root -> Query a -> a
runQueryOn root = either (error . show) fst . runLocally root
