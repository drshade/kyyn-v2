{-# LANGUAGE DeriveFunctor, DataKinds, GADTs, GeneralizedNewtypeDeriving, OverloadedStrings #-}
-- | Snapshot capabilities for generated attribute bindings.
module Kyyn.AssertionQuery
  ( Query, Projection, Missing(..), project, require, include, subjectExists
  , lookupOne, values, subjects, having, referencing, runQueryOn, attributeId
  , Root(..), openRoot, runLocally, CheckedHandle(..)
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
  Exists :: EntityId -> SnapshotRead Bool

newtype Query a = Query (Program SnapshotRead a) deriving (Functor,Applicative,Monad)

lookupOne :: EntityId -> Attribute 'One a -> Query (Maybe a)
lookupOne e h = firstValue <$> Query (request (ReadValues e h))
  where firstValue [] = Nothing
        firstValue (v:_) = Just v

values :: EntityId -> Attribute 'Many a -> Query [a]
values e h = Query (request (ReadValues e h))

subjectExists :: EntityId -> Query Bool
subjectExists = Query . request . Exists

subjects :: Attribute c a -> Query [EntityId]
subjects h = Query (request (ScanAttribute h Nothing))

having :: Attribute c a -> a -> Query [EntityId]
having h v = Query (request (ScanAttribute h (Just v)))

referencing :: Attribute c EntityId -> EntityId -> Query [EntityId]
referencing = having

data Missing = Missing EntityId AttributeId deriving (Eq,Show)
newtype Projection a = Projection (Query (Either (NonEmpty Missing) a)) deriving Functor

instance Applicative Projection where
  pure = Projection . pure . Right
  Projection f <*> Projection x = Projection (combine <$> f <*> x)
    where combine (Left a) (Left b) = Left (a <> b)
          combine a b = a <*> b

require :: EntityId -> Attribute 'One a -> Projection a
require e h = Projection (maybe (Left (Missing e (attributeId h) :| [])) Right <$> lookupOne e h)

include :: Query a -> Projection a
include = Projection . fmap Right

project :: Projection a -> Query (Either (NonEmpty Missing) a)
project (Projection p) = p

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
      modify' (SubjectRead e (attributeId h) :)
      lift (H.values e h k)
    step (ScanAttribute h selection) = do
      active h
      modify' (AttributeRead (attributeId h) :)
      target <- lift (traverse (encodeValue h) selection)
      pure [e | e:_ <- group [s | Assertion s a v <- K.assertions k,
                                a == attributeId h, maybe True (== v) target]]
    step (Exists e) = probe (Map.elems declared)
      where
        probe [] = pure False
        probe (Descriptor a _ _:rest) = do
          modify' (SubjectRead e a :)
          if null (K.values e a k) then probe rest else pure True

-- Generated handles have already been checked when opening the snapshot.
runQueryOn :: Root -> Query a -> a
runQueryOn root = either (error . show) fst . runLocally root
