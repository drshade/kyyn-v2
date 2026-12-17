{-# LANGUAGE OverloadedStrings #-}
-- | Snapshot-independent assertion algebra. File layout belongs to the host.
module Kyyn.Types.Assertion
  ( EntityId, entityId, entityKey, AttributeId, attributeIdFromText, attributeKey
  , Descriptor(..), Cardinality(..), Assertion(..), Knowledge, assertions, knowledge, empty, filterAssertions
  , values, assert, withdraw, withdrawOne, Changes(..), difference
  , rowBytes, parseRow, parseTriple, Value, valueJSON, valueBytes, valueReferences, referencePaths, ReferenceStep(..)
  ) where

import Control.Monad (filterM)
import qualified Data.Aeson as J
import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as L
import Data.Foldable (toList)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Kyyn.Types.Assertion.Value
import Kyyn.Types.Contract (Description)
import Kyyn.Types.Wire (parseWire)

newtype AttributeId = AttributeId Text deriving (Eq, Ord, Show)

attributeIdFromText :: Text -> Either Text AttributeId
attributeIdFromText t | T.null t = Left "empty attribute ID"
                      | otherwise = Right (AttributeId t)

attributeKey :: AttributeId -> Text
attributeKey (AttributeId t) = t

data Cardinality = One | Many deriving (Eq, Show)
data Descriptor = Descriptor AttributeId Cardinality Description deriving (Eq, Show)
data Assertion = Assertion EntityId AttributeId Value deriving (Eq, Ord, Show)
newtype Knowledge = Knowledge (Set Assertion) deriving (Eq, Show)

empty :: Knowledge
empty = Knowledge Set.empty

assertions :: Knowledge -> [Assertion]
assertions (Knowledge xs) = Set.toAscList xs

-- Filtering preserves the canonical order and uniqueness of the input.
filterAssertions :: Monad m => (Assertion -> m Bool) -> Knowledge -> m Knowledge
filterAssertions predicate = fmap (Knowledge . Set.fromDistinctAscList) . filterM predicate . assertions

-- Refuse duplicate input before a set can hide it.
knowledge :: [Assertion] -> Either Text Knowledge
knowledge xs
  | length xs == Set.size unique = Right (Knowledge unique)
  | otherwise = Left "duplicate assertion"
  where unique = Set.fromList xs

values :: EntityId -> AttributeId -> Knowledge -> [Value]
values e a (Knowledge xs) = [v | Assertion _ _ v <- Set.toAscList matching]
  where (_,matching,_) = splitPair e a xs

splitPair :: EntityId -> AttributeId -> Set Assertion -> (Set Assertion,Set Assertion,Set Assertion)
splitPair e a xs = (before,matching,after)
  where
    key (Assertion s p _) = (s,p)
    (before,rest) = Set.spanAntitone ((< (e,a)) . key) xs
    (matching,after) = Set.spanAntitone ((== (e,a)) . key) rest

assert :: Cardinality -> Assertion -> Knowledge -> Knowledge
assert card x@(Assertion e a _) (Knowledge xs) = Knowledge (Set.insert x base)
  where
    base = case card of
      One -> let (before,_,after) = splitPair e a xs in Set.union before after
      Many -> xs

withdraw :: Assertion -> Knowledge -> Either Text Knowledge
withdraw x (Knowledge xs)
  | Set.member x xs = Right (Knowledge (Set.delete x xs))
  | otherwise = Left "assertion not present"

withdrawOne :: EntityId -> AttributeId -> Knowledge -> Either Text Knowledge
withdrawOne e a k = case values e a k of
  [v] -> withdraw (Assertion e a v) k
  [] -> Left "attribute absent"
  _ -> Left "expected a single value"

data Changes = Changes { withdrawals :: [Assertion], additions :: [Assertion] } deriving (Eq, Show)

difference :: Knowledge -> Knowledge -> Changes
difference (Knowledge before) (Knowledge after) =
  Changes (Set.toAscList (Set.difference before after)) (Set.toAscList (Set.difference after before))

rowBytes :: Assertion -> ByteString
rowBytes (Assertion e a v) = L.toStrict . B.toLazyByteString $
  B.char8 '[' <> quoted (entityKey e) <> B.char8 ',' <> quoted (attributeKey a) <>
  B.char8 ',' <> B.byteString (valueBytes v) <> B.char8 ']'

-- The file reader compares canonical bytes and checks order across rows.
parseRow :: ByteString -> Either Text Assertion
parseRow bytes = case parseWire bytes of
  Left message -> Left (T.pack message)
  Right value -> parseTriple value

parseTriple :: J.Value -> Either Text Assertion
parseTriple value = case value of
  J.Array xs | [J.String s,J.String p,v] <- toList xs ->
    Assertion <$> entityId s <*> attributeIdFromText p <*> parseValue v
  _ -> Left "expected [entity,attribute,value]"
