{-# LANGUAGE DataKinds, KindSignatures, ScopedTypeVariables, FlexibleInstances, RoleAnnotations, OverloadedRecordDot, OverloadedStrings, TypeApplications #-}
-- | Internal bridge between authored declarations and checked value codecs.
module Kyyn.Attribute
  ( AttributeDecl, attribute, Attribute, bind, descriptor, attributeId
  , encodeValue, decodeValue, assert, withdraw, withdrawOne, values
  ) where

import Control.Monad ((>=>))
import Data.Text (Text)
import Kyyn.Contract (Contract(..), CompiledContract(..), Codec(..), compileContract, ProjectionError(..))
import Kyyn.Types.Assertion (AttributeId, Cardinality(..), EntityId, Knowledge, Assertion(..))
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Value (loadValue, storeValue)

-- | A stable attribute ID with the cardinality and value type declared in its signature.
type role AttributeDecl nominal nominal
newtype AttributeDecl (c :: Cardinality) a = AttributeDecl Text

-- | Declare an attribute. The schema prepass checks the ID and the value contract.
attribute :: Text -> AttributeDecl c a
attribute = AttributeDecl

type role Attribute nominal nominal
data Attribute (c :: Cardinality) a = Attribute AttributeId Cardinality (CompiledContract a)

class KnownCardinality (c :: Cardinality) where
  cardinality :: AttributeDecl c a -> Cardinality
instance KnownCardinality 'One where cardinality _ = One
instance KnownCardinality 'Many where cardinality _ = Many

bind :: forall c a. (KnownCardinality c, Contract a) => AttributeDecl c a -> Either Text (Attribute c a)
bind decl@(AttributeDecl key) = do
  ident <- K.attributeIdFromText key
  case compileContract (contract @a) of
    Left (ProjectionError _ message) -> Left message
    Right compiled -> Right (Attribute ident (cardinality decl) compiled)

descriptor :: Attribute c a -> K.Descriptor
descriptor (Attribute ident card compiled) = K.Descriptor ident card compiled.description

attributeId :: Attribute c a -> AttributeId
attributeId (Attribute ident _ _) = ident

encodeValue :: Attribute c a -> a -> Either Text K.Value
encodeValue (Attribute _ _ compiled) = storeValue compiled.description . compiled.codec.encode

decodeValue :: Attribute c a -> K.Value -> Either Text a
decodeValue (Attribute _ _ compiled) = loadValue compiled.description >=> compiled.codec.decode

assert :: EntityId -> Attribute c a -> a -> Knowledge -> Either Text Knowledge
assert e h@(Attribute key card _) x k = do
  v <- encodeValue h x
  pure (K.assert card (Assertion e key v) k)

withdraw :: EntityId -> Attribute c a -> a -> Knowledge -> Either Text Knowledge
withdraw e h@(Attribute key _ _) x k = do
  v <- encodeValue h x
  K.withdraw (Assertion e key v) k

withdrawOne :: EntityId -> Attribute 'One a -> Knowledge -> Either Text Knowledge
withdrawOne e handle = K.withdrawOne e (attributeId handle)

values :: EntityId -> Attribute c a -> Knowledge -> Either Text [a]
values e h@(Attribute key card _) k = case (card,K.values e key k) of
  (One,_:_:_) -> Left "multiple values for a single-valued attribute"
  (_,vs) -> traverse (decodeValue h) vs
