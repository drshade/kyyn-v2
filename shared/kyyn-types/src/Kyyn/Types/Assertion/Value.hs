{-# LANGUAGE OverloadedStrings, OverloadedRecordDot, TupleSections #-}
-- | ADR 0006. Structural values can be inspected without an old application.
module Kyyn.Types.Assertion.Value
  ( EntityId, entityId, entityKey, entityCodec
  , Value, valueJSON, valueBytes, valueReferences, referencePaths, ReferenceStep(..), quoted, parseValue, storeValue, loadValue
  ) where

import Agentic.Aeson (toAeson)
import Agentic.Contract (Contract(..), ScalarInfo(..), Codec(..), scalar)
import qualified Agentic.Value as A
import Control.Monad (unless)
import qualified Data.Aeson as J
import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as L
import Data.Foldable (toList)
import Data.List (intersperse, sortOn, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Kyyn.Types.Blob (checkDigest)
import Kyyn.Types.Contract
import Kyyn.Types.Scalar

-- | Stable key shared by every role of an entity.
newtype EntityId = EntityId Text deriving (Eq, Ord, Show)

entityId :: Text -> Either Text EntityId
entityId t | T.null t = Left "empty entity ID"
           | otherwise = Right (EntityId t)

entityKey :: EntityId -> Text
entityKey (EntityId t) = t

entityCodec :: Codec EntityId
entityCodec = textual entityKey entityId

instance Contract EntityId where
  contract = scalar (ScalarInfo "Kyyn.EntityId" []) (Just entityCodec)

-- Only these three JSON forms occur in the canonical grammar.
data Node = Str Text | Boolean Bool | Arr [Node]

quoted :: Text -> B.Builder
quoted text = B.char8 '"' <> T.foldr (\c rest -> escape c <> rest) mempty text <> B.char8 '"'
  where
    escape '"' = B.string8 "\\\""
    escape '\\' = B.string8 "\\\\"
    escape c | c < ' ' = B.string8 "\\u" <> B.word16HexFixed (fromIntegral (fromEnum c))
             | otherwise = B.charUtf8 c

render :: Node -> B.Builder
render (Str t) = quoted t
render (Boolean b) = B.string8 (if b then "true" else "false")
render (Arr xs) = B.char8 '[' <> mconcat (intersperse (B.char8 ',') (map render xs)) <> B.char8 ']'

-- Cache the comparison key. In particular, ordinary wire text alone
-- cannot distinguish a reference from a literal or an exact scalar.
data ReferenceStep = Field Text | Position Int | SomeValue | Alternative Text
  deriving (Eq, Ord, Show)

data Value = Value ByteString A.Value [([ReferenceStep],EntityId)] deriving Show

-- Structural decoding already excludes non-wire nodes and duplicate fields.
valueJSON :: Value -> J.Value
valueJSON (Value _ wire _) = toAeson wire

valueBytes :: Value -> ByteString
valueBytes (Value bytes _ _) = bytes

instance Eq Value where
  a == b = valueBytes a == valueBytes b
instance Ord Value where
  compare a b = compare (valueBytes a) (valueBytes b)

checked :: Node -> Either Text Value
checked n = do
  (canonical, wire) <- inspect n
  pure (Value (L.toStrict (B.toLazyByteString (render canonical))) wire (references canonical))
  where
    -- Traverse value positions only. A record field named "ref" is not a link.
    references (Arr [Str "ref",Str key]) = [([],EntityId key)]
    references (Arr [Str "record",Arr fields]) = concat [under (Field name) v | Arr [Str name,v] <- fields]
    references (Arr [Str "list",Arr items]) = concat (zipWith (under . Position) [0..] items)
    references (Arr [Str "some",x]) = under SomeValue x
    references (Arr [Str "case",Str name,x]) = under (Alternative name) x
    references _ = []
    under step x = [(step:path,key) | (path,key) <- references x]

referencePaths :: Value -> [([ReferenceStep],EntityId)]
referencePaths (Value _ _ paths) = paths

valueReferences :: Value -> [EntityId]
valueReferences = map snd . referencePaths

parseValue :: J.Value -> Either Text Value
parseValue json = node json >>= checked
  where
    node (J.String t) = Right (Str t)
    node (J.Bool b) = Right (Boolean b)
    node (J.Array xs) = Arr <$> traverse node (toList xs)
    node _ = Left "expected text, boolean or tagged array"

inspect :: Node -> Either Text (Node, A.Value)
inspect n = case n of
  Str t -> pure (n, A.String t)
  Boolean b -> pure (n, A.Bool b)
  Arr [Str "ref", Str t] -> entityId t >> pure (n, A.String t)
  Arr [Str "scalar", Str kind, Arr args, Str text] -> do
    params <- traverse parameter args
    validateScalar kind params text
    pure (n, A.String text)
  Arr [Str "none"] -> pure (n, tagged "None" Nothing)
  Arr [Str "some", x] -> payload [Str "some"] "Some" x
  Arr [Str "case", Str label] | not (T.null label) -> pure (n, tagged label Nothing)
  Arr [Str "case", Str label, x] | not (T.null label) -> payload [Str "case", Str label] label x
  Arr [Str "list", Arr xs] -> do
    items <- traverse inspect xs
    pure (Arr [Str "list", Arr (map fst items)], A.Array (map snd items))
  Arr [Str "record", Arr fields] -> do
    items <- sortOn fst <$> traverse field fields
    unless (and (zipWith (<) (map fst items) (drop 1 (map fst items)))) (Left "duplicate record field")
    pure (record [(k,v) | (k,(v,_)) <- items], A.Object [(k,v) | (k,(_,v)) <- items])
  Arr [Str "blob", x] -> do
    (r, wire) <- inspect x
    unless (isBlob r) (Left "expected exact BlobRef fields")
    pure (Arr [Str "blob",r], wire)
  _ -> Left "unknown assertion tag or invalid payload"
  where
    parameter (Str t) = Right t
    parameter _ = Left "expected scalar parameter text"
    field (Arr [Str k,v]) | not (T.null k) = (k,) <$> inspect v
    field _ = Left "expected [field name,value]"
    tagged k v = A.Object (("tag",A.String k) : maybe [] (\x -> [("value",x)]) v)
    payload prefix k x = do
      (v,w) <- inspect x
      pure (Arr (prefix ++ [v]), tagged k (Just w))

record :: [(Text,Node)] -> Node
record fields = Arr [Str "record", Arr [Arr [Str k,v] | (k,v) <- fields]]

isBlob :: Node -> Bool
isBlob (Arr [Str "record", Arr
  [Arr [Str "mediaType",Str _], Arr [Str "name",name], Arr [Str "sha256",Str digest],
   Arr [Str "size",Arr [Str "scalar",Str "integer",Arr [],Str size]]]]) =
  checkDigest digest == Right digest && not ("-" `T.isPrefixOf` size) && case name of
    Arr [Str "none"] -> True
    Arr [Str "some", Str _] -> True
    _ -> False
isBlob _ = False

validateScalar :: Text -> [Text] -> Text -> Either Text ()
validateScalar kind args text = case (kind,args) of
  ("integer",[]) -> () <$ number text
  ("bounded-integer",[lo,hi]) -> do
    lowerBound <- number lo
    upper <- number hi
    n <- number text
    unless (lowerBound <= n && n <= upper) (Left "integer outside declared bounds")
  ("natural",[]) -> () <$ naturalText.decode value
  ("decimal",[resolution]) -> number resolution >>= flip validateDecimalText text
  ("probability",[]) -> () <$ probabilityText.decode value
  ("date",[]) -> () <$ dayText.decode value
  ("instant",[]) -> () <$ instantText.decode value
  _ -> Left "unknown scalar codec or invalid parameters"
  where
    number t = integerText.decode (A.String t)
    value = A.String text

-- Reconstruct the expected tags from the selected contract. A successful
-- wire decode alone would accept e.g. a natural where text was declared.
loadValue :: Description -> Value -> Either Text A.Value
loadValue desc v@(Value _ w _) = do
  encoded <- storeValue desc w
  unless (encoded == v) (Left "stored tags do not match the attribute contract")
  pure w

storeValue :: Description -> A.Value -> Either Text Value
storeValue desc w = lower desc w >>= checked

lower :: Description -> A.Value -> Either Text Node
lower desc w = case (desc,w) of
  (NamedDescription _ d,_) -> lower d w
  (DocumentedDescription _ d,_) -> lower d w
  (CheckedDescription _ d,_) -> lower d w
  (ScalarDescription _ kind _ _,_) -> scalarNode kind w
  (ListDescription d,A.Array xs) -> Arr . (Str "list" :) . pure . Arr <$> traverse (lower d) xs
  (OptionalDescription d,A.Object fields) -> case sortOn fst fields of
    [("tag",A.String "None")] -> pure (Arr [Str "none"])
    [("tag",A.String "Some"),("value",x)] -> do
      v <- lower d x
      pure (Arr [Str "some",v])
    _ -> Left "invalid optional"
  (UnitDescription, A.Object []) -> pure (record [])
  (SumDescription [CaseDescription _ _ _ []], A.Object []) -> pure (record [])
  (RecordDescription name style fs, A.Object xs)
    | null fs || style == NamedFields -> lowerRecord fs xs
    | otherwise -> lowerCase [CaseDescription name "" style fs] xs
  (SumDescription cs,A.Object xs) -> lowerCase cs xs
  _ -> Left "value does not match attribute structure"

lowerRecord :: [FieldDescription] -> [(Text,A.Value)] -> Either Text Node
lowerRecord fs xs = do
  unless (sort [k | FieldDescription k _ _ <- fs] == sort (map fst xs)) (Left "record fields differ")
  record <$> traverse field fs
  where
    field (FieldDescription k _ d) = case lookup k xs of
      Just x -> (k,) <$> lower d x
      Nothing -> Left ("missing field " <> k)

lowerCase :: [CaseDescription] -> [(Text,A.Value)] -> Either Text Node
lowerCase cases xs = case lookup "tag" xs of
  Just (A.String k) -> do
    let prefix = [Str "case",Str k]
    case [(style,fs) | CaseDescription name _ style fs <- cases, name == k] of
      [(_,[])] | length xs == 1 -> pure (Arr prefix)
      [(style,fs)] | length xs == 2, not (null fs), Just x <- lookup "value" xs -> do
        v <- case (style,fs,x) of
          (NamedFields,_,A.Object fields) -> lowerRecord fs fields
          (PositionalFields,[FieldDescription _ _ d],_) -> lower d x
          _ -> Left "invalid union payload"
        pure (Arr (prefix ++ [v]))
      _ -> Left ("unknown constructor or wrong arity: " <> k)
  _ -> Left "expected tagged union"

scalarNode :: ScalarKind -> A.Value -> Either Text Node
scalarNode TextScalar (A.String t) = pure (Str t)
scalarNode BoolScalar (A.Bool b) = pure (Boolean b)
scalarNode EntityIdScalar (A.String t) = pure (Arr [Str "ref",Str t])
scalarNode BlobRefScalar (A.Object fields) = Arr . (Str "blob" :) . pure . record <$> traverse field fields
  where
    field ("name",A.Object xs) = case sortOn fst xs of
      [("tag",A.String "None")] -> Right ("name",Arr [Str "none"])
      [("tag",A.String "Some"),("value",A.String t)] -> Right ("name",Arr [Str "some",Str t])
      _ -> Left "invalid blob name"
    field ("size",v) = ("size",) <$> scalarNode IntegerScalar v
    field (k,A.String t) = pure (k,Str t)
    field _ = Left "invalid blob field"
scalarNode kind (A.String t) = case J.toJSON kind of
  J.Array xs | J.String name : args <- toList xs -> do
    params <- traverse parameter args
    pure (Arr [Str "scalar",Str name,Arr params,Str t])
  _ -> Left "invalid scalar descriptor"
  where
    parameter (J.String x) = pure (Str x)
    parameter _ = Left "invalid scalar parameter"
scalarNode _ _ = Left "value does not match scalar"
