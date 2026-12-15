{-# LANGUAGE OverloadedStrings #-}
-- | Compiler-derived attributes. Deserialisation checks the complete vocabulary
-- again, including its identity. No declaration order or source paths in the key.
module Kyyn.Types.Vocabulary
  ( Vocabulary, checkVocabulary, attributes, vocabularyId, metadata, entityTitle
  , elementMetadata, bindingName, checkBindings, queryExports, editExports, checkFieldRoles
  ) where

import Control.Monad (unless, forM_)
import Data.Aeson (ToJSON(..), FromJSON(..), object, (.=), (.:))
import Data.List (nub, sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import Kyyn.Types.Assertion (AttributeId, attributeKey, attributeIdFromText, Cardinality(..), Descriptor(..))
import Kyyn.Types.Contract
import Kyyn.Types.Json (exactObject)
import Kyyn.Types.SchemaMetadata

data Vocabulary = Vocabulary SchemaMetadata [(Text,Descriptor)] ContractId deriving (Eq,Show)

attributes :: Vocabulary -> [(Text,Descriptor)]
attributes (Vocabulary _ xs _) = xs

vocabularyId :: Vocabulary -> ContractId
vocabularyId (Vocabulary _ _ ident) = ident

metadata :: Vocabulary -> SchemaMetadata
metadata (Vocabulary m _ _) = m

entityTitle :: Vocabulary -> Maybe AttributeId
entityTitle (Vocabulary (SchemaMetadata _ roles _) entries _) = case
  [a | AttributeRole key _ <- roles, (_,Descriptor a _ _) <- entries, attributeKey a == key] of
    [a] -> Just a
    _ -> Nothing

bindingName :: Text -> Text
bindingName = snd . T.breakOnEnd "."

cardName :: Cardinality -> Text
cardName One = "One"
cardName Many = "Many"

uniqueBindings :: Text -> [(Text,Text)] -> Either Text ()
uniqueBindings label pairs = forM_ (nub (map fst pairs)) $ \key -> do
  let names = [name | (k,name) <- pairs, k == key]
  unless (length names == 1) (Left ("duplicate " <> label <> " " <> key <> ": " <> T.intercalate ", " names))

queryExports :: [Text]
queryExports = ["project","require","include","subjectExists","lookupOne","values","subjects","having",
                "referencing","runQueryOn","attributeId"]

editExports :: [Text]
editExports = ["queryEdit","assert","retract","withdrawOne","migrateAttribute","removeAttribute","readAttributeValues"]

checkBindings :: [Text] -> Either Text ()
checkBindings names = do
  uniqueBindings "binding name" [(bindingName n,n) | n <- names]
  forM_ names $ \binding ->
    unless (not (T.null (bindingName binding)) && not (T.null (fst (T.breakOnEnd "." binding))) && bindingName binding `notElem`
      (queryExports ++ editExports))
      (Left ("invalid or reserved attribute binding: " <> binding))

checkVocabulary :: SchemaMetadata -> [(Text,Descriptor)] -> Either Text Vocabulary
checkVocabulary m@(SchemaMetadata roles fields collections) selected = do
  unless (null collections) (Left "collection declarations are not valid in an attribute vocabulary")
  uniqueBindings "attribute ID" [(attributeKey a,n) | (n,Descriptor a _ _) <- selected]
  checkBindings (map fst selected)
  unless (all (\(RoleDecl r _ _) -> not (T.null r)) roles) (Left "empty role name")
  unique "role" [r | RoleDecl r _ _ <- roles]
  forM_ selected $ \(binding,Descriptor _ _ desc) -> do
    either (Left . ((binding <> ": ") <>)) Right (validateAttributeDescription desc)
  let titles = [(key,r) | AttributeRole key r <- fields]
  unless (length titles <= 1) (Left ("multiple entity titles: " <> T.intercalate ", " [k <> " (" <> r <> ")" | (k,r) <- titles]))
  forM_ titles $ \(key,r) -> do
    role <- assignment roles r
    case [d | (_,Descriptor a One d) <- selected, attributeKey a == key] of
      [d] | role == Title, ScalarDescription _ TextScalar _ _ <- bare d -> pure ()
      _ -> Left ("entity title requires a One text attribute and Title role: " <> key)
  checkFieldRoles [d | (_,Descriptor _ _ d) <- selected] roles [f | f@FieldRole{} <- fields]
  let ordered = sortOn (\(_,Descriptor a _ _) -> a) selected
      entries = [(attributeKey a,binding,cardName card,contractIdentity d (elementMetadata m d))
                | (binding,Descriptor a card d) <- ordered]
  pure (Vocabulary m ordered (vocabularyIdentity m entries))

unique :: Eq a => Text -> [a] -> Either Text ()
unique label xs = unless (length xs == length (nub xs)) (Left ("duplicate " <> label))

assignment :: [RoleDecl] -> Text -> Either Text Affordance
assignment roles r = case [a | RoleDecl name _ a <- roles, r == name] of
  [a] -> Right a
  _ -> Left ("unknown role: " <> r)

-- Resolve roles against the same source descriptions on both peers.
checkFieldRoles :: [Description] -> [RoleDecl] -> [FieldRole] -> Either Text ()
checkFieldRoles descriptions roles fields = do
  let records = nub (concatMap named descriptions)
  unless (null [() | AttributeRole{} <- fields]) (Left "attribute roles require a vocabulary")
  let assignments = [(t,f,r) | FieldRole t f r <- fields]
  unique "role assignment" [(t,r) | (t,_,r) <- assignments]
  singular <- mapM (\(t,f,r) -> do
    role <- assignment roles r
    case [d | (name,_,d) <- records, name == t] of
      [RecordDescription _ NamedFields fs] ->
        case [d | FieldDescription field _ d <- fs, f == field] of
          [d] | compatible role d -> pure (t,role)
          _ -> Left ("missing or incompatible field: " <> t <> "." <> f)
      _ -> Left ("unknown or ambiguous record: " <> t)) assignments
  unique "singular affordance" [x | x@(_,a) <- singular, a /= Badge]

elementMetadata :: SchemaMetadata -> Description -> SchemaMetadata
elementMetadata (SchemaMetadata roles fields _) d = SchemaMetadata
  [r | r@(RoleDecl role _ _) <- roles, role `elem` [x | FieldRole _ _ x <- relevant]] relevant []
  where
    relevant = [f | f@(FieldRole t _ _) <- fields, t `elem` [n | (n,_,_) <- named d]]

bare :: Description -> Description
bare (CheckedDescription _ x) = bare x
bare (DocumentedDescription _ x) = bare x
bare x = x

named :: Description -> [(Text,TypeIdentity,Description)]
named desc = case bare desc of
  NamedDescription ident d -> (qualifiedTypeName ident,ident,bare d) : named d
  ListDescription d -> named d
  OptionalDescription d -> named d
  RecordDescription _ _ fs -> children fs
  SumDescription cs -> concat [children fs | CaseDescription _ _ _ fs <- cs]
  _ -> []
  where children fs = concat [named d | FieldDescription _ _ d <- fs]

compatible :: Affordance -> Description -> Bool
compatible role desc = case bare desc of
  OptionalDescription d -> compatible role d
  NamedDescription _ d -> compatible role d
  ScalarDescription _ k _ _ -> (role == Title && k == TextScalar) ||
    (role == Timeline && k `elem` [DateScalar, InstantScalar])
  SumDescription cs -> role == Badge && all (\(CaseDescription _ _ _ fs) -> null fs) cs
  _ -> False

instance ToJSON Vocabulary where
  toJSON v = object ["metadata" .= metadata v, "identity" .= fingerprint (vocabularyId v),
    "attributes" .= [(name,attributeKey key,cardName c,d) | (name,Descriptor key c d) <- attributes v]]

instance FromJSON Vocabulary where
  parseJSON = exactObject "vocabulary" ["metadata","identity","attributes"] $ \o -> do
    m <- o .: "metadata"
    claimed <- o .: "identity"
    raw <- o .: "attributes"
    entries <- traverse parseEntry raw
    v <- either (fail . T.unpack) pure (checkVocabulary m entries)
    unless (fingerprint (vocabularyId v) == claimed) (fail "vocabulary identity mismatch")
    pure v
    where
      parseEntry (name,key,c,d) = do
        ident <- either (fail . T.unpack) pure (attributeIdFromText key)
        card <- case c :: Text of
          "One" -> pure One
          "Many" -> pure Many
          _ -> fail "expected One or Many"
        pure (name,Descriptor ident card d)
