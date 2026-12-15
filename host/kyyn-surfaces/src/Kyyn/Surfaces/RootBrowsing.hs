{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Surfaces.RootBrowsing
  ( browsingContext, schemaListResult, schemaResult, attributeListResult, attributeResult, assertionResult, entityResult, entityTitle ) where

import Data.Aeson (Value(..), object, (.=))
import Data.List (nub)
import qualified Data.Text.Encoding as Text
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Types.Vocabulary as V
import Kyyn.Domain.Vocabulary
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.Text as Text
import Kyyn.Domain.Contract (rootType, descriptionOf)
import Kyyn.Domain.DataType
import Kyyn.Domain.Evolution (EvolutionId, evolutionIdName)
import Kyyn.Domain.Git (GitRevision, revisionName)
import Kyyn.Surfaces.Result (Response(..), success)
import Kyyn.Types.SchemaMetadata

browsingContext :: GitRevision -> Maybe EvolutionId -> Response -> Response
browsingContext revision workspace (Response outcome value messages diagnostics _) =
  Response outcome enriched (contextLine : messages) diagnostics context
  where
    context = object ["revision" .= revisionName revision, "evolution" .= fmap evolutionIdName workspace]
    enriched = case value of Object fields -> Object (Keys.insert "context" context fields); _ -> value
    contextLine = maybe ("Root at " ++ revisionName revision)
      (\identity -> "Evolution " ++ evolutionIdName identity ++ " target (inspected at " ++ revisionName revision ++ ")") workspace

schemaListResult :: CheckedVocabulary -> Response
schemaListResult root = success
  (object ["kind" .= ("schemas" :: String), "types" .= names]) names
  where names = nub [haskellType t | CheckedAttribute _ _ _ c <- rootSchema root, t@(Algebraic _ _ _) <- reachableTypes (rootType c)]

schemaResult :: CheckedVocabulary -> DataType -> Text.Text -> Response
schemaResult root selected rendered = success
  (object ["kind" .= ("schema" :: String), "type" .= haskellType selected,
    "dhallType" .= rendered, "roles" .= roles])
  ([haskellType selected, Text.unpack rendered] ++ roleLines)
  where (roles,roleLines) = fieldRoles (V.metadata (vocabulary root)) selected

fieldRoles :: SchemaMetadata -> DataType -> ([Value],[String])
fieldRoles (SchemaMetadata declarations assignments) selected = (map asJson roles, map asText roles)
  where
    names = [Text.pack name | Algebraic name _ _ <- [selected]]
    roles = [(field,name,description,affordance) |
      FieldRole record field role <- assignments, record `elem` names,
      RoleDecl name description affordance <- declarations, role == name]
    asJson (field,name,description,affordance) = object
      ["field" .= field,"role" .= name,"description" .= description,"affordance" .= show affordance]
    asText (field,name,_,affordance) = "Role: " ++ Text.unpack field ++ " — " ++ Text.unpack name ++ " (" ++ show affordance ++ ")"

attributeListResult :: CheckedVocabulary -> Response
attributeListResult root = success
  (object ["kind" .= String "attributes","attributes" .= map summary attrs])
  (if null attrs then ["No attributes."] else map label attrs)
  where attrs = rootSchema root

summary :: CheckedAttribute -> Value
summary (CheckedAttribute name key card contract) = object
  ["id" .= K.attributeKey key,"binding" .= name,"cardinality" .= show card,
   "type" .= haskellType (rootType contract),"element" .= descriptionOf contract]

label :: CheckedAttribute -> String
label (CheckedAttribute name key card contract) = Text.unpack (K.attributeKey key) ++ " (" ++ Text.unpack name ++
  ") :: " ++ show card ++ " " ++ haskellType (rootType contract)

attributeResult :: CheckedVocabulary -> CheckedAttribute -> Text.Text -> Response
attributeResult root selected rendered = success
  (object ["kind" .= String "attribute","attribute" .= summary selected,
    "dhallType" .= rendered,"roles" .= roles])
  ([label selected,Text.unpack rendered] ++ roleLines)
  where (roles,roleLines) = roleInfo root selected

entityTitle :: CheckedVocabulary -> [(K.AttributeId,K.Value)] -> Maybe Text.Text
entityTitle root pairs = do
  key <- V.entityTitle (vocabulary root)
  String title <- K.valueJSON <$> lookup key pairs
  pure title

roleInfo :: CheckedVocabulary -> CheckedAttribute -> ([Value],[String])
roleInfo root (CheckedAttribute _ key _ contract) =
  (fields ++ labels, messages ++ linesOfText)
  where
    meta@(SchemaMetadata declarations assignments) = V.metadata (vocabulary root)
    (fields,messages) = fieldRoles meta (rootType contract)
    selected = [(role,description,kind) | AttributeRole name role <- assignments,
      name == K.attributeKey key, RoleDecl ident description kind <- declarations, ident == role]
    labels = [object ["attribute" .= K.attributeKey key,"role" .= r,"description" .= d,
      "affordance" .= show k] | (r,d,k) <- selected]
    linesOfText = ["Role: " ++ Text.unpack r ++ " (" ++ show k ++ ")" | (r,_,k) <- selected]

rowJson :: CheckedVocabulary -> K.Assertion -> Value
rowJson root row@(K.Assertion e a v) = object ["entity" .= K.entityKey e,"attribute" .= K.attributeKey a,
  "roles" .= maybe [] (fst . roleInfo root) (lookupAttribute a root),
  "references" .= map K.entityKey (K.valueReferences v),
  "value" .= K.valueJSON v,"assertion" .= Text.decodeUtf8 (K.rowBytes row)]

assertionResult :: CheckedVocabulary -> CheckedAttribute -> [K.Assertion] -> Response
assertionResult root attr rows = success (object ["kind" .= String "assertions","attribute" .= summary attr,
  "assertions" .= map (rowJson root) rows]) (label attr : snd (roleInfo root attr) ++ map (Text.unpack . Text.decodeUtf8 . K.rowBytes) rows)

entityResult :: CheckedVocabulary -> K.EntityId -> [(K.AttributeId,K.Value)] -> Response
entityResult root key pairs = success
  (object ["kind" .= String "entity","entity" .= K.entityKey key,"title" .= title,"assertions" .= map (rowJson root) rows])
  (Text.unpack (K.entityKey key <> maybe "" (" — " <>) title) : map (Text.unpack . Text.decodeUtf8 . K.rowBytes) rows)
  where
    title = entityTitle root pairs
    rows = [K.Assertion key a v | (a,v) <- pairs]
