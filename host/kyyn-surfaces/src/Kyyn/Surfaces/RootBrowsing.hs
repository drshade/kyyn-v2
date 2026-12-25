{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Surfaces.RootBrowsing
  ( browsingContext, revisionContext, schemaListResult, schemaResult, attributeListResult, attributeResult, assertionResult, entityResult, entityTitle, entityListResult, projectionsResult, coverageResult, inputPaths ) where

import Kyyn.Domain.Diagnostic (Diagnostic(..), Severity(Warning))
import Data.Aeson (Value(..), toJSON, object, (.=))
import Data.List (nub, groupBy)
import Data.Foldable (toList)
import qualified Kyyn.Types.Projection as P
import qualified Data.Text.Encoding as Text
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Types.Vocabulary as V
import Kyyn.Domain.Guest (ProjectionDescriptor(..))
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
browsingContext revision workspace response =
  let Response outcome value messages diagnostics context = revisionContext revision workspace response
      enriched = case value of Object fields -> Object (Keys.insert "context" context fields); _ -> value
  in Response outcome enriched messages diagnostics context

-- Keep revision metadata outside values that belong to a KB result contract.
revisionContext :: GitRevision -> Maybe EvolutionId -> Response -> Response
revisionContext revision workspace (Response outcome value messages diagnostics _) =
  Response outcome value (contextLine : messages) diagnostics context
  where
    context = object ["revision" .= revisionName revision, "evolution" .= fmap evolutionIdName workspace]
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

attributeResult :: Either [Diagnostic] Catalogue -> CheckedVocabulary -> CheckedAttribute -> Text.Text -> Response
attributeResult result root selected@(CheckedAttribute _ key _ _) rendered = case result of
  Left issues -> case render [] of
    Response outcome (Object fields) messages _ context -> Response outcome
      (Object (Keys.insert "projections" Null fields)) messages
      [Diagnostic Warning code message location | Diagnostic _ code message location <- issues] context
    response -> response
  Right catalogue -> render catalogue
  where
    render catalogue = success
      (object ["kind" .= String "attribute","attribute" .= summary selected,
        "dhallType" .= rendered,"roles" .= roles, "projections" .=
          [object ["name" .= n, "paths" .= paths] | (n,paths) <- uses]])
      ([label selected,Text.unpack rendered] ++ roleLines ++
        [Text.unpack (n <> " via " <> Text.intercalate " → " path) | (n,paths) <- uses, path <- paths])
      where
        (roles,roleLines) = roleInfo root selected
        uses = [(name,map (map K.attributeKey) paths) |
          ProjectionDescriptor name _ plan _ <- catalogue, let paths = filter ((== key) . last) (inputPaths plan), not (null paths)]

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

type Catalogue = [ProjectionDescriptor]

-- Every path includes its final attribute, even an intermediate reference.
inputPaths :: P.CheckedProjection -> [[K.AttributeId]]
inputPaths plan = population selector ++ concatMap inputs fields
  where
    P.ProjectionDescription selector fields = P.description plan
    population P.AllSubjects = []
    population (P.Both l r) = population l ++ population r
    population (P.Present a) = [[a]]
    population (P.Equals a _) = [[a]]
    inputs P.Subject = []
    inputs P.Computed = []
    inputs (P.Through a nested) = [a] : map (a:) (concatMap inputs nested)
    inputs (P.Required a) = [[a]]
    inputs (P.Optional a) = [[a]]
    inputs (P.ManyValues a) = [[a]]

projectionsResult :: CheckedVocabulary -> Catalogue -> Response
projectionsResult root catalogue = success
  (object ["kind" .= String "projections","projections" .= map entry catalogue])
  (if null catalogue then ["No projections."] else map line catalogue)
  where
    entry (ProjectionDescriptor name binding plan result) = object ["name" .= name,"implementation" .= binding,
      "resultContract" .= descriptionOf result,"description" .= descriptionJson (P.description plan),"opaqueInputs" .= P.opaqueCount plan,
      "attributes" .= [summary attr | key <- nub (concat (inputPaths plan)), Just attr <- [lookupAttribute key root]]]
    line (ProjectionDescriptor name binding plan result) = Text.unpack (name <> " — " <> binding) ++ " :: " ++ haskellType (rootType result) ++ "\n" ++ describeInputs (P.description plan)

coverageEntry :: K.EntityId -> P.Coverage -> Value
coverageEntry key (P.Coverage status count) = object
  ["entity" .= K.entityKey key,"status" .= String statusText,"opaqueInputs" .= count,
   "missing" .= [object ["entity" .= K.entityKey e,"attribute" .= K.attributeKey a] | P.Missing e a <- missing]]
  where (statusText,missing) = case status of
          P.Outside -> ("outside",[])
          P.Complete -> ("complete",[])
          P.Incomplete xs -> ("incomplete",toList xs)

coverageResult :: Text.Text -> K.Knowledge -> P.CheckedProjection -> Response
coverageResult name facts plan = success
  (object ["kind" .= String "projectionCoverage","name" .= name,"opaqueInputs" .= P.opaqueCount plan,
    "entities" .= map (uncurry coverageEntry) selected])
  (("Declared input availability for " ++ Text.unpack name ++ " (opaque inputs: " ++ show (P.opaqueCount plan) ++ ")") :
    [Text.unpack (K.entityKey e) ++ " " ++ coverageLine c | (e,c) <- selected])
  where selected = P.selectedCoverage facts plan

entityListResult :: CheckedVocabulary -> K.Knowledge -> Response
entityListResult root facts = success
  (object ["kind" .= String "entities","entities" .=
    [object ["entity" .= K.entityKey key,"title" .= title,"attributes" .= attrs] | (key,title,attrs) <- subjects]])
  [Text.unpack (K.entityKey key <> maybe "" (" — " <>) title <> "  " <> Text.intercalate ", " attrs)
    | (key,title,attrs) <- subjects]
  where
    same (K.Assertion a _ _) (K.Assertion b _ _) = a == b
    subjects = [(key,entityTitle root pairs,nub (map (K.attributeKey . fst) pairs)) |
      rows@(K.Assertion key _ _:_) <- groupBy same (K.assertions facts),
      let pairs = [(a,v) | K.Assertion _ a v <- rows]]

entityResult :: CheckedVocabulary -> K.EntityId -> [(K.AttributeId,K.Value)] -> K.Knowledge -> Catalogue -> Response
entityResult root key pairs facts catalogue = success
  (object ["kind" .= String "entity","entity" .= K.entityKey key,"title" .= title,"assertions" .= map (rowJson root) rows,
    "incoming" .= incoming,"outgoing" .= outgoing,"projections" .=
      [object ["name" .= name,"coverage" .= coverageEntry key c] | (name,c) <- memberships]])
  (Text.unpack (K.entityKey key <> maybe "" (" — " <>) title) : map (Text.unpack . Text.decodeUtf8 . K.rowBytes) rows ++
    [Text.unpack name ++ " " ++ coverageLine c | (name,c) <- memberships] ++
    [Text.unpack (K.entityKey e <> " → " <> K.attributeKey a <> " → " <> K.entityKey t) ++ " " ++ concatMap pathStep path
    | (K.Assertion e a _,path,t) <- links])
  where
    title = entityTitle root pairs
    rows = [K.Assertion key a v | (a,v) <- pairs]
    memberships = [(name,c) | ProjectionDescriptor name _ plan _ <- catalogue, let c = P.coverage facts plan key, P.availability c /= P.Outside]
    links = [(row,path,t) | row@(K.Assertion e _ v) <- K.assertions facts,
      (path,t) <- K.referencePaths v, e == key || t == key]
    incoming = [edge row path t | (row,path,t) <- links, t == key]
    outgoing = [edge row path t | (row@(K.Assertion e _ _),path,t) <- links, e == key]
    edge row path target = object ["source" .= rowJson root row,"path" .= map step path,"target" .= K.entityKey target]
    pathStep (K.Field f) = "." ++ Text.unpack f
    pathStep (K.Position i) = "[" ++ show i ++ "]"
    pathStep K.SomeValue = ".Some"
    pathStep (K.Alternative name) = "." ++ Text.unpack name
    step (K.Field f) = object ["field" .= f]
    step (K.Position i) = object ["position" .= i]
    step K.SomeValue = String "Some"
    step (K.Alternative name) = object ["alternative" .= name]

descriptionJson :: P.ProjectionDescription -> Value
descriptionJson (P.ProjectionDescription selector fields) =
  object ["selection" .= population selector,"inputs" .= fields]
  where
    population (P.Equals a v) = toJSON [String "equals",String (K.attributeKey a),K.valueJSON v]
    population (P.Both l r) = toJSON [String "both",population l,population r]
    population s = toJSON s

describeInputs :: P.ProjectionDescription -> String
describeInputs (P.ProjectionDescription selector fields) = Text.unpack $
  Text.intercalate "\n" (("Select " <> population selector) : map input fields)
  where
    population P.AllSubjects = "all subjects"
    population (P.Present a) = "with " <> K.attributeKey a
    population (P.Equals a v) = K.attributeKey a <> " = " <> Text.decodeUtf8 (K.valueBytes v)
    population (P.Both l r) = population l <> " and " <> population r
    input P.Subject = "Entity key"
    input P.Computed = "Computed (opaque)"
    input (P.Required a) = "Required " <> K.attributeKey a
    input (P.Optional a) = "Optional " <> K.attributeKey a
    input (P.ManyValues a) = "All values of " <> K.attributeKey a
    input (P.Through a nested) = "Follow " <> K.attributeKey a <> " → " <> Text.intercalate ", " (map input nested)

coverageLine :: P.Coverage -> String
coverageLine (P.Coverage status count) = message ++ " (opaque inputs: " ++ show count ++ ")"
  where
    message = case status of
      P.Outside -> "outside"
      P.Complete -> "complete"
      P.Incomplete xs -> "incomplete, missing " ++ Text.unpack (Text.intercalate ", "
        [K.entityKey e <> " / " <> K.attributeKey a | P.Missing e a <- toList xs])
