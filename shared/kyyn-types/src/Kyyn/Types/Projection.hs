{-# LANGUAGE DataKinds, OverloadedStrings #-}
-- | Structural descriptions contain no executable guest values.
module Kyyn.Types.Projection
  ( Selection(..), Input(..), ProjectionDescription(..), Missing(..)
  , Availability(..), Coverage(..), CheckedProjection, checkProjection
  , description, opaqueCount, coverage, selectedCoverage
  ) where

import Control.Monad (unless)
import Data.Aeson (ToJSON(..), FromJSON(..), object, (.=), (.:))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson as J
import Data.Foldable (toList)
import Data.Text (unpack)
import Data.Text.Encoding (decodeUtf8,encodeUtf8)
import Kyyn.Types.Json (exactObject)
import Kyyn.Types.Wire (parseWire)
import Data.List (group)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Numeric.Natural (Natural)
import Kyyn.Types.Assertion
import Kyyn.Types.Assertion.Value (loadValue,parseValue)
import Kyyn.Types.Contract (Description(..), ScalarKind(..))
import Kyyn.Types.Vocabulary (Vocabulary, attributes)

data Selection = AllSubjects | Present AttributeId | Equals AttributeId Value
               | Both Selection Selection deriving (Eq,Show)
data Input = Subject | Required AttributeId | Optional AttributeId
           | ManyValues AttributeId | Through AttributeId [Input] | Computed
           deriving (Eq,Show)
data ProjectionDescription = ProjectionDescription Selection [Input] deriving (Eq,Show)
data Missing = Missing EntityId AttributeId deriving (Eq,Show)
data Availability = Outside | Incomplete (NonEmpty Missing) | Complete deriving (Eq,Show)
data Coverage = Coverage { availability :: Availability, opaqueInputs :: Natural } deriving (Eq,Show)
newtype CheckedProjection = CheckedProjection { description :: ProjectionDescription } deriving (Eq,Show)

checkProjection :: Vocabulary -> ProjectionDescription -> Either Text CheckedProjection
checkProjection vocabulary raw@(ProjectionDescription selection inputs) = do
  population selection
  mapM_ input inputs
  pure (CheckedProjection raw)
  where
    schema = Map.fromList [(a,(c,d)) | (_,Descriptor a c d) <- attributes vocabulary]
    lookupKey a = maybe (Left ("Unknown attribute: " <> attributeKey a)) Right (Map.lookup a schema)
    expect c a = do
      (actual,d) <- lookupKey a
      unless (actual == c) (Left ("Wrong cardinality: " <> attributeKey a))
      pure d
    population AllSubjects = pure ()
    population (Present a) = () <$ lookupKey a
    population (Equals a v) = do
      (_,d) <- lookupKey a
      () <$ loadValue d v
    population (Both a b) = population a >> population b
    input Subject = pure ()
    input Computed = pure ()
    input (Required a) = () <$ expect One a
    input (Optional a) = () <$ expect One a
    input (ManyValues a) = () <$ expect Many a
    input (Through a nested) = do
      d <- expect One a
      unless (reference d) (Left ("Expected an entity reference: " <> attributeKey a))
      mapM_ input nested
    reference (NamedDescription _ d) = reference d
    reference (DocumentedDescription _ d) = reference d
    reference (CheckedDescription _ d) = reference d
    reference (ScalarDescription _ EntityIdScalar _ _) = True
    reference _ = False

opaqueCount :: CheckedProjection -> Natural
opaqueCount (CheckedProjection (ProjectionDescription _ inputs)) = sum (map count inputs)
  where
    count Computed = 1
    count (Through _ nested) = sum (map count nested)
    count _ = 0

-- Callers supply the checked assertion set for this vocabulary. Only
-- through changes the subject, and recursion consumes a finite input tree.
coverage :: Knowledge -> CheckedProjection -> EntityId -> Coverage
coverage k p e
  | any (\(Assertion s _ _) -> e == s) (assertions k) = subjectCoverage k p e
  | otherwise = Coverage Outside (opaqueCount p)

selectedCoverage :: Knowledge -> CheckedProjection -> [(EntityId,Coverage)]
selectedCoverage k p = [(e,c) | e:_ <- group [s | Assertion s _ _ <- assertions k],
                        let c = subjectCoverage k p e, availability c /= Outside]

subjectCoverage :: Knowledge -> CheckedProjection -> EntityId -> Coverage
subjectCoverage k p@(CheckedProjection (ProjectionDescription selection inputs)) e =
  Coverage result (opaqueCount p)
  where
    result | not (selected selection) = Outside
           | otherwise = case concatMap (missing e) inputs of
               [] -> Complete
               x:xs -> Incomplete (x :| xs)
    selected AllSubjects = True
    selected (Present a) = not (null (values e a k))
    selected (Equals a v) = v `elem` values e a k
    selected (Both a b) = selected a && selected b
    missing key (Required a) = [Missing key a | null (values key a k)]
    missing key (Through a nested) = case values key a k of
      [v] | [([],target)] <- referencePaths v -> concatMap (missing target) nested
      _ -> [Missing key a]
    missing _ _ = []

-- Tagged arrays keep the wire shape exact, including the canonical
-- assertion literal used by Equals (wire text alone loses references).
instance ToJSON ProjectionDescription where
  toJSON (ProjectionDescription selector inputs) =
    object ["selection" .= selector, "inputs" .= inputs]

instance FromJSON ProjectionDescription where
  parseJSON = exactObject "projection" ["selection","inputs"] $ \o ->
    ProjectionDescription <$> o .: "selection" <*> o .: "inputs"

instance ToJSON Selection where
  toJSON s = toJSON $ case s of
    AllSubjects -> [J.String "all"]
    Present a -> [J.String "present",J.String (attributeKey a)]
    Equals a v -> [J.String "equals",J.String (attributeKey a),toJSON (decodeUtf8 (valueBytes v))]
    Both l r -> [J.String "both",toJSON l,toJSON r]

instance FromJSON Selection where
  parseJSON = J.withArray "population" $ \xs -> case toList xs of
    [J.String "all"] -> pure AllSubjects
    [J.String "present",a] -> Present <$> keyParser a
    [J.String "equals",a,J.String t] -> do
      raw <- either fail pure (parseWire (encodeUtf8 t))
      v <- either (fail . unpack) pure (parseValue raw)
      unless (valueBytes v == encodeUtf8 t) (fail "Noncanonical selection value")
      Equals <$> keyParser a <*> pure v
    [J.String "both",l,r] -> Both <$> parseJSON l <*> parseJSON r
    _ -> fail "Invalid population"

keyParser :: J.Value -> Parser AttributeId
keyParser = J.withText "attribute" (either (fail . unpack) pure . attributeIdFromText)

instance ToJSON Input where
  toJSON item = toJSON $ case item of
    Subject -> [J.String "subject"]
    Required a -> [J.String "require",J.String (attributeKey a)]
    Optional a -> [J.String "optionalOne",J.String (attributeKey a)]
    ManyValues a -> [J.String "collectMany",J.String (attributeKey a)]
    Through a nested -> [J.String "through",J.String (attributeKey a),toJSON nested]
    Computed -> [J.String "include"]

instance FromJSON Input where
  parseJSON = J.withArray "projection input" $ \xs -> case toList xs of
    [J.String "subject"] -> pure Subject
    [J.String "require",a] -> Required <$> keyParser a
    [J.String "optionalOne",a] -> Optional <$> keyParser a
    [J.String "collectMany",a] -> ManyValues <$> keyParser a
    [J.String "through",a,nested] -> Through <$> keyParser a <*> parseJSON nested
    [J.String "include"] -> pure Computed
    _ -> fail "Invalid projection input"
