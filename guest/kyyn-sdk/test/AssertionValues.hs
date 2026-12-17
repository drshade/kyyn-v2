-- Native SDK assertions and structural row round trips, without a guest build.
{-# LANGUAGE TypeApplications, DataKinds, DeriveAnyClass, DerivingStrategies, OverloadedStrings #-}
module Main (main) where

import MandateTests (mandateTests)
import Control.Monad (unless, forM_)
import qualified Data.Aeson as JSON
import Data.Either (isLeft)
import Data.Fixed (Fixed, E2)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import GHC.Generics (Generic)
import qualified Kyyn.Attribute as H
import qualified Kyyn.AssertionEdit as E
import Kyyn.Evolution.Preparation (runPlan, withSources)
import Kyyn.Evolution.Stored (Snapshot(..), Boundary(..), StepOrigin(..))
import Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..))
import Kyyn.Types.Diagnostic (Diagnostic(..), DiagnosticLocation(..))
import Kyyn.Edit.Internal (execStateT)
import qualified Kyyn.AssertionQuery as Q
import Kyyn.Types.Vocabulary (checkVocabulary)
import Kyyn.Types.Assertion.Snapshot (ReadAccess(..))
import Data.List.NonEmpty (NonEmpty(..))
import Kyyn.Schema
import Kyyn.Validation (assertionLocation)
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Types.Projection as P
import Kyyn.Types.Blob (BlobRef(..))

data Role = Customer | Supplier deriving stock (Show, Generic) deriving anyclass Contract
-- Deliberately different from the comparison defined by the checked codec.
instance Eq Role where _ == _ = True
instance Ord Role where compare _ _ = EQ

newtype Sku = Sku Text deriving stock (Show, Eq, Generic) deriving anyclass Contract

data Terms = Cash | Days Integer | Limit { amount :: Fixed E2, approver :: EntityId }
  deriving stock (Show, Eq, Generic) deriving anyclass Contract

data Address = Address { street :: Text, city :: Text, linesOfText :: [Maybe Text] }
  deriving stock (Show, Eq, Generic) deriving anyclass Contract

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

roundTrip :: forall a. (Eq a, Contract a) => a -> IO ()
roundTrip x = do
  h <- right (H.bind (attribute "example" :: AttributeDecl 'One a))
  e <- right (parseEntityId "acme")
  k <- right (H.assert e h x K.empty)
  rows <- traverse (right . K.parseRow . K.rowBytes) (K.assertions k)
  reopened <- right (K.knowledge rows)
  check "typed round trip" (H.values e h reopened == Right [x])

main :: IO ()
main = do
  mandateTests
  e <- right (parseEntityId "acme")
  other <- right (parseEntityId "alice")
  K.Assertion _ _ nested <- right (K.parseRow
    "[\"acme\",\"test\",[\"record\",[[\"ref\",\"alice\"],[\"team\",[\"list\",[[\"some\",[\"case\",\"Lead\",[\"ref\",\"alice\"]]],[\"ref\",\"alice\"]]]]]]]")
  check "nested reference paths distinguish text and repeated targets"
    (K.referencePaths nested ==
      [([K.Field "team",K.Position 0,K.SomeValue,K.Alternative "Lead"],other),
       ([K.Field "team",K.Position 1],other)] && K.valueReferences nested == [other,other])
  names <- right (H.bind (attribute "name" :: AttributeDecl 'One Text))
  roles <- right (H.bind (attribute "role" :: AttributeDecl 'Many Role))
  check "empty declaration" (isLeft (H.bind (attribute "" :: AttributeDecl 'One Text)))
  check "empty entity" (isLeft (parseEntityId ""))
  check "literal matches parsed entity" (entityLiteral "acme" == e)
  check "attribute key matches handle" (parseAttributeId "name" == Right (Q.attributeId names))
  check "typed assertion location" (assertionLocation e (Q.attributeId names) (Just "label") ==
    AssertionLocation "acme" "name" (Just "label"))
  account <- right (H.assert e names "Acme" K.empty >>= H.assert e roles Customer)
  both <- right (H.assert e roles Supplier account >>= H.assert e roles Customer)
  check "canonical order ignores Eq and Ord" (fmap (map show) (H.values e roles both) == Right ["Customer","Supplier"])
  check "exact withdrawal" (H.withdraw e roles Supplier both == Right account)
  check "missing withdrawal" (isLeft (H.withdraw e roles Supplier account))
  changed <- right (H.assert e names "New" both)
  let K.Changes removed added = K.difference both changed
  check "replacement diff" (map K.rowBytes removed == ["[\"acme\",\"name\",\"Acme\"]"]
    && map K.rowBytes added == ["[\"acme\",\"name\",\"New\"]"])
  check "stale exact withdrawal" (isLeft (H.withdraw e names "Acme" changed))
  cleared <- right (H.withdrawOne e names changed)
  check "withdraw once" (K.assertions cleared == filter (\(K.Assertion _ a _) -> a == H.attributeId roles) (K.assertions both)
    && isLeft (H.withdrawOne e names cleared))
  let address = Address "Main" "Cape Town" [Just "x",Nothing,Just "x"]
  roundTrip address
  roundTrip (Sku "ACME-001")
  roundTrip (Just (Nothing :: Maybe Integer))
  roundTrip (fromGregorian 2026 12 15)
  roundTrip (BlobRef (T.replicate 64 "a") 20 "text/plain" (Just "evidence"))
  roundTrip (True :: Bool)
  roundTrip (maxBound :: Int)
  forM_ [Cash,Days 30,Limit 123.45 other] roundTrip
  manager <- right (H.bind (attribute "manager" :: AttributeDecl 'One EntityId))
  linked <- right (H.assert e manager other K.empty)
  check "reference is tagged" (map K.rowBytes (K.assertions linked) == ["[\"acme\",\"manager\",[\"ref\",\"alice\"]]"])
  check "round trip identity" (H.values e manager linked == Right [other])
  vocabulary <- right (checkVocabulary (SchemaMetadata [] [])
    [("Schema.name",H.descriptor names),("Schema.roles",H.descriptor roles),("Schema.manager",H.descriptor manager)])
  let handles = [Q.Handle names,Q.Handle roles,Q.Handle manager]
      nameKey = H.attributeId names
      managerKey = H.attributeId manager
      roleKey = H.attributeId roles
  stale <- right (H.bind (attribute "name" :: AttributeDecl 'One Integer))
  k <- right (H.assert e manager other both)
  root <- right (Q.openRoot vocabulary handles k)
  check "stale handle at open" (isLeft (Q.openRoot vocabulary [Q.Handle stale,Q.Handle roles,Q.Handle manager] k))
  check "stale handle on absent pair" (isLeft (Q.runLocally root (Q.lookupOne other stale)))
  check "inverse lookup" (Q.runQueryOn root (Q.referencing manager other) == [e])
  check "distinct entities" (Q.runQueryOn root (Q.entities roles) == [e])
  check "presence short circuits" (Q.runLocally root (Q.entityExists e) ==
    Right (True,[EntityRead e managerKey]))
  check "incoming reference alone" (Q.runLocally root (Q.entityExists other) ==
    Right (False,map (EntityRead other) [managerKey,nameKey,roleKey]))
  check "accumulates absent pairs in program order" (Q.runLocally root
    (Q.project other ((,,) <$> Q.require names <*> Q.include (\key -> Q.values key roles) <*> Q.require manager))
    == Right (Left (Q.Missing other nameKey :| [Q.Missing other managerKey]),
              map (EntityRead other) [nameKey,roleKey,managerKey]))
  check "complete product" (Q.runQueryOn root (Q.project e ((,) <$> Q.require names <*> Q.require manager))
    == Right ("Acme",other))
  k' <- right (H.assert other roles Customer k >>= H.assert e names "Renamed")
  root' <- right (Q.openRoot vocabulary handles k')
  let supplier = Q.select (Q.both (Q.whereValue roles Supplier) (Q.with names))
        ((,) <$> Q.subject <*> Q.through manager (Q.require names))
  check "population intersection and subject selection" (Q.runLocally root' (Q.selectedEntities supplier)
    == Right ([e],[AttributeRead roleKey,AttributeRead nameKey]))
  check "all subjects excludes reference-only targets" (Q.runLocally root
    (Q.selectedEntities (Q.select Q.allEntities Q.subject)) ==
      Right ([e],map AttributeRead [managerKey,nameKey,roleKey]))
  check "outside selection" (Q.runQueryOn root' (Q.atEntity supplier other) == Nothing)
  check "missing input on linked subject" (Q.runQueryOn root (Q.atEntity supplier e)
    == Just (Left (Q.Missing other nameKey :| [])))
  check "absent link skips target, preserves siblings and duplicate reads"
    (Q.runLocally root (Q.project other ((,,) <$> Q.through manager (Q.require names)
      <*> Q.require manager <*> Q.require names)) == Right
      (Left (Q.Missing other managerKey :| [Q.Missing other managerKey,Q.Missing other nameKey]),
       map (EntityRead other) [managerKey,managerKey,nameKey]))
  check "dangling target has a key, empty collection and optional absence"
    (Q.runQueryOn root (Q.project e (Q.through manager
      ((,,) <$> Q.subject <*> Q.optionalOne names <*> Q.collectMany roles))) == Right (other,Nothing,[]))
  cyclic <- right (H.assert other manager e k >>= Q.openRoot vocabulary handles)
  check "finite cycle restores caller subject" (Q.runQueryOn cyclic
    (Q.project e ((,,) <$> Q.through manager Q.subject
      <*> Q.through manager (Q.through manager (Q.require names)) <*> Q.subject)) == Right (other,"Acme",e))
  let checked projection = right (Q.describe projection >>= P.checkProjection vocabulary)
      agreement projection current@(Q.Root _ facts) = do
        plan <- checked projection
        raw <- right (Q.describe projection)
        check "projection wire round trip" (JSON.eitherDecode (JSON.encode raw) == Right raw)
        let actual key = case Q.runQueryOn current (Q.atEntity projection key) of
              Nothing -> P.Outside
              Just (Left missing) -> P.Incomplete missing
              Just (Right _) -> P.Complete
        check "same population" (map fst (P.selectedCoverage facts plan) ==
          Q.runQueryOn current (Q.selectedEntities projection))
        forM_ [e,other] $ \key -> check "coverage agrees with typed execution"
          (P.availability (P.coverage facts plan key) == actual key)
  forM_ [root,root',cyclic] $ \current -> do
    agreement supplier current
    agreement (Q.select Q.allEntities ((,,,) <$> Q.optionalOne names <*> Q.collectMany roles
      <*> Q.through manager (Q.through manager (Q.require names))
      <*> Q.through manager (Q.require names))) current
    agreement (Q.select (Q.with roles) ((,) <$> Q.require names <*> Q.require names)) current
    agreement (Q.select (Q.whereValue roles Supplier) (Q.include (\key -> Q.values key roles))) current
  let opaque = Q.include (error "inspection executed author code" :: EntityId -> Q.Query Text)
  hidden <- checked (Q.select Q.allEntities ((,) <$> opaque <*> Q.through manager opaque))
  check "opaque count includes inaccessible paths" (P.coverage k' hidden other ==
    P.Coverage (P.Incomplete (Q.Missing other managerKey :| [])) 2)
  check "opaque completeness is structural" (P.coverage k hidden e == P.Coverage P.Complete 2)
  check "empty population retains opacity" (P.opaqueCount hidden == 2 &&
    null (P.selectedCoverage K.empty hidden))
  unknownKey <- right (parseAttributeId "unknown")
  let rejected selector inputs = isLeft (P.checkProjection vocabulary (P.ProjectionDescription selector inputs))
  check "reject unknown keys, non-reference hops and wrong cardinalities"
    (rejected (P.Present unknownKey) [] &&
     all (rejected P.AllSubjects . pure)
       [P.Through nameKey [],P.Required roleKey,P.ManyValues nameKey,P.Through managerKey [P.Optional roleKey]])
  wrongLiteral <- right (H.encodeValue names "Supplier")
  check "equality requires a value of the selected type" (rejected (P.Equals roleKey wrongLiteral) [])
  check "membership ignores authored Eq" (Q.runQueryOn root' (Q.having roles Supplier) == [e])
  check "replacement preserves neighbors" (Q.runQueryOn root' (Q.having roles Customer) == [e,other]
    && Q.runQueryOn root' (Q.lookupOne e manager) == Just other)
  check "snapshot isolation" (Q.runQueryOn root (Q.lookupOne e names) == Just "Acme"
    && Q.runQueryOn root' (Q.lookupOne e names) == Just "Renamed")
  let why = Rationale "Choose the current name" []
      run action = execStateT action root
  changedRoot <- right $ run $ do
    E.assert e names "Current"
    x <- E.queryEdit (Q.lookupOne e names)
    E.assert other names (maybe "missing" id x)
    E.withdrawOne e names
    E.withdraw e roles Customer
  check "working reads and targeted removal" (Q.runQueryOn changedRoot (Q.lookupOne other names) == Just "Current"
    && Q.runQueryOn changedRoot (Q.lookupOne e names) == Nothing
    && Q.runQueryOn changedRoot (Q.having roles Supplier) == [e])
  check "stale write" (isLeft (run (E.assert e stale 2)))
  check "withdraw absent" (isLeft (run (E.withdrawOne other names)))
  check "strict withdrawal location" (case run (E.assert e names "New" >> E.withdraw e names "Acme") of
    Left (EvolutionFailure [Diagnostic _ _ _ (Just (AssertionLocation "acme" "name" Nothing))]) -> True
    _ -> False)
  old <- right (H.bind (attribute "old" :: AttributeDecl 'Many Text))
  initial <- right (H.assert other old "C" K.empty >>= H.assert e old "B" >>= H.assert e old "A")
  let plan action input = runPlan action (Snapshot (E.Working vocabulary input) [])
      migrate = E.migrateAttribute @Text why "old" names
      unchanged _ xs = Right xs
      claims = [Remove (AttributeBinding "Schema.old")]
  (pairs,_,observations) <- right $ plan (do
    withSources claims (migrate (\_ xs -> Right [T.concat xs]))
    E.readAttributeValues @Text "name") initial
  check "grouped migration and working read" (pairs == [(e,"AB"),(other,"C")] &&
    case observations of [Observation Authored r c _ _] -> r == why && c == claims; _ -> False)
  check "refuse competing One" (isLeft (plan (migrate unchanged) initial))
  check "refuse duplicate Many" (isLeft (plan (E.migrateAttribute @Text why "old" roles
    (\_ _ -> Right [Supplier,Supplier])) initial))
  collision <- right (H.assert other names "C" initial)
  check "destination collision" (isLeft (plan (migrate (\_ _ -> Right [])) collision))
  check "remove absent" (isLeft (plan (E.removeAttribute why "absent") initial))
  check "wrong input contract" (isLeft (plan (E.readAttributeValues @Integer "old") initial))
  (_,Snapshot (E.Working _ removedAll) _,_) <- right (plan (migrate (\_ _ -> Right [])) initial)
  check "empty conversion withdraws groups" (removedAll == K.empty)
  (_,Snapshot (E.Working _ same) _,_) <- right (plan (migrate unchanged) k)
  check "empty source with populated target" (same == k)
  (_,Snapshot (E.Working _ replaced) _,_) <- right (plan
    (E.migrateAttribute @Text why "name" names (\_ -> Right . map T.toUpper)) k)
  check "in-place migration" (H.values e names replaced == Right ["ACME"])
