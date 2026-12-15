-- Native SDK assertions and structural row round trips, without a guest build.
{-# LANGUAGE DataKinds, DeriveAnyClass, DerivingStrategies, OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless, forM_)
import Data.Either (isLeft)
import Data.Fixed (Fixed, E2)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (fromGregorian)
import GHC.Generics (Generic)
import qualified Kyyn.Attribute as H
import qualified Kyyn.AssertionQuery as Q
import Kyyn.Types.Vocabulary (checkVocabulary)
import Kyyn.Types.Assertion.Snapshot (ReadAccess(..))
import Data.List.NonEmpty (NonEmpty(..))
import Kyyn.Schema
import qualified Kyyn.Types.Assertion as K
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
  e <- right (entityId "acme")
  k <- right (H.assert e h x K.empty)
  rows <- traverse (right . K.parseRow . K.rowBytes) (K.assertions k)
  reopened <- right (K.knowledge rows)
  check "typed round trip" (H.values e h reopened == Right [x])

main :: IO ()
main = do
  e <- right (entityId "acme")
  other <- right (entityId "alice")
  names <- right (H.bind (attribute "name" :: AttributeDecl 'One Text))
  roles <- right (H.bind (attribute "role" :: AttributeDecl 'Many Role))
  check "empty declaration" (isLeft (H.bind (attribute "" :: AttributeDecl 'One Text)))
  check "empty subject" (isLeft (entityId ""))
  account <- right (H.assert e names "Acme" K.empty >>= H.assert e roles Customer)
  both <- right (H.assert e roles Supplier account >>= H.assert e roles Customer)
  check "canonical order ignores Eq and Ord" (fmap (map show) (H.values e roles both) == Right ["Customer","Supplier"])
  check "exact withdrawal" (H.retract e roles Supplier both == Right account)
  check "missing withdrawal" (isLeft (H.retract e roles Supplier account))
  changed <- right (H.assert e names "New" both)
  let K.Changes removed added = K.difference both changed
  check "replacement diff" (map K.rowBytes removed == ["[\"acme\",\"name\",\"Acme\"]"]
    && map K.rowBytes added == ["[\"acme\",\"name\",\"New\"]"])
  check "stale exact withdrawal" (isLeft (H.retract e names "Acme" changed))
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
  vocabulary <- right (checkVocabulary (SchemaMetadata [] [] [])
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
  check "distinct subjects" (Q.runQueryOn root (Q.subjects roles) == [e])
  check "presence short circuits" (Q.runLocally root (Q.subjectExists e) ==
    Right (True,[SubjectRead e managerKey]))
  check "incoming reference alone" (Q.runLocally root (Q.subjectExists other) ==
    Right (False,map (SubjectRead other) [managerKey,nameKey,roleKey]))
  check "accumulates absent pairs in program order" (Q.runLocally root
    (Q.project ((,,) <$> Q.require other names <*> Q.include (Q.values other roles) <*> Q.require other manager))
    == Right (Left (Q.Missing other nameKey :| [Q.Missing other managerKey]),
              map (SubjectRead other) [nameKey,roleKey,managerKey]))
  check "complete product" (Q.runQueryOn root (Q.project ((,) <$> Q.require e names <*> Q.require e manager))
    == Right ("Acme",other))
  k' <- right (H.assert other roles Customer k >>= H.assert e names "Renamed")
  root' <- right (Q.openRoot vocabulary handles k')
  check "membership ignores authored Eq" (Q.runQueryOn root' (Q.having roles Supplier) == [e])
  check "replacement preserves neighbors" (Q.runQueryOn root' (Q.having roles Customer) == [e,other]
    && Q.runQueryOn root' (Q.lookupOne e manager) == Just other)
  check "snapshot isolation" (Q.runQueryOn root (Q.lookupOne e names) == Just "Acme"
    && Q.runQueryOn root' (Q.lookupOne e names) == Just "Renamed")
