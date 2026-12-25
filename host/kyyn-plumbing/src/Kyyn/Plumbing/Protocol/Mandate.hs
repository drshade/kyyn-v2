-- | Check a decision against the exact knowledge supplied to the guest.
-- The resulting snapshot is a read view only. It cannot stand in for a
-- validated root or authorise any mutation.
module Kyyn.Plumbing.Protocol.Mandate (ReadDecision(..), decodeMandateReply, decodeToolDecisions, changeRequest, checkVerdict) where

import Control.Monad (unless)
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Snapshot (parseSnapshot, snapshotValue)
import Kyyn.Types.Guest (MandateReply(..), MandateCheck(..), MandateVerdict(..))
import Kyyn.Types.Mandate (Purpose, Principal, principalKey)
import Kyyn.Domain.Mandate (ReadDecision(..))
import Kyyn.Types.Wire (decodeWire, parseWire)

decodeMandateReply :: K.Knowledge -> Bytes.ByteString -> Either String ReadDecision
decodeMandateReply accepted bytes = do
  MandateReply raw names manage create accept <- decodeWire bytes
  selected <- either (const (Left "Invalid mandate snapshot")) Right (parseSnapshot raw)
  let K.Changes _ added = K.difference accepted selected
  unless (null added) (Left "Mandate returned assertions outside the supplied snapshot")
  let name = Text.pack . show
      flags = [flag | flag <- [minBound..maxBound], name flag `elem` names]
  unless (map name flags == names) (Left "Invalid or noncanonical mandate flags")
  pure (ReadDecision selected flags manage create accept)

decodeToolDecisions :: [Text.Text] -> Bytes.ByteString -> Either String [Text.Text]
decodeToolDecisions expected bytes = do
  answers <- decodeWire bytes
  unless (map fst answers == expected) (Left "Tool decisions do not match the requested names")
  pure [name | (name, True) <- answers]

changeRequest :: Principal -> K.Knowledge -> Purpose -> [K.Changes] -> Either String MandateCheck
changeRequest who accepted purpose changes =
  MandateCheck (principalKey who) <$> snapshotValue accepted <*> pure purpose <*> traverse step changes
  where
    triples = traverse (parseWire . K.rowBytes)
    step (K.Changes removed added) = (,) <$> triples removed <*> triples added

checkVerdict :: MandateCheck -> Bytes.ByteString -> Either String ()
checkVerdict expected bytes = do
  MandateVerdict actual allowed <- decodeWire bytes
  unless (expected == actual && allowed) (Left "Mandate refused")
