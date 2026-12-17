-- | Check a decision against the exact knowledge supplied to the guest.
-- The resulting snapshot is a read view only. It cannot stand in for a
-- validated root or authorise any mutation.
module Kyyn.Plumbing.Protocol.Mandate (ReadDecision(..), decodeMandateReply) where

import Control.Monad (unless)
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Snapshot (parseSnapshot)
import Kyyn.Types.Guest (MandateReply(..))
import Kyyn.Types.Mandate (Structure)
import Kyyn.Types.Wire (decodeWire)

data ReadDecision = ReadDecision
  { visibleKnowledge :: K.Knowledge, permittedStructure :: [Structure]
  , mayManage :: Bool, mayCreate :: Bool, mayAccept :: Bool }
  deriving (Eq, Show)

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
