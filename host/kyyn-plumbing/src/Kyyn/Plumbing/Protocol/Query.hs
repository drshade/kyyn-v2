module Kyyn.Plumbing.Protocol.Query (decodeQueryReply, decodeAssertionReply) where

import Kyyn.Types.Wire (decodeWire)
import Control.Monad (unless)
import Data.Aeson (Value, withObject, withArray, (.:))
import Data.Aeson.Types (parseEither, Parser)
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString as Bytes
import Data.Foldable (toList)
import Data.List (sort, intercalate)
import qualified Data.Text as T
import Kyyn.Types.Assertion (Descriptor(..), attributeIdFromText, entityId)
import qualified Kyyn.Types.Assertion.Snapshot as S
import Kyyn.Types.Vocabulary (Vocabulary, attributes)
import Kyyn.Types.Fact (FactId(..))
import Kyyn.Types.Query (ReadAccess(..))

decodeQueryReply :: Bytes.ByteString -> Either String (Value, [ReadAccess])
decodeQueryReply = decodeReply access
  where
    access = withObject "ReadAccess" $ \o -> do
      kind <- o .: "tag"
      case kind :: String of
        "Collection" | sort (Keys.keys o) == ["collection", "tag"] -> CollectionRead <$> o .: "collection"
        "Fact" | sort (Keys.keys o) == ["collection", "factId", "tag"] ->
          FactRead <$> o .: "collection" <*> (FactId <$> o .: "factId")
        _ -> fail ("Invalid read access: " ++ intercalate ", " (map show (Keys.keys o)))

decodeAssertionReply :: Vocabulary -> Bytes.ByteString -> Either String (Value,[S.ReadAccess])
decodeAssertionReply vocabulary = decodeReply access
  where
    declared = [a | (_,Descriptor a _ _) <- attributes vocabulary]
    access = withObject "Assertion read" $ \o -> do
      kind <- o .: "tag"
      a <- o .: "attribute" >>= either (fail . T.unpack) pure . attributeIdFromText
      unless (a `elem` declared) (fail "Undeclared attribute in read trace")
      case kind :: String of
        "Attribute" | sort (Keys.keys o) == ["attribute","tag"] -> pure (S.AttributeRead a)
        "Subject" | sort (Keys.keys o) == ["attribute","entity","tag"] -> do
          e <- o .: "entity" >>= either (fail . T.unpack) pure . entityId
          pure (S.SubjectRead e a)
        _ -> fail "Invalid assertion read"

decodeReply :: (Value -> Parser a) -> Bytes.ByteString -> Either String (Value,[a])
decodeReply access bytes = decodeWire bytes >>= parseEither
  (withObject "QueryReply" $ \o -> do
    unless (sort (Keys.keys o) == ["result", "trace"]) (fail "Expected result and trace")
    value <- o .: "result"
    trace <- o .: "trace" >>= withArray "ReadTrace" (traverse access . toList)
    pure (value, trace))
