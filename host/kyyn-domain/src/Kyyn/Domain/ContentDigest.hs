module Kyyn.Domain.ContentDigest (digestText) where
import qualified Crypto.Hash.SHA256 as SHA
import qualified Data.ByteString as Bytes
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Numeric (showHex)

-- Lowercase hexadecimal SHA-256 of each input's exact UTF-8 bytes, in order.
digestText :: [Text] -> [Text]
digestText = map digest
  where
    digest = Text.pack . concatMap byte . Bytes.unpack . SHA.hash . Text.encodeUtf8
    byte value = let hex = showHex value "" in replicate (2 - length hex) '0' ++ hex
