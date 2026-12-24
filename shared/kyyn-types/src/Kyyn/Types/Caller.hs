{-# LANGUAGE OverloadedStrings #-}
-- | Execution identity only. The host retains all grants and limits.
module Kyyn.Types.Caller (Caller(..), representedPrincipal) where

import Data.Aeson (FromJSON(..), ToJSON(..), object, withObject, (.:), (.=))
import Data.Text (Text)
import qualified Data.Text as T
import Kyyn.Types.Json (exactObject)
import Kyyn.Types.Mandate (Principal, principal, principalKey)

data Caller = Anonymous | Operator | Identified Principal deriving (Eq, Show)

representedPrincipal :: Caller -> Maybe Principal
representedPrincipal (Identified who) = Just who
representedPrincipal Anonymous = Nothing
representedPrincipal Operator = Nothing

-- The same tagged values are used in example metadata and on the private wire.
instance ToJSON Caller where
  toJSON Anonymous = object ["tag" .= ("Anonymous" :: Text)]
  toJSON Operator = object ["tag" .= ("Operator" :: Text)]
  toJSON (Identified who) =
    object ["tag" .= ("Identified" :: Text), "value" .= principalKey who]

instance FromJSON Caller where
  parseJSON value = withObject "caller" (\fields -> do
    tag <- fields .: "tag"
    let simple c = exactObject "caller" ["tag"] (const (pure c)) value
        identified parse = Identified <$> exactObject "caller" ["tag","value"]
          (\o -> o .: "value" >>= parse) value
        key = either (fail . T.unpack) pure . principal
    case tag :: Text of
      "Anonymous" -> simple Anonymous
      "Operator" -> simple Operator
      "Identified" -> identified key
      _ -> fail "Unknown caller mode") value
