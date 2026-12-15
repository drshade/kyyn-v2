module Kyyn.Plumbing.Protocol.Validation (decodeReport, parseReport, diagnosticValue) where

import Kyyn.Types.Wire (decodeWire)
import Control.Monad (unless)
import Data.Aeson (Value(..), object, (.=), Object, withObject, withArray, parseJSON, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.ByteString as Bytes
import Data.Foldable (toList)
import Data.List (sort)
import qualified Data.Text as Text
import Kyyn.Domain.Diagnostic

decodeReport :: Bytes.ByteString -> Either String ValidationReport
decodeReport bytes = decodeWire bytes >>= parseEither parseReport

parseReport :: Value -> Parser ValidationReport
parseReport = withArray "ValidationReport" (fmap ValidationReport . traverse diagnostic . toList)
  where
    diagnostic = exact "Diagnostic" ["severity", "code", "message", "location"] $ \o ->
      Diagnostic <$> (o .: "severity" >>= level) <*> o .: "code" <*> o .: "message"
        <*> (o .: "location" >>= optional place)
    level = exact "Severity" ["tag"] $ \o -> do
      tag <- o .: "tag"
      case tag :: String of
        "Warning" -> pure Warning
        "Error" -> pure Error
        _ -> fail "Unknown diagnostic severity"
    place = exact "DiagnosticLocation" ["tag", "value"] $ \o -> do
      tag <- o .: "tag"
      value <- o .: "value"
      case tag :: String of
        "Assertion" -> exact "AssertionLocation" ["entity", "attribute", "field"] (\p ->
          AssertionLocation <$> p .: "entity" <*> p .: "attribute" <*> (p .: "field" >>= optional pureText)) value
        "Fact" -> exact "FactLocation" ["collection", "factId", "field"] (\p ->
          FactLocation <$> p .: "collection" <*> p .: "factId" <*> (p .: "field" >>= optional pureText)) value
        "Source" -> exact "SourceLocation" ["file", "line", "column"] (\p ->
          SourceLocation <$> p .: "file" <*> (p .: "line" >>= integer) <*> (p .: "column" >>= integer)) value
        "Example" -> ExampleLocation <$> pureText value
        _ -> fail "Unknown diagnostic location"
    pureText :: Value -> Parser Text.Text
    pureText = parseJSON
    integer value = do
      source <- Text.unpack <$> pureText value
      case reads source of
        [(n, "")] | n > 0 && show (n :: Integer) == source -> pure n
        _ -> fail "Expected positive canonical source coordinate"

optional :: (Value -> Parser a) -> Value -> Parser (Maybe a)
optional parse = withObject "Optional" $ \o -> do
  tag <- o .: "tag"
  case tag :: String of
    "None" | Keys.keys o == ["tag"] -> pure Nothing
    "Some" | sort (Keys.keys o) == ["tag", "value"] -> Just <$> (o .: "value" >>= parse)
    _ -> fail "Expected None or Some with one value"

exact :: String -> [Key] -> (Object -> Parser a) -> Value -> Parser a
exact label expected parse = withObject label $ \o -> do
  unless (sort (Keys.keys o) == sort expected) (fail (label ++ ": unexpected or missing fields"))
  parse o

diagnosticValue :: Diagnostic -> Value
diagnosticValue (Diagnostic severity code message location) = object
  ["severity" .= object ["tag" .= show severity],"code" .= code,"message" .= message,
   "location" .= maybe none (some . place) location]
  where
    place (AssertionLocation entity identity field) = object ["tag" .= String "Assertion","value" .= object
      ["entity" .= entity,"attribute" .= identity,"field" .= maybe none (some . String) field]]
    place (FactLocation collection identity field) = object ["tag" .= String "Fact","value" .= object
      ["collection" .= collection,"factId" .= identity,"field" .= maybe none (some . String) field]]
    place (SourceLocation file line column) = object ["tag" .= String "Source","value" .= object
      ["file" .= file,"line" .= show line,"column" .= show column]]
    place (ExampleLocation name) = object ["tag" .= String "Example","value" .= name]



none :: Value
none = object ["tag" .= String "None"]
some :: Value -> Value
some value = object ["tag" .= String "Some","value" .= value]
