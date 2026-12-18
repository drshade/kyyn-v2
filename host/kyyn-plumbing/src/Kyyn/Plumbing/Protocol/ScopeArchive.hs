module Kyyn.Plumbing.Protocol.ScopeArchive
  ( parseDeclaration, scopeShape, scopeValue, parseScope, deltaShape, deltaValue, parseDelta ) where

import Control.Monad (unless)
import Data.Aeson (Value(..), object, (.=), (.:), withObject, withArray)
import qualified Data.Aeson.KeyMap as Keys
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Base64 as Base64
import Data.Foldable (toList)
import qualified Data.List.NonEmpty as NE
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Kyyn.Domain.DataType (Shape(..), ScalarKind(..))
import Kyyn.Domain.EvolutionReport (SourceDelta(..))
import Kyyn.Domain.EvolutionScope
import Kyyn.Domain.Path (relativePath, relativeName)
import Kyyn.Types.Evolution (Declaration(..), Subject(..), declarationValue)

text :: Shape
text = Scalar TextScalar

declarationShape :: Eq path => [Subject path] -> Shape
declarationShape subjects = Record [("operation",text),("subject",Union
  ([(name,Just text) | name <- ["Query","Tool","View","Output","PluginPackage","PluginConfiguration",
    "Module","Page","Example","SupportingFile","ProjectionBinding","AttributeBinding"]] ++ [(name,Nothing) | name <-
    ["MetadataBinding","ValidatorBinding","ModelConfiguration","BuildDefinition",
     "DependencyLock","DefinitionSource"] ++ ["MandateBinding" | MandateBinding `elem` subjects] ++
     ["Manifesto" | Manifesto `elem` subjects]]))]

-- Used for both the guest reply and the stored report.
parseDeclaration :: Value -> Parser Claim
parseDeclaration = withObject "Declaration" $ \fields -> do
  unless (Keys.size fields == 2) (fail "Unexpected declaration fields")
  operation <- fields .: "operation" :: Parser Text.Text
  constructor <- case operation of
    "Add" -> pure Add
    "Modify" -> pure Modify
    "Remove" -> pure Remove
    _ -> fail "Unknown source operation"
  constructor <$> (fields .: "subject" >>= withObject "Subject" (\subject -> do
    tag <- subject .: "tag" :: Parser Text.Text
    let named f = do
          unless (Keys.size subject == 2) (fail "Unexpected subject fields")
          subject .: "value" >>= f
        single value = do
          unless (Keys.size subject == 1) (fail "Unexpected singleton subject identity")
          pure value
        path f = named (either fail (pure . f) . relativePath . Text.unpack)
    case tag of
      "Query" -> named (pure . Query)
      "Tool" -> named (pure . Tool)
      "View" -> named (pure . View)
      "Output" -> named (pure . Output)
      "PluginPackage" -> named (pure . PluginPackage)
      "PluginConfiguration" -> named (pure . PluginConfiguration)
      "Module" -> named (pure . Module)
      "Page" -> path Page
      "Example" -> named (pure . Example)
      "SupportingFile" -> path SupportingFile
      "ProjectionBinding" -> named (pure . ProjectionBinding)
      "AttributeBinding" -> named (pure . AttributeBinding)
      "MetadataBinding" -> single MetadataBinding
      "ValidatorBinding" -> single ValidatorBinding
      "ModelConfiguration" -> single ModelConfiguration
      "BuildDefinition" -> single BuildDefinition
      "DependencyLock" -> single DependencyLock
      "Manifesto" -> single Manifesto
      "MandateBinding" -> single MandateBinding
      "DefinitionSource" -> single DefinitionSource
      _ -> fail "Unknown source subject"))

-- Extend the union only for subjects present in the claims or observations.
scopeShape :: ScopeReport -> Shape
scopeShape (ScopeReport claims effects) = Record [("claims",List (List declaration)),
  ("observed",List (Record [("declaration",declaration),("paths",List text)]))]
  where
    declaration = declarationShape (map subjectOf
      (concat claims ++ map effectClaim effects))

scopeValue :: ScopeReport -> Value
scopeValue (ScopeReport claims effects) = object
  ["claims" .= map (map encode) claims, "observed" .= map effect effects]
  where
    encode = declarationValue (Text.pack . relativeName)
    effect item = object ["declaration" .= encode (effectClaim item), "paths" .= case item of
      PackageEffect _ -> []
      SourceEffect _ paths -> map relativeName (NE.toList paths)]

parseScope :: Value -> Parser ScopeReport
parseScope = withObject "Scope" $ \fields -> ScopeReport
  <$> (fields .: "claims" >>= list (list parseDeclaration))
  <*> (fields .: "observed" >>= list effect)
  where
    list parser = withArray "List" (traverse parser . toList)
    effect = withObject "Effect" $ \fields -> do
      claim <- fields .: "declaration" >>= parseDeclaration
      paths <- fields .: "paths" >>= traverse (either fail pure . relativePath)
      case (subjectOf claim,NE.nonEmpty paths) of
        (PluginPackage _,Nothing) -> pure (PackageEffect claim)
        (PluginPackage _,Just _) -> fail "Package paths belong in the plugin report"
        (_,Just ps) -> pure (SourceEffect claim ps)
        (_,Nothing) -> fail "Empty source effect"

deltaShape :: Shape
deltaShape = Record [("path",text),("before",Optional text),("after",Optional text)]

deltaValue :: SourceDelta -> Value
deltaValue delta = case delta of
  Added path new -> sides path Nothing (Just new)
  Modified path old new -> sides path (Just old) (Just new)
  Removed path old -> sides path (Just old) Nothing
  where
    sides path old new = object ["path" .= relativeName path,"before" .= bytes old,"after" .= bytes new]
    bytes Nothing = object ["tag" .= String "None"]
    bytes (Just value) = object ["tag" .= String "Some","value" .= Text.decodeUtf8 (Base64.encode value)]

parseDelta :: Value -> Parser SourceDelta
parseDelta = withObject "Source delta" $ \fields -> do
  path <- fields .: "path" >>= either fail pure . relativePath
  before <- fields .: "before" >>= bytes
  after <- fields .: "after" >>= bytes
  case (before,after) of
    (Nothing,Just new) -> pure (Added path new)
    (Just old,Nothing) -> pure (Removed path old)
    (Just old,Just new) | old /= new -> pure (Modified path old new)
    _ -> fail "Source delta has no change"
  where
    bytes = withObject "Optional bytes" $ \fields -> do
      tag <- fields .: "tag" :: Parser Text.Text
      case tag of
        "None" -> pure Nothing
        "Some" -> fields .: "value" >>= either fail (pure . Just) . Base64.decode . Text.encodeUtf8
        _ -> fail "Invalid byte side"
