{-# LANGUAGE PatternSynonyms, OverloadedStrings, ScopedTypeVariables, TypeApplications, OverloadedRecordDot #-}
-- Internal stored-data representation. Never exposed as an author mutation API.
module Kyyn.Evolution.Stored
  ( StoredSnapshot, pattern StoredSnapshot, Snapshot(..), Collections, RecordedValue(..), StoredRecipe(..), Observation, Boundary(..)
  , StepOrigin(..), declarationError, checkDeclarationPaths, decodeStored, encodeStored, decodeFact, encodeFact, failure
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as Keys
import Kyyn.Contract
import Kyyn.Contract.Wire (toWire, fromWire)
import Kyyn.Types.Fact (Fact(..), FactId(..), parseFactId)
import Kyyn.Types.KnowledgeBase (Recipe)
import Kyyn.Types.Evolution (EvolutionFailure(..), Rationale, Declaration)
import Kyyn.Types.Diagnostic (Diagnostic(location), DiagnosticLocation(SourceLocation), errorDiagnostic)
import GHC.Stack (HasCallStack, withFrozenCallStack, callStack, getCallStack, SrcLoc(..))
import Kyyn.Types.StoredShape

-- Each recorded fact value includes the full id/value envelope.
data RecordedValue = RecordedValue StoredShape Value deriving (Eq, Show)
data StoredRecipe = StoredRecipe Recipe (Maybe Text) RecordedValue deriving (Eq, Show)
data Snapshot payload = Snapshot payload [Fact StoredRecipe] deriving (Eq, Show)
type Collections = ([(Text,RecordedValue)], [(Text,[Fact RecordedValue])])
type StoredSnapshot = Snapshot Collections
pattern StoredSnapshot :: [(Text,RecordedValue)] -> [(Text,[Fact RecordedValue])] -> [Fact StoredRecipe] -> StoredSnapshot
pattern StoredSnapshot fields collections recipes = Snapshot (fields,collections) recipes
{-# COMPLETE StoredSnapshot #-}
data StepOrigin = Authored | TargetProjection deriving (Eq, Show)
type Observation = Boundary Collections
data Boundary payload = Observation StepOrigin Rationale [Declaration Text] (Snapshot payload) (Snapshot payload)
  deriving (Eq, Show)

-- Freeze the caller's stack at the authoring operation, before evaluation.
declarationError :: HasCallStack => Text -> Diagnostic
declarationError reason = (errorDiagnostic "evolution.declarations" reason) { location = source }
  where
    source = case getCallStack callStack of
      (_,site):_ -> Just (SourceLocation (Text.pack (srcLocFile site))
        (fromIntegral (srcLocStartLine site)) (fromIntegral (srcLocStartCol site)))
      [] -> Nothing

-- Reject bad paths while the authoring call site is still available.
-- The host independently checks every path at the wire boundary.
checkDeclarationPaths :: HasCallStack => [Declaration Text] -> Either EvolutionFailure ()
checkDeclarationPaths = mapM_ (mapM_ checkPath)
  where
    checkPath path
      | Text.any (`elem` ("\\\0:" :: String)) path
        || any (`elem` ["",".",".."]) (Text.splitOn "/" path) =
          Left (EvolutionFailure [withFrozenCallStack (declarationError
            ("Expected a target-relative path without empty, . or .. components: " <> path))])
      | otherwise = Right ()

decodeStored :: forall a. Contract a => RecordedValue -> Either EvolutionFailure a
decodeStored (RecordedValue actual value) = do
  compiled <- either (failure . Text.pack . show) Right (compileContract (contract @a))
  expected <- either failure Right (storedShape compiled.description)
  if canonicalShape actual /= expected then failure "Stored shape does not match selected decoding view"
    else either failure Right (compiled.codec.decode (fromWire value))

encodeStored :: forall a. Contract a => a -> Either EvolutionFailure RecordedValue
encodeStored value = do
  compiled <- either (failure . Text.pack . show) Right (compileContract (contract @a))
  shape <- either failure Right (storedShape compiled.description)
  pure (RecordedValue shape (toWire (compiled.codec.encode value)))

failure :: Text -> Either EvolutionFailure a
failure message = Left (EvolutionFailure [errorDiagnostic "evolution.preparation" message])

encodeFact :: Contract a => Fact a -> Either EvolutionFailure RecordedValue
encodeFact (Fact (FactId name) value) = do
  _ <- either failure Right (parseFactId name)
  RecordedValue shape encoded <- encodeStored value
  pure (RecordedValue (StoredRecord [("id",StoredText),("value",shape)])
    (Object (Keys.fromList [("id",String name),("value",encoded)])))

decodeFact :: Contract a => RecordedValue -> Either EvolutionFailure (Fact a)
decodeFact (RecordedValue shape (Object object))
  | StoredRecord [("id",StoredText),("value",payload)] <- canonicalShape shape
  , fields <- Keys.toList object
  , length fields == 2
  , Just (String rawId) <- lookup "id" fields
  , Just value <- lookup "value" fields = do
      identity <- either failure Right (parseFactId (rawId))
      Fact identity <$> decodeStored (RecordedValue payload value)
decodeFact _ = failure "Invalid stored fact envelope"
