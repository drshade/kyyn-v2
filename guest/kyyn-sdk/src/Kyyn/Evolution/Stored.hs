{-# LANGUAGE OverloadedStrings, ScopedTypeVariables, TypeApplications, OverloadedRecordDot #-}
-- Internal stored-data representation. Never exposed as an author mutation API.
module Kyyn.Evolution.Stored
  ( Snapshot(..), RecordedValue(..), StoredRecipe(..), Boundary(..)
  , StepOrigin(..), declarationError, checkDeclarationPaths, decodeStored, encodeStored, failure
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Data.Aeson (Value(..))
import Kyyn.Contract
import Kyyn.Contract.Wire (toWire, fromWire)
import Kyyn.Types.Fact (Fact)
import Kyyn.Types.KnowledgeBase (Recipe)
import Kyyn.Types.Evolution (EvolutionFailure(..), Rationale, Declaration)
import Kyyn.Types.Diagnostic (Diagnostic(location), DiagnosticLocation(SourceLocation), errorDiagnostic)
import GHC.Stack (HasCallStack, withFrozenCallStack, callStack, getCallStack, SrcLoc(..))
import Kyyn.Types.StoredShape

data RecordedValue = RecordedValue StoredShape Value deriving (Eq, Show)
data StoredRecipe = StoredRecipe Recipe (Maybe Text) RecordedValue deriving (Eq, Show)
data Snapshot payload = Snapshot payload [Fact StoredRecipe] deriving (Eq, Show)
data StepOrigin = Authored | TargetProjection deriving (Eq, Show)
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
