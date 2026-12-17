{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Runtime.AssertionQuery
  ( module Kyyn.AssertionQuery, CompiledRoot, compiledRoot, snapshot, executeQuery, validateRoot, executeProjection ) where

import Control.DeepSeq (force)
import Control.Exception (SomeAsyncException, SomeException, catch, displayException, evaluate, fromException, throwIO)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Contract (ProjectionError(..))
import Kyyn.Types.Guest (DescribedRoot(..))
import Data.Aeson (Value, toJSON)
import qualified Data.Text as T
import Kyyn.AssertionQuery hiding (Root(..))
import Kyyn.AssertionQuery (Root)
import Kyyn.Runtime.Json
import Kyyn.Runtime.Validation (encodeReportValue)
import Kyyn.Types.Assertion.Snapshot (parseSnapshot, accessValue)
import Kyyn.Types.Diagnostic (ValidationReport)
import Kyyn.Types.Vocabulary (Vocabulary)

type CompiledRoot = Either ProjectionError (DescribedRoot,[CheckedHandle])

compiledRoot :: Either String Vocabulary -> [CheckedHandle] -> [T.Text] -> CompiledRoot
compiledRoot selected handles sources = do
  v <- either (Left . ProjectionError [] . T.pack) Right selected
  pure (DescribedRoot v sources [],handles)

snapshot :: Vocabulary -> [CheckedHandle] -> Value -> Either String Root
snapshot v handles raw = either (Left . T.unpack) Right (parseSnapshot raw >>= openRoot v handles)

executeQuery :: Vocabulary -> [CheckedHandle] -> Codec args -> Codec result -> (args -> Query result)
  -> Value -> Value -> Either String Value
executeQuery v handles input output selected raw arguments = do
  root <- snapshot v handles raw
  args <- decodeWith input arguments
  (answer,trace) <- either (Left . T.unpack) Right (runLocally root (selected args))
  pure (record [("result",encodeWith output answer),("trace",toJSON (map accessValue trace))])

validateRoot :: Vocabulary -> [CheckedHandle] -> (Root -> ValidationReport) -> Value -> Either String Value
validateRoot v handles validate raw = snapshot v handles raw >>= encodeReportValue . validate

-- Force each encoded value before advancing so even a lazy constructor
-- failure retains its subject. Emit a single reply only after all succeed.
executeProjection :: Codec a -> EntityProjection a -> Root -> [T.Text] -> IO Value
executeProjection output selected root keys = do
  rows <- traverse row keys
  pure (record [("result",toJSON (map fst rows)),("trace",toJSON (concatMap snd rows))])
  where
    row key = flip catch (failed key) $ do
      entity <- either (fail . T.unpack) pure (K.entityId key)
      (answer,trace) <- either (fail . T.unpack) pure (runLocally root (projectSelected selected entity))
      value <- either (fail . ("Missing declared input: " ++) . show) pure answer
      evaluate (force ((key,encodeWith output value), map accessValue trace))
    failed key exception = case fromException exception :: Maybe SomeAsyncException of
      Just _ -> throwIO exception
      Nothing -> fail (T.unpack key ++ ": " ++ displayException (exception :: SomeException))
