{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Runtime.AssertionQuery
  ( module Kyyn.AssertionQuery, CompiledRoot, compiledRoot, snapshot, executeQuery, validateRoot ) where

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
