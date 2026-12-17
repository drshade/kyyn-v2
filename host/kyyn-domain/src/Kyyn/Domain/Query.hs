{-# LANGUAGE DuplicateRecordFields #-}
module Kyyn.Domain.Query (QueryDefinition(..), QueryDescriptor(..), QueryResult(..), ProjectionReport(..)) where

import Data.List.NonEmpty (NonEmpty)
import Numeric.Natural (Natural)
import Kyyn.Types.Projection (Missing)
import Kyyn.Types.Assertion (EntityId)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Contract (CheckedContract)
import Kyyn.Domain.Value (CheckedValue)
import Kyyn.Types.Assertion.Snapshot (ReadAccess)

data QueryDefinition = QueryDefinition
  { name :: String, description :: String, implementation :: String
  , inputType :: String, inputMetadata :: String
  , resultType :: String, resultMetadata :: String
  } deriving (Eq, Show)

data QueryDescriptor = QueryDescriptor
  { name :: String, description :: String
  , inputContract :: CheckedContract, resultContract :: CheckedContract
  } deriving (Eq, Show)

data QueryResult = QueryResult CheckedValue [ReadAccess] deriving (Eq, Show)

data ProjectionReport = ProjectionReport
  { results :: Either [Diagnostic] [(EntityId,CheckedValue)]
  , incomplete :: [(EntityId,NonEmpty Missing)]
  , opaqueInputs :: Natural
  } deriving (Eq,Show)
