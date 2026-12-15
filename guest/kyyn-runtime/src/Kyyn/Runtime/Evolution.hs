{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Runtime.Evolution (rejectionValue) where
import Kyyn.Types.Evolution (EvolutionFailure(..))
import Kyyn.Types.Diagnostic (ValidationReport(..))
import Data.Aeson (Value)
import Kyyn.Runtime.Json (tagged)
import Kyyn.Runtime.Validation (encodeReportValue)

rejectionValue :: EvolutionFailure -> Either String Value
rejectionValue (EvolutionFailure diagnostics) = tagged "Rejected" . Just <$> encodeReportValue (ValidationReport diagnostics)
