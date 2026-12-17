{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation(..), authoriseRead) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Mandate (LocalCaller, ReadDecision)
import Kyyn.Domain.Root (Root)
import Kyyn.Porcelain.Validated (Validated)

data MandateEvaluation :: Effect where
  AuthoriseRead :: LocalCaller -> Validated Root -> MandateEvaluation m (Either [Diagnostic] ReadDecision)

type instance DispatchOf MandateEvaluation = Dynamic

authoriseRead :: MandateEvaluation :> es => LocalCaller -> Validated Root -> Eff es (Either [Diagnostic] ReadDecision)
authoriseRead caller = send . AuthoriseRead caller
