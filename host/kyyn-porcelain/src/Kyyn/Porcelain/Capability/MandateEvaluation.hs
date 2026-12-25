{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation(..), authoriseRead, authoriseAssertions) where

import Data.Text (Text)
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Mandate (LocalCaller, ReadCaller, ReadDecision)
import Kyyn.Types.Assertion (Changes)
import Kyyn.Types.Mandate (Purpose, Structure)
import Kyyn.Domain.Root (Root)
import Kyyn.Porcelain.Validated (Validated)

data MandateEvaluation :: Effect where
  AuthoriseSource :: LocalCaller -> Validated Root -> Purpose -> [Structure]
    -> MandateEvaluation m (Either [Diagnostic] ())
  AuthoriseTools :: ReadCaller -> Validated Root -> [Text] -> MandateEvaluation m (Either [Diagnostic] [Text])
  AuthoriseRead :: ReadCaller -> Validated Root -> MandateEvaluation m (Either [Diagnostic] ReadDecision)

  AuthoriseAssertions :: LocalCaller -> Validated Root -> Purpose -> [Changes]
    -> MandateEvaluation m (Either [Diagnostic] ())

type instance DispatchOf MandateEvaluation = Dynamic

authoriseRead :: MandateEvaluation :> es => ReadCaller -> Validated Root -> Eff es (Either [Diagnostic] ReadDecision)
authoriseRead caller = send . AuthoriseRead caller

-- One necessary check only. The caller must also verify the captured
-- inputs, derive the complete action list and check structural effects.
authoriseAssertions :: MandateEvaluation :> es => LocalCaller -> Validated Root -> Purpose -> [Changes]
  -> Eff es (Either [Diagnostic] ())
authoriseAssertions caller base purpose = send . AuthoriseAssertions caller base purpose
