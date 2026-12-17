{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.RootPublication
  ( RootPublication(..), acceptEvolution, previewAcceptance ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Publication (AcceptanceMode(..))
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (Candidate)
import Kyyn.Domain.Git (LocalBranch, CommitMetadata)
import Kyyn.Domain.Publication (AcceptanceResult, CommitPath)
import Kyyn.Domain.Root (Root)
import Kyyn.Porcelain.Validated (Validated)

data RootPublication :: Effect where
  AcceptEvolution :: AcceptanceMode -> LocalBranch -> CommitMetadata -> Candidate (Validated Root)
    -> RootPublication m AcceptanceResult
  PreviewAcceptance :: Candidate Root -> RootPublication m (Either [Diagnostic] [CommitPath])

type instance DispatchOf RootPublication = Dynamic

acceptEvolution :: RootPublication :> es => LocalBranch -> CommitMetadata -> Candidate (Validated Root)
  -> Eff es AcceptanceResult
acceptEvolution branch metadata = send . AcceptEvolution (Ungoverned Nothing) branch metadata

-- The paths accepting this candidate would commit relative to its Before revision.
-- It reads Git and the workspace; it does not check readiness, head or validation.
previewAcceptance :: RootPublication :> es => Candidate Root -> Eff es (Either [Diagnostic] [CommitPath])
previewAcceptance = send . PreviewAcceptance
