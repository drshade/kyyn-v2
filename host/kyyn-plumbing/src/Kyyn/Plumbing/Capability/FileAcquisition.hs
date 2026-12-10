{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Plumbing.Capability.FileAcquisition
  ( FileAcquisition(..), CapturedText(..), EvidenceFingerprint(..), listSourceFiles, readSourceText ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Path (DirectoryScope, SourcePath)
import Kyyn.Types.Plugin (CapturedText(..))
import Kyyn.Types.Evidence (EvidenceFingerprint(..))

data FileAcquisition :: Effect where
  ListSourceFiles :: DirectoryScope -> Bool -> FileAcquisition m (Either String [SourcePath])
  ReadSourceText :: DirectoryScope -> SourcePath -> FileAcquisition m (Either String CapturedText)

type instance DispatchOf FileAcquisition = Dynamic

listSourceFiles :: FileAcquisition :> es => DirectoryScope -> Bool -> Eff es (Either String [SourcePath])
listSourceFiles scope = send . ListSourceFiles scope

readSourceText :: FileAcquisition :> es => DirectoryScope -> SourcePath -> Eff es (Either String CapturedText)
readSourceText scope = send . ReadSourceText scope
