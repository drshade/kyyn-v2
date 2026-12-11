{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.WorkspaceSnapshotCodec (WorkspaceSnapshotCodec(..), readWorkspaceSnapshot, encodeWorkspaceSnapshot) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.Workspace (WorkspaceSnapshot)

data WorkspaceSnapshotCodec :: Effect where
  ReadWorkspaceSnapshot :: FileTree -> WorkspaceSnapshotCodec m (Either [Diagnostic] WorkspaceSnapshot)
  EncodeWorkspaceSnapshot :: WorkspaceSnapshot -> WorkspaceSnapshotCodec m (Either [Diagnostic] FileTree)

type instance DispatchOf WorkspaceSnapshotCodec = Dynamic

readWorkspaceSnapshot :: WorkspaceSnapshotCodec :> es => FileTree -> Eff es (Either [Diagnostic] WorkspaceSnapshot)
readWorkspaceSnapshot = send . ReadWorkspaceSnapshot

encodeWorkspaceSnapshot :: WorkspaceSnapshotCodec :> es => WorkspaceSnapshot -> Eff es (Either [Diagnostic] FileTree)
encodeWorkspaceSnapshot = send . EncodeWorkspaceSnapshot
