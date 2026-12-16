{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Plumbing.Capability.SchemaInspection
  ( SchemaInspection(..), InspectedVocabulary(..), inspectSchema, SchemaSource, schemaSource, projectionSource, schemaSources ) where

import Data.ByteString (ByteString)
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Guest (InspectedVocabulary(..))
import Kyyn.Domain.Path (RelativePath)
import Kyyn.Plumbing.Capability.GuestCompilation.Types

newtype SchemaSource = SchemaSource GuestSources deriving (Eq, Show)

schemaSource :: [(RelativePath, ByteString)] -> Either String SchemaSource
schemaSource sources = SchemaSource <$> guestSources (DiscoveryEntries RootSchema) sources

projectionSource :: [(RelativePath, ByteString)] -> Either String SchemaSource
projectionSource sources = SchemaSource <$> guestSources (DiscoveryEntries RootProjections) sources

schemaSources :: SchemaSource -> GuestSources
schemaSources (SchemaSource sources) = sources

data SchemaInspection :: Effect where
  InspectSchema :: SchemaSource -> SchemaInspection m (Either [Diagnostic] InspectedVocabulary)

type instance DispatchOf SchemaInspection = Dynamic

inspectSchema :: SchemaInspection :> es => SchemaSource -> Eff es (Either [Diagnostic] InspectedVocabulary)
inspectSchema = send . InspectSchema
