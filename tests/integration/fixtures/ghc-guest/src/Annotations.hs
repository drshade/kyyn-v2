module Annotations (metadata, emptyMetadata) where

import Kyyn.Schema

metadata :: SchemaMetadata
metadata = SchemaMetadata [] []

emptyMetadata :: SchemaMetadata
emptyMetadata = SchemaMetadata [] []
