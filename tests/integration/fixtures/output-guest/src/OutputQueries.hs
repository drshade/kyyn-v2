module OutputQueries (Arguments, Result, count, metadata) where

import Kyyn.Schema (SchemaMetadata(..))
import Kyyn.Root

type Arguments = ()
type Result = Integer

metadata :: SchemaMetadata
metadata = SchemaMetadata [] []

count :: Arguments -> Query Result
count () = toInteger . length <$> entities items
