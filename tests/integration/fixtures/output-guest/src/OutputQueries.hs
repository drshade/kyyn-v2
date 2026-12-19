module OutputQueries (Arguments, Result, count, metadata) where

import Kyyn.Schema (SchemaMetadata(..))
import Kyyn.Mandate (Caller)
import Kyyn.Root

type Arguments = ()
type Result = Integer

metadata :: SchemaMetadata
metadata = SchemaMetadata [] []

count :: Caller -> Arguments -> Query Result
count _ () = toInteger . length <$> entities items
