{-# LANGUAGE OverloadedStrings #-}
module Evolution where

import Kyyn.Workspace.Evolution
import Kyyn.Schema
import qualified Input.Todo as Input
import qualified TodoSchemaV2 as Target
import qualified Kyyn.Workspace.Target as Attributes

evolution :: Evolution Attributes.Root
evolution = prepare
  (withSources
    [ Remove (Module "TodoSchemaV1"), Add (Module "TodoSchemaV2")
    , Modify (Module "Queries"), Modify (Module "Validate")
    , Remove (AttributeBinding "TodoSchemaV1.todo"), Add (AttributeBinding "TodoSchemaV2.todo"), Modify MetadataBinding, Add (Example "report-done")
    ] $ migrateAttribute (Rationale "Track completion only; unfinished work remains Open." [])
    "todo" Attributes.todo
    (\_ -> traverse (\(Input.Todo title status) -> Right
      (Target.Todo title (case status of Input.Done -> Target.Done; _ -> Target.Open)))))
  (edit (Rationale "The sales report is complete; make its title specific." [])
    (store "todo-001" (Target.Todo "Write sales report λ" Target.Done))
  <> edit (Rationale "Review the completed report before sharing it." [])
    (store "todo-003" (Target.Todo "Review sales report" Target.Open)))
  where
    store key value = zoom assertions (Attributes.assert (either (error . show) id (parseEntityId key)) Attributes.todo value)
