{-# LANGUAGE OverloadedStrings #-}
module Evolution where

import Kyyn.Workspace.Evolution
import Kyyn.Schema
import qualified TodoSchemaV2 as Schema
import qualified Kyyn.Workspace.Target as AfterCollections

evolution :: Evolution Schema.Root
evolution = prepare (pure ()) $
  step (Rationale "Retire the completed report and its example." [])
    [Modify DefinitionSource, Remove (Example "report-done")]
    (within AfterCollections.todos $ remove (FactId "todo-001"))
