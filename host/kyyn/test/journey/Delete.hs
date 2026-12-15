{-# LANGUAGE OverloadedStrings #-}
module Evolution where

import Kyyn.Workspace.Evolution
import Kyyn.Schema
import qualified Kyyn.Workspace.Target as Target

evolution :: Evolution Target.Root
evolution = prepare (pure ()) $
  step (Rationale "Retire the completed report and its example." [])
    [Modify DefinitionSource, Remove (Example "report-done")]
    (zoom assertions (Target.withdrawOne (either (error . show) id (entityId "todo-001")) Target.todo))
