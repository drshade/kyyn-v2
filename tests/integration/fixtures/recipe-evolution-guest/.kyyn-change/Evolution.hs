module Evolution where
import Kyyn.Workspace.Evolution
import qualified Kyyn.Workspace.Target as Target
import qualified Schema
import qualified Flows
import Kyyn.Schema (entityId)
evolution :: RecipeEvolution Root RecipeState
evolution = recipeEdit (Rationale "Assert an item and preserve private state" []) $ do
  putRecipeState (Flows.State 5 True)
  editAssertions (Target.assert (either (error . show) id (entityId "new")) Target.items (Schema.Item 9 "new"))
