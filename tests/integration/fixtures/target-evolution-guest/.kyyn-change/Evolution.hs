module Evolution where
import Kyyn.Interactive (createInteractiveRecipe, withChildren, child)
import qualified Kyyn.Workspace.Target.InteractiveFlows.Flows as Interactive
import Kyyn.Workspace.Evolution
import qualified Kyyn.Workspace.Target as Target
import qualified Kyyn.Workspace.Target.RecipeFlows.Flows as Recipes
import qualified Input.Previous as Input
import qualified Schema
import qualified Flows

evolution :: Evolution Target.Root
evolution = prepare (do
  withSources [Modify (Module "Schema")] $
    migrateAttribute reason "items" Target.items
      (\_ -> traverse (\(Input.Item amount) -> Right (Schema.Item amount "migrated")))
  removeAttribute reason "obsolete-data"
  migrateRecipe reason (RecipeId "weekly") Recipes.review
    (\(Input.State count) -> Right (Flows.State count True))
  retireRecipe reason (RecipeId "obsolete")
  retireRecipe reason (RecipeId "notAFlow")
  retireRecipe reason (RecipeId "noContract"))
    (step reason [Modify (Module "Flows")] (do
      createInteractiveRecipe (RecipeId "conversation") Interactive.conversation
      createInteractiveRecipe (RecipeId "coordinator")
        (withChildren [child (RecipeId "conversation") Interactive.conversation] Interactive.coordinator))
    <> declare reason [Add (Module "Annotations")])
  where reason = Rationale "Target-only migration" []
