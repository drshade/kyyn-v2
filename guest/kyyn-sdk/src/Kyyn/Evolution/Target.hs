{-# LANGUAGE OverloadedStrings #-}
-- | The pure preparation-to-target boundary. Bindings are compiler-generated;
-- observations keep source claims alongside the edit that motivated them.
module Kyyn.Evolution.Target
  ( TargetEdits(..), checkIds, recipeContext, step, edit, declare ) where

import Control.Monad (unless)
import Data.List (nub)
import Data.Text (Text)
import GHC.Stack (HasCallStack, withFrozenCallStack)
import Kyyn.Edit (Edit, refuse)
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..), parseRecipeId)
import Kyyn.Types.Evolution (EvolutionFailure(..), Rationale, Declaration)
import Kyyn.Types.Diagnostic (Diagnostic(..))
import qualified Kyyn.Recipe.Internal as Typed
import Kyyn.Evolution.Stored
newtype TargetEdits root = TargetEdits [(Rationale, [Declaration Text], Edit (Typed.KnowledgeBase root) ())]
instance Semigroup (TargetEdits root) where
  TargetEdits left <> TargetEdits right = TargetEdits (left ++ right)
instance Monoid (TargetEdits root) where
  mempty = TargetEdits []

-- | Record a typed edit and the source changes it depends on as one step.
step :: HasCallStack => Rationale -> [Declaration Text] -> Edit (Typed.KnowledgeBase root) () -> TargetEdits root
step rationale claims action = TargetEdits [(rationale,claims,checked)]
  where
    checked = case withFrozenCallStack (checkDeclarationPaths claims) of
      Left (EvolutionFailure diagnostics) -> refuse diagnostics
      Right () -> action

-- | Record a source-only step with a nonempty declaration list.
declare :: HasCallStack => Rationale -> [Declaration Text] -> TargetEdits root
declare why [] = step why [] (refuse [withFrozenCallStack (declarationError "declare requires at least one declaration")])
declare why claims = withFrozenCallStack (step why claims (pure ()))

edit :: Rationale -> Edit (Typed.KnowledgeBase root) () -> TargetEdits root
edit why = step why []

unique :: Eq a => [a] -> Bool
unique values = length values == length (nub values)

checkIds :: [NamedRecipe a] -> Either EvolutionFailure ()
checkIds values = do
  let ids = [identity | NamedRecipe identity _ <- values]
  unless (unique ids) (failure "Duplicate identities")
  mapM_ (\(RecipeId name) -> either failure (const (Right ())) (parseRecipeId name)) ids

recipeContext :: RecipeId -> Either EvolutionFailure a -> Either EvolutionFailure a
recipeContext (RecipeId name) = either (\(EvolutionFailure diagnostics) -> Left (EvolutionFailure
  [Diagnostic level diagnosticCode ("Recipe " <> name <> ": " <> diagnosticMessage <>
    ". If the stored state cannot decode under the current type, use migrateRecipe or retireRecipe.") diagnosticLocation
  | Diagnostic level diagnosticCode diagnosticMessage diagnosticLocation <- diagnostics])) Right
