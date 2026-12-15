{-# LANGUAGE OverloadedStrings #-}
module KnowledgeBaseTests (main) where

import Kyyn.Evolution
import Kyyn.Types.StoredShape (StoredShape(..))
import qualified Kyyn.Edit.Internal as Internal
import Kyyn.Recipe.Internal (KnowledgeBase(..), RecipeType(..), StoredRecipe(..), storeRecipe)
import Kyyn.Types.KnowledgeBase (NamedRecipe(..))
import Kyyn.Types.Diagnostic (errorDiagnostic)
import Data.Aeson (Value(..))
import qualified Agentic.Value as Agentic
import Kyyn.Contract.Wire (checkedToWire, fromWire)
import Data.Either (isLeft)
import qualified Data.Text as Text

main :: IO ()
main = do
  assert "model bridge rejects duplicate fields before Aeson conversion"
    (isLeft (checkedToWire (Agentic.Object [("a",Agentic.Bool True),("a",Agentic.Bool False)])))
  assert "model bridge rejects nonfinite numbers"
    (isLeft (checkedToWire (Agentic.Number (0/0))) && isLeft (checkedToWire (Agentic.Number (1/0))))
  assert "model bridge retains arbitrary integer precision"
    (fmap fromWire (checkedToWire (Agentic.Integer (10 ^ (100 :: Int) + 1))) ==
      Right (Agentic.Integer (10 ^ (100 :: Int) + 1)))

  let ident = RecipeId "syncTodos"
      definition = openRecipe unitRecipeType "Review relevant evidence"
      changedDefinition = openRecipe unitRecipeType "Explain each change"
      task = NamedRecipe ident (storeRecipe definition ())
      initial = KnowledgeBase (7 :: Integer) []
      withTask = KnowledgeBase 7 [task]
      edited = KnowledgeBase 8 [NamedRecipe ident (storeRecipe changedDefinition ())]
      appendTask = createRecipe ident definition ()
      updateTask = do
        updateRecipe unitRecipeType ident changedDefinition Right
        modifying assertions (+ 1)
  assert "append recipe preserves domain assertions" (execute appendTask initial == Right withTask)
  assert "recipe/domain edits share one state action" (execute updateTask withTask == Right edited)
  assert "remove recipe preserves domain assertions" (execute (removeRecipe ident) withTask == Right initial)
  assert "duplicate recipe ID refuses" (isFailure (execute appendTask withTask))
  assert "missing recipe refuses" (isFailure (execute (removeRecipe ident) initial))
  assert "updating missing recipe refuses" (isFailure (execute updateTask initial))
  assert "ambiguous recipe refuses" (isFailure
    (execute updateTask (KnowledgeBase (7 :: Integer) [task,task])))
  assert "type-changing assertions lens preserves recipes"
    (set assertions ("seven" :: String) withTask == KnowledgeBase "seven" [task])
  assert "onAssertions preserves recipes during schema change"
    (onAssertions (Right . show) withTask == Right (KnowledgeBase "7" [task]))
  let failure = EvolutionFailure [errorDiagnostic "test.refused" "No change"]
  assert "onAssertions preserves failure" (onAssertions (\_ -> Left failure) withTask ==
    (Left failure :: Either EvolutionFailure (KnowledgeBase String)))
  assert "refusal discards recipe and domain changes" (execute
    (do appendTask; modifying assertions (+ 1); refuse [errorDiagnostic "test.refused" "No change"])
    initial == Left failure)
  let second = RecipeId "otherTask"
      boolDefinition = openRecipe boolType "Remember a flag"
      stringDefinition = openRecipe stringType "Remember a note"
      firstValue = NamedRecipe ident (storeRecipe boolDefinition False)
      secondValue = NamedRecipe second (storeRecipe boolDefinition True)
      both = KnowledgeBase (7 :: Integer) [firstValue, secondValue]
  assert "different recipes sharing one type have separate values" (execute
    (updateRecipe boolType ident boolDefinition (Right . not)) both ==
    Right (KnowledgeBase 7 [NamedRecipe ident (storeRecipe boolDefinition True),secondValue]))
  assert "state type migration preserves other recipes" (execute
    (updateRecipe boolType ident stringDefinition (Right . show)) both ==
    Right (KnowledgeBase 7 [NamedRecipe ident (storeRecipe stringDefinition "False"),secondValue]))
  assert "unit state can migrate to an authored state" (execute
    (updateRecipe unitRecipeType ident boolDefinition (\() -> Right True)) withTask ==
    Right (KnowledgeBase 7 [NamedRecipe ident (storeRecipe boolDefinition True)]))
  assert "an alias name with the same contract can decode selected state" (execute
    (updateRecipe (renamedType boolType) ident boolDefinition Right) both == Right both)
  assert "current decoder rejects invalid state" (isFailure (execute
    (updateRecipe (changedContract boolType) ident boolDefinition Right) both))
  assert "failed migration returns no partial root" (execute
    (do modifying assertions (+ 1); updateRecipe boolType ident stringDefinition (const (Left failure))) both == Left failure)
  assert "remove and recreate require the new initial value" (execute
    (do removeRecipe ident; createRecipe ident stringDefinition "Fresh") both ==
    Right (KnowledgeBase 7 [secondValue,NamedRecipe ident (storeRecipe stringDefinition "Fresh")]))
  let malformed = case secondValue of
        NamedRecipe name (StoredRecipe selectedDefinition _) ->
          NamedRecipe name (StoredRecipe selectedDefinition (Array mempty))
      withMalformed = KnowledgeBase (7 :: Integer) [firstValue, malformed]
  assert "editing a recipe does not decode another recipe's state" (execute
    (updateRecipe boolType ident boolDefinition Right) withMalformed == Right withMalformed)
  assert "selected malformed state returns a diagnostic" (isFailure (execute
    (updateRecipe boolType second boolDefinition Right) withMalformed))
  putStrLn "Typed recipe creation, migration, isolation, removal and atomic refusal passed."

boolType :: RecipeType Bool
boolType = RecipeType "Flags.State" StoredBool Bool decode
  where
    decode (Bool value) = Right value
    decode _ = Left "Expected Bool"

stringType :: RecipeType String
stringType = RecipeType "Notes.State" StoredText (String . Text.pack) decode
  where
    decode (String value) = Right (Text.unpack value)
    decode _ = Left "Expected String"

renamedType :: RecipeType state -> RecipeType state
renamedType (RecipeType _ shape encode decode) = RecipeType "Other.State" shape encode decode

changedContract :: RecipeType state -> RecipeType state
changedContract (RecipeType name shape encode _) = RecipeType name shape encode
  (\_ -> Left "The current decoder rejects this state")

execute :: Edit a r -> a -> Either EvolutionFailure a
execute = Internal.execStateT

isFailure :: Either a b -> Bool
isFailure (Left _) = True
isFailure (Right _) = False

assert :: String -> Bool -> IO ()
assert _ True = pure ()
assert label False = fail label
