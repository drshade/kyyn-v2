{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad (unless)
import Data.Aeson (object, (.=))
import Kyyn.Domain.DataType
import Kyyn.Domain.StoredSnapshot
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.Recipe (RecipeDefinition(..))
import Kyyn.Types.KnowledgeBase (Lifetime(..))
import Kyyn.Types.Fact
import Kyyn.Types.Evolution
import qualified Kyyn.Types.Assertion as K

main :: IO ()
main = do
  let reason = Rationale "Rename" []
  old@(K.Assertion e a _) <- right (K.parseRow "[\"a\",\"name\",\"Lee\"]")
  new <- right (K.parseRow "[\"b\",\"name\",\"Lee\"]")
  before <- right (K.knowledge [old])
  after <- right (K.knowledge [new])
  let changes = assertionChanges before after
      steps = [SnapshotStep TargetProjection reason [],SnapshotStep Authored reason changes]
  assert "identity remap" (changes == [KnowledgeChange (Withdrawn old),KnowledgeChange (Asserted new)])
  assert "history keeps positions" (changesFor e a steps == [(2,reason,[Withdrawn old])])
  assert "equal snapshots" (null (assertionChanges before before))
  let empty = object ["tag" .= ("None" :: String)]
      recipe key shape = Fact (FactId key) (RecordedRecipe (OpenRecipe Ordinary "Review" "State")
        (RecordedValue (Optional (Scalar shape)) empty))
      one = recipe "one" TextScalar
      two = recipe "two" BoolScalar
  assert "recipe order" (null (recipeChanges [one,two] [two,one]))
  assert "equal values with different types" (case recipeChanges [one] [recipe "one" BoolScalar] of
    [SnapshotRecipeChange (FactId "one") (Just _) (Just _)] -> True
    _ -> False)

assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
