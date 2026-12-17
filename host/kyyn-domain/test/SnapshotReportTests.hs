{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad (unless, forM_)
import Kyyn.Domain.AssertionProposal (AssertionEffects(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.EvolutionScope (ScopeReport(..))
import Kyyn.Domain.Mandate (ReadDecision(..))
import Kyyn.Domain.SourceProposal
import Kyyn.Types.Mandate (Structure(..), Purpose(..))
import Data.Aeson (object, (.=))
import Kyyn.Domain.DataType
import Kyyn.Domain.StoredSnapshot
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.Recipe (RecipeDefinition(..))
import Kyyn.Types.KnowledgeBase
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
      recipe key shape = NamedRecipe (RecipeId key) (RecordedRecipe (OpenRecipe Ordinary "Review" "State")
        (RecordedValue (Optional (Scalar shape)) empty))
      one = recipe "one" TextScalar
      two = recipe "two" BoolScalar
  let report observations = EvolutionReport [] observations (ScopeReport (map (const []) observations) []) []
      initial = StoredSnapshot before []
      end = StoredSnapshot after []
      reverseStep = SnapshotStep Authored reason (assertionChanges after before)
      observed = sourceSteps initial initial (report (steps ++ [reverseStep]))
      definition = StoredSnapshot before [one]
      recipeReport x y = report [SnapshotStep Authored reason (snapshotChanges x y)]
      grant flags = ReadDecision before flags True True True
      covers flags claims = coversSource Submit (grant flags) (requiredStructure claims)
  assert "reversed effects retained" (case observed of
    Just [_,SourceStep (AssertionEffects [] (K.Changes [x] [y])) _ _,
            SourceStep (AssertionEffects [] (K.Changes [z] [w])) _ _] -> [x,y,z,w] == [old,new,new,old]
    _ -> False)
  assert "altered endpoint" (sourceSteps initial end (report []) == Nothing)
  assert "unmatched withdrawal" (sourceSteps end end (report steps) == Nothing)
  let mutated = StoredSnapshot before [recipe "one" BoolScalar]
  assert "recipe state is separate" (sourceSteps definition mutated (recipeReport definition mutated) == Nothing)
  let recreate result = report [SnapshotStep Authored reason (snapshotChanges definition initial),
                                SnapshotStep Authored reason (snapshotChanges initial result)]
  assert "removal cannot launder a state change" (sourceSteps definition mutated (recreate mutated) == Nothing)
  assert "unchanged recreation" (sourceSteps definition definition (recreate definition) /= Nothing)
  case sourceSteps initial definition (recipeReport initial definition) of
    Nothing -> fail "recipe creation"
    Just change -> assert "recipe grant" (coversSource Submit (grant [Source,Recipes]) (stepStructure change) &&
      not (coversSource Submit (grant [Source]) (stepStructure change)))
  forM_ [(MetadataBinding,Attributes),(ProjectionBinding "p",Projections),(Query "q",Queries),
         (PluginPackage "p",Plugins),(PluginConfiguration "p",Configuration),(ModelConfiguration,Configuration),
         (Tool "t",Tools),(Output "o",Outputs),(View "v",Views),(ValidatorBinding,Validators)] $ \(subject,flag) ->
    forM_ [Add,Modify,Remove] $ \operation -> do
      let claims = [operation subject,Modify (Module "Shared")]
      assert "requires both flags" (covers [Source,flag] claims && not (covers [Source] claims || covers [flag] claims))
  assert "source needs governance" (not (coversSource Accept (ReadDecision before [Source] False False True) []))
  assert "recipe order" (null (recipeChanges [one,two] [two,one]))
  assert "equal values with different types" (case recipeChanges [one] [recipe "one" BoolScalar] of
    [SnapshotRecipeChange (RecipeId "one") (Just _) (Just _)] -> True
    _ -> False)

assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
