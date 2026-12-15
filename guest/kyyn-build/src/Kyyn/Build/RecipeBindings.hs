{-# LANGUAGE OverloadedStrings, OverloadedRecordDot #-}
module Kyyn.Build.RecipeBindings (writeRecipeBindings, writeRecipeEvolutionBindings) where

import Control.Monad (when)
import Data.List (nub)
import qualified Data.Text as Text
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Kyyn.Build.Manifest

-- The same-schema facade exposes the compiler-resolved state, including private
-- flow state aliases. Runtime codecs come from its ordinary Contract instance.
writeRecipeEvolutionBindings :: FilePath -> Reference -> String -> [String] -> IO ()
writeRecipeEvolutionBindings generated root state imports = do
  let selected = Text.unpack (referenceName root)
      path = generated </> "Kyyn/Workspace/Evolution.hs"
  writeFile path (unlines
    ([
      "module Kyyn.Workspace.Evolution (module Kyyn.Recipe, module Kyyn.Edit, Rationale(..), EvidenceRef(..), identityEvolution, Root, RecipeState, recipeEdit) where",
      "import Data.Text (Text)", "import Kyyn.Recipe hiding (recipeEdit)", "import qualified Kyyn.Recipe as Recipe", "import Kyyn.Edit", "import Kyyn.Evolution (Rationale(..), EvidenceRef(..))",
      "import Kyyn.Types.SchemaMetadata", "import qualified Kyyn.Runtime.Bindings as Bindings"] ++
     ["import qualified " ++ name | name <- nub (Text.unpack (referenceModule root) : imports)] ++
     ["type Root = " ++ selected, "type RecipeState = " ++ state,
      "recipeEdit :: Rationale -> RecipeEdit Root RecipeState () -> RecipeEvolution Root RecipeState",
      "recipeEdit = Recipe.recipeEdit",
      "identityEvolution :: RecipeEvolution Root RecipeState", "identityEvolution = mempty"]))
  writeFile (generated </> "KyynRecipeStateCodec.hs") (unlines
    ["module KyynRecipeStateCodec (rootCodec) where",
     "import Kyyn.Workspace.Evolution (RecipeState)","import qualified Kyyn.Runtime.Bindings as Bindings",
     "import Kyyn.Runtime.Json (Codec)", "rootCodec :: Codec RecipeState",
     "rootCodec = either (error . show) id (Bindings.contractCodec @RecipeState)"])

writeRecipeBindings :: FilePath -> [FilePath] -> IO ()
writeRecipeBindings generated roots = do
  let relative = "Kyyn/Workspace/Evolution"
  occupied <- or <$> traverse doesFileExist [source </> relative ++ ext | source <- roots, ext <- [".hs",".lhs"]]
  when occupied (fail ("Authored source collides with generated module " ++ relative))
  writeFile (generated </> relative ++ ".hs") (unlines
    ["module Kyyn.Workspace.Evolution (module Kyyn.Evolution, module Preparation, Evolution, TargetEdits, prepare, prepareWith, withSources, step, edit, declare, identityEvolution) where",
     "import Kyyn.Evolution hiding (Evolution, TargetEdits, prepare, withSources, step, edit, declare, identityEvolution, Preparation)",
     "import GHC.Stack (HasCallStack, withFrozenCallStack)",
     "import Data.Text (Text)",
     "import KyynQueryBindings (Root)",
     "import Kyyn.Runtime.AssertionEvolution as Preparation (Preparation, readAttributeValues, migrateAttribute, removeAttribute)",
     "import Kyyn.Runtime.AssertionEvolution (Evolution, prepareWith)",
     "import qualified Kyyn.Runtime.AssertionEvolution as Assertions",
     "import Kyyn.Evolution (TargetEdits)",
     "import qualified Kyyn.Evolution as TargetEvolution",
     "-- | Prepare stored data and then apply recorded target edits.",
     "prepare :: Preparation Root () -> TargetEdits Root -> Evolution Root",
     "prepare = Assertions.prepare",
     "-- | Attach source declarations to one preparation mutation.",
     "withSources :: HasCallStack => [Declaration Text] -> Preparation Root a -> Preparation Root a",
     "withSources ds action = withFrozenCallStack (TargetEvolution.withSources ds action)",
     "-- | Record one rationale for source changes and a typed edit.",
     "step :: HasCallStack => Rationale -> [Declaration Text] -> Edit (KnowledgeBase Root) () -> TargetEdits Root",
     "step why ds action = withFrozenCallStack (TargetEvolution.step why ds action)",
     "-- | Declare source changes without changing data.",
     "declare :: HasCallStack => Rationale -> [Declaration Text] -> TargetEdits Root",
     "declare why ds = withFrozenCallStack (TargetEvolution.declare why ds)",
     "-- | Change the target KB in one recorded step.",
     "edit :: Rationale -> Edit (KnowledgeBase Root) () -> TargetEdits Root",
     "edit = TargetEvolution.edit",
     "identityEvolution :: Evolution Root",
     "identityEvolution = Assertions.identityEvolution"])
