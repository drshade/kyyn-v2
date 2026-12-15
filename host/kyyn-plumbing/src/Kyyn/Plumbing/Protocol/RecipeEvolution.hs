module Kyyn.Plumbing.Protocol.RecipeEvolution (identityRecipeEvolutionSource) where
import Data.ByteString (ByteString)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text

identityRecipeEvolutionSource :: ByteString
identityRecipeEvolutionSource = Text.encodeUtf8 . Text.pack $ unlines
  [
   "module Evolution where", "import Kyyn.Workspace.Evolution",
   "import qualified Kyyn.Workspace.Target as Target",
   "",
   "evolution :: RecipeEvolution Root RecipeState", "evolution = identityEvolution"]
