module Kyyn.Domain.SourceProposal (SourceStep(..), sourceSteps, coversSource, requiredStructure, stepStructure) where

import Control.Monad (foldM, guard)
import Data.List (nub)
import Kyyn.Domain.AssertionProposal (AssertionEffects(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.EvolutionScope
import Kyyn.Domain.Mandate (ReadDecision(..))
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.StoredSnapshot
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Evolution (Subject(..))
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId)
import Kyyn.Types.Mandate (Structure(..), Purpose(..))

-- No recipe state, arbitrary notes or evidence crosses the review boundary.
data SourceStep = SourceStep AssertionEffects [Claim] [RecipeId] deriving (Eq, Show)

-- Reconstruct each intermediate snapshot from canonical differences. Checking
-- just the endpoints would miss a write reversed by a later step.
sourceSteps :: StoredSnapshot -> StoredSnapshot -> EvolutionReport -> Maybe [SourceStep]
sourceSteps initial target (EvolutionReport _ steps scope@(ScopeReport claims _) _) = do
  guard (null (scopeProblems scope) && length steps == length claims)
  let (reviewed,_) = reviewScope scope
      observed = [map effectClaim effects | (effects,_) <- reviewed]
  (final,review) <- foldM advance (initial,[]) (zip steps observed)
  guard (null (snapshotChanges final target))
  pure (reverse review)
  where
    StoredSnapshot _ originalRecipes = initial
    advance (before@(StoredSnapshot rows recipes),acc) (SnapshotStep _ _ changes,ds) = do
      let old = [x | KnowledgeChange (Withdrawn x) <- changes]
          new = [x | KnowledgeChange (Asserted x) <- changes]
          edits = [(key,a,b) | SnapshotRecipeChange key a b <- changes]
          keys = [key | (key,_,_) <- edits]
          changed = [NamedRecipe key item | (key,_,Just item) <- edits]
          retained = [item | item@(NamedRecipe key _) <- recipes, key `notElem` keys]
      remaining <- either (const Nothing) Just (foldM (flip K.withdraw) rows old)
      let after = StoredSnapshot (foldr (K.assert K.Many) remaining new) (changed ++ retained)
      -- Compare each recreation with the accepted state too. A temporary
      -- removal must not allow replacing that state in the next step.
      guard (keys == nub keys && all definitionEdit edits && all preservesOriginal edits)
      guard (snapshotChanges before after == changes)
      pure (after, SourceStep (AssertionEffects [] (K.Changes old new)) ds keys : acc)
    preservesOriginal (key,_,Just (RecordedRecipe _ value)) =
      and [value == original | NamedRecipe ident (RecordedRecipe _ original) <- originalRecipes, key == ident]
    preservesOriginal _ = True
    -- Recipes grants definition changes. Existing state has no independent
    -- write grant, even when accompanied by a change of definition.
    definitionEdit (_,Just (RecordedRecipe a x),Just (RecordedRecipe b y)) = a /= b && x == y
    definitionEdit _ = True

-- Every ad hoc workspace carries executable change code. This check also
-- applies when the target tree is identical to the accepted tree.
coversSource :: Purpose -> ReadDecision -> [Structure] -> Bool
coversSource purpose (ReadDecision _ grants manage create accept) required =
  Source `elem` grants && case purpose of
    Review -> True
    Submit -> create && authorised
    Accept -> accept && authorised
  where
    authorised = manage && all (`elem` grants) required

stepStructure :: [SourceStep] -> [Structure]
stepStructure steps = requiredStructure (concat [ds | SourceStep _ ds _ <- steps])
  ++ [Recipes | any (\(SourceStep _ _ recipes) -> not (null recipes)) steps]

requiredStructure :: [Claim] -> [Structure]
requiredStructure = nub . map (permission . subjectOf)
  where
    permission subject = case subject of
      Query _ -> Queries
      Tool _ -> Tools
      View _ -> Views
      Page _ -> Views
      Output _ -> Outputs
      AttributeBinding _ -> Attributes
      MetadataBinding -> Attributes
      ProjectionBinding _ -> Projections
      ValidatorBinding -> Validators
      ModelConfiguration -> Configuration
      PluginConfiguration _ -> Configuration
      PluginPackage _ -> Plugins
      Manifesto -> Source
      MandateBinding -> Source
      DefinitionSource -> Source
      Module _ -> Source
      Example _ -> Source
      BuildDefinition -> Source
      DependencyLock -> Source
      SupportingFile _ -> Source
