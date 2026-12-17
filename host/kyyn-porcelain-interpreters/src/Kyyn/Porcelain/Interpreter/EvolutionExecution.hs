{-# LANGUAGE LambdaCase, GADTs, OverloadedStrings, OverloadedRecordDot #-}
module Kyyn.Porcelain.Interpreter.EvolutionExecution (runEvolutionExecution) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Kyyn.Porcelain.Interpreter.EvolutionScope (checkScope)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Evolution
import qualified Kyyn.Domain.StoredSnapshot as Stored
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Porcelain.Protocol.StoredEvolution (executeStoredEvolution)
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.Guest (InspectedSchema(..), InspectedVocabulary(..), checkedEntries)
import qualified Kyyn.Types.Guest as G
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..), Lifetime(..), FlowEntryRef(..))
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.FileTree (files)
import Kyyn.Domain.Root (Root(..))
import qualified Kyyn.Domain.Recipe as Value
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), WorkspaceManifest(..), EvolutionKind(..))
import Kyyn.Plumbing.Capability.Failure (Failure)
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling)
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation, compileGuest, EvolutionSelection(..), RecipeReference(..))
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection, describeGuest)
import Kyyn.Plumbing.Protocol.EvolutionSources (captureEvolutionSources)
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution)
import Kyyn.Plumbing.Protocol.AssertionProposal (lowerProposal)
import Kyyn.Porcelain.Capability.EvolutionExecution (EvolutionExecution(..))
import Kyyn.Porcelain.Capability.RootStore (RootStore, checkRecipeValue, loadRootValueForChecking)

runEvolutionExecution
  :: (RootStore :> es, GuestInspection :> es, GuestCompilation :> es,
      GuestExecution :> es, Failure :> es, DhallHandling :> es)
  => Eff (EvolutionExecution : es) a -> Eff es a
runEvolutionExecution = interpret $ \_ -> \case
  EvaluateEvolution captured@(CapturedEvolution
      (EvolutionContext _ _ _ (WorkspaceSnapshot (WorkspaceManifest _ _ _ _ explanation _ kind) target change _))
      stored@(Stored.StoredSnapshot _ recipes) accepted) -> runExceptT $ do
    let reference (Stored.RecordedRecipe definition _) = case definition of
          Value.OpenRecipe _ _ name -> OpenState (Text.pack name)
          Value.ClosedRecipe lifetime (FlowEntryRef name) -> case lifetime of Ordinary -> ClosedFlow name; Interactive _ -> InteractiveFlow name
        references = [reference recipe | NamedRecipe _ recipe <- recipes]
    selected <- case kind of
      AssertionOnly _ -> reject "proposal.source" "Use evolution propose to submit assertion data"
      AdHoc -> pure Nothing
      RecipeBased identity@(RecipeId name) -> case [(reference recipe,state) | NamedRecipe (RecipeId actual) recipe@(Stored.RecordedRecipe _ state) <- recipes, name == actual] of
        [value] -> pure (Just (identity,value))
        _ -> reject "recipe.unknown" "The selected recipe must exist in the stored snapshot"
    let selection modules = EvolutionSelection references (fmap (fst . snd) selected) modules
    lowered <- case selected of
      Nothing -> pure change
      Just _ | not (any ((== "proposal.dhall") . relativeName . fst) (files change)) -> pure change
      Just (_,(_,Stored.RecordedValue _ state)) -> do
        source <- checked "evolution.capture" (captureEvolutionSources (selection (Just [])) target change)
        compiled <- proposed (compileGuest source)
        described <- proposed (describeGuest compiled)
        schema <- case [contract | G.RootEntry "$evolution.target" (InspectedVocabulary contract _ _) <- checkedEntries described] of
          [contract] -> pure contract
          _ -> reject "evolution.description" "Missing target root description"
        stateContract <- case [contract | G.ContractEntry "$evolution.state" (InspectedSchema contract _) <- checkedEntries described] of
          [contract] -> pure contract
          _ -> reject "evolution.description" "Missing selected recipe state description"
        previous <- proposed (checkRecipeValue stateContract state)
        proposed (lowerProposal schema (Just (stateContract,previous)) change)
    source <- checked "evolution.capture" (captureEvolutionSources (selection Nothing) target lowered)
    compiled <- ExceptT (either (Left . CompilationRejected) Right <$> compileGuest source)
    described <- proposed (describeGuest compiled)
    (root@(Root schema _ _ states),steps,claims) <- proposed
      (executeStoredEvolution compiled described target (Rationale (Text.pack explanation) []) (fst <$> selected) stored)
    value <- proposed (loadRootValueForChecking root)
    (scope,plugins,deltas) <- proposed (checkScope accepted target claims)
    pure (EvaluatedEvolution captured (After schema) (Value.KnowledgeBase value states) (EvolutionReport plugins steps scope deltas))

proposed :: Eff es (Either [Diagnostic] a) -> ExceptT PreviewRejection (Eff es) a
proposed = ExceptT . fmap (either (Left . ProposedCodeRejected) Right)

checked :: String -> Either String a -> ExceptT PreviewRejection (Eff es) a
checked code = either (reject code) pure

reject :: String -> String -> ExceptT PreviewRejection (Eff es) a
reject code = throwE . ProposedCodeRejected . pure . errorDiagnostic code
