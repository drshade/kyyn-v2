module Kyyn.Porcelain.Operation.Validation (checkRoot, checkPreparedRoot, checkCandidate, checkExample) where

import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Kyyn.Domain.Contract (contractId)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Example (Example(..), ExampleRequirement(..))
import Kyyn.Domain.Evolution (Candidate(..), EvolutionContext(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.EvolutionScope (ScopeReport(..), scopeProblems)
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), WorkspaceManifest(..), EvolutionKind(..))
import Kyyn.Domain.Query (QueryDescriptor(..), QueryResult(..))
import Kyyn.Domain.Root (Root, CheckedValue(..))
import Kyyn.Porcelain.Capability.RootExecution (RootExecution, PreparedRoot, prepareRoot, preparedRoot, preparedQueries, queryRoot, validateRoot)
import Kyyn.Porcelain.Capability.RootStore (RootStore, readExamples)
import Kyyn.Porcelain.Validation.Types (Validated(..))

checkCandidate :: (RootExecution :> es, RootStore :> es)
  => Candidate Root -> Eff es (CheckResult (Candidate (Validated Root)))
checkCandidate (Candidate context report root) = do
  result <- checkRoot root
  -- Check the saved comparison again on acceptance. Keep root diagnostics
  -- and example failures visible alongside every scope problem.
  let EvolutionReport _ _ scope@(ScopeReport claims _) deltas = report
      EvolutionContext _ _ _ (WorkspaceSnapshot (WorkspaceManifest _ _ _ _ _ _ kind) _ _ _) = context
      problems = scopeProblems scope ++ case kind of
        AdHoc -> []
        AssertionOnly _ -> [errorDiagnostic "evolution.assertion-scope" "Assertion proposals preserve all target sources" |
          not (null deltas && all null claims)]
        RecipeBased _ -> [errorDiagnostic "evolution.recipe-scope" "A recipe cannot change target sources" |
          not (null deltas && all null claims)]
  pure $ case result of
    Rejected (ValidationReport ds) -> Rejected (ValidationReport (ds ++ problems))
    Passed checked (ValidationReport ds) ->
      checkReport (Candidate context report checked) (ValidationReport (ds ++ problems))

checkRoot :: (RootExecution :> es, RootStore :> es) => Root -> Eff es (CheckResult (Validated Root))
checkRoot root = do
  code <- prepareRoot root
  case code of
    Left diagnostics -> pure (Rejected (ValidationReport diagnostics))
    Right prepared -> checkPreparedRoot prepared

checkPreparedRoot :: (RootExecution :> es, RootStore :> es) => PreparedRoot -> Eff es (CheckResult (Validated Root))
checkPreparedRoot prepared = do
  let root = preparedRoot prepared
  loaded <- readExamples root (preparedQueries prepared)
  case loaded of
    Left diagnostics -> pure (Rejected (ValidationReport diagnostics))
    Right examples -> do
      semantic <- validateRoot prepared
      case semantic of
        Left diagnostics -> pure (Rejected (ValidationReport diagnostics))
        Right (ValidationReport diagnostics) -> do
          reports <- traverse (checkExample prepared) examples
          let combined = diagnostics ++ concat [ds | ValidationReport ds <- reports]
          pure (checkReport (Validated root) (ValidationReport combined))

checkExample :: RootExecution :> es => PreparedRoot -> Example -> Eff es ValidationReport
checkExample root (Example name descriptor@(QueryDescriptor _ _ input result) caller
    arguments@(CheckedValue inputId _) (CheckedValue expectedId expected) requirement _) =
  if inputId /= contractId input || expectedId /= contractId result
    then pure (ValidationReport [diagnostic Error "example.contract" "Example values belong to different query contracts"])
    else do
      response <- queryRoot caller root descriptor arguments
      pure $ case response of
        Left diagnostics -> ValidationReport (map locate diagnostics)
        Right (QueryResult (CheckedValue actualId actual) _)
          | actualId /= expectedId -> ValidationReport [diagnostic Error "example.contract" "Query returned a different result contract"]
          | actual == expected -> ValidationReport []
          | otherwise -> ValidationReport [diagnostic (case requirement of Required -> Error; Illustrative -> Warning)
              "example.mismatch" ("Expected " ++ show expected ++ "; received " ++ show actual)]
  where
    diagnostic level code message = Diagnostic level (Text.pack code) (Text.pack message) (Just (ExampleLocation (Text.pack name)))
    locate (Diagnostic level code message _) = Diagnostic level code message (Just (ExampleLocation (Text.pack name)))
