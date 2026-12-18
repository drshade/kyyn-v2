{-# LANGUAGE RankNTypes #-}
module Kyyn.Composition.Mandate (withVisible, visibleQuery, identity, dispatchVisible, labelCaller, labelInvalidOperator, mandateSummary) where

import Effectful (Eff, (:>))
import Kyyn.Domain.Contract (contractId, contractShape)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Query (QueryDescriptor(..))
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, decodeValue, encodeValue)
import Kyyn.Porcelain.Capability.RootExecution (RootExecution)
import Control.Exception (IOException, catch)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.Text as Text
import Kyyn.Configuration
import Kyyn.Composition.Runtime
import Kyyn.Composition.Queries (answerQuery)
import Kyyn.Composition.RootBrowsing (assertionAnswer, schemaAnswer, attributeAnswer)
import Kyyn.Domain.Mandate
import Kyyn.Porcelain.Interpreter.MandateEvaluation (runMandateEvaluation)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Operation.VisibleRoot
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.Result
import Kyyn.Surfaces.RootBrowsing (browsingContext)
import Kyyn.Types.Mandate (principalKey)

-- Deny by default, including new commands and every draft selector.
supported :: Cli.Command -> Bool
supported Cli.ShowMandate = True
supported (Cli.Kb Cli.ShowKb) = True
supported (Cli.Root (Cli.RootAttribute (Cli.ListAttributes Nothing))) = True
supported (Cli.Root (Cli.RootAttribute (Cli.ShowAttribute _ Nothing))) = True
supported (Cli.Root (Cli.RootSchema (Cli.ListSchemas Nothing))) = True
supported (Cli.Root (Cli.RootSchema (Cli.ShowSchema _ Nothing))) = True
supported (Cli.Root (Cli.RootQuery command)) = case command of
  Cli.ListQueries Nothing -> True
  Cli.ShowQuery _ Nothing -> True
  Cli.ExecuteQuery _ _ Nothing -> True
  _ -> False
supported (Cli.Root (Cli.RootAssertion command)) = case command of
  Cli.ListAssertions _ Nothing -> True
  Cli.ShowAssertion _ _ Nothing -> True
  Cli.ListEntities Nothing -> True
  Cli.ShowEntity _ Nothing -> True
  Cli.ListProjections Nothing -> True
  Cli.ShowProjection _ Nothing -> True
  Cli.ProjectionCoverage _ Nothing -> True
  _ -> False
supported _ = False

dispatchVisible :: Host -> SelectedKb -> ReadCaller -> Cli.Command -> IO Response
dispatchVisible host kb@(SelectedKb _ revision _) caller command
  | not (supported command) = pure mandateRefusal
  | otherwise = do
      outcome <- withVisible host kb caller $ \view -> do
        let decision@(ReadDecision selected _ _ _ _) = visibleDecision view
        case command of
          Cli.Kb Cli.ShowKb -> pure (manifestoResult (visibleManifesto view))
          Cli.ShowMandate | LocalRead local <- caller -> pure (mandateSummary local True (Just decision))
          Cli.Root (Cli.RootSchema request) -> schemaAnswer request (visibleSchema view)
          Cli.Root (Cli.RootAttribute request) ->
            attributeAnswer request (visibleSchema view) (pure (Right (visibleProjections view)))
          Cli.Root (Cli.RootAssertion request) -> ExceptT (pure
            (assertionAnswer request (visibleSchema view) (visibleProjections view) selected))
          Cli.Root (Cli.RootQuery request) ->
            answerQuery request (visibleQueries view) (queryVisible view)
          _ -> pure mandateRefusal
      pure (either id (browsingContext revision Nothing) outcome)

-- Every operation opens a fresh view. Never forward diagnostics from
-- compilation, full-root validation or a failing policy to the reader.
withVisible :: Host -> SelectedKb -> ReadCaller
  -> (forall es. (RootExecution :> es, DhallHandling :> es) => VisibleRoot -> ExceptT [Diagnostic] (Eff es) a)
  -> IO (Either Response a)
withVisible host (SelectedKb kb revision _) caller readView =
  catch @IOException run (const (pure (Left mandateRefusal)))
  where
    run = do
      outcome <- withRuntimeResult host $ \settings ->
        runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening
          . runRootExecution . runMandateEvaluation $ runExceptT $
            ExceptT (openVisibleRoot kb revision caller) >>= readView
      pure $ case outcome of
        Right (Right (Right value)) -> Right value
        _ -> Left mandateRefusal

-- Inspection supplies self-contained Dhall. The report endpoint supplies JSON.
visibleQuery :: (RootExecution :> es, DhallHandling :> es)
  => VisibleRoot -> String -> Either Text.Text Value -> ExceptT [Diagnostic] (Eff es) Value
visibleQuery view name supplied = do
  descriptor@(QueryDescriptor _ _ input _) <- ExceptT (pure (case
    [q | q@(QueryDescriptor n _ _ _) <- visibleQueries view, n == name] of
      [one] -> Right one
      _ -> Left [errorDiagnostic "query.unknown" "Unknown query"]))
  arguments <- case supplied of
    Left text -> ExceptT (decodeValue (contractShape input) text)
    Right value -> value <$ ExceptT (encodeValue (contractShape input) value)
  CheckedValue _ value <- ExceptT (queryVisible view descriptor (CheckedValue (contractId input) arguments))
  pure value

identity :: LocalCaller -> (String,Maybe Text.Text)
identity Unspecified = ("anonymous",Nothing)
identity LocalOperator = ("operator",Nothing)
identity (Impersonate who) = ("principal",Just (principalKey who))

labelInvalidOperator :: Response -> Response
labelInvalidOperator (Response outcome value messages diagnostics context) =
  Response outcome value ("Local operator (unreadable policy registration)" : messages) diagnostics
    (Object (Keys.insert "mode" (String "operator") (Keys.insert "governed" Null fields)))
  where fields = case context of Object original -> original; _ -> Keys.empty

labelCaller :: LocalCaller -> Bool -> Response -> Response
labelCaller Unspecified False response = response
labelCaller caller governed (Response outcome value messages diagnostics context) =
  Response outcome value (line : messages) diagnostics (Object (Keys.union added old))
  where
    (mode,name) = identity caller
    line = "Local " ++ mode ++ maybe "" ((" " ++) . Text.unpack) name ++
      if governed then " (policy registered)" else " (no policy)"
    old = case context of Object fields -> fields; _ -> Keys.empty
    added = Keys.fromList [("mode",String (Text.pack mode)),("principal",maybe Null String name),("governed",Bool governed)]

mandateSummary :: LocalCaller -> Bool -> Maybe ReadDecision -> Response
mandateSummary caller governed decision = success
  (object ["mode" .= mode,"principal" .= name,"governed" .= governed,"dataScope" .= scope,
    "structure" .= map show flags,"manageMandates" .= manage,"createEvolutions" .= create,"acceptEvolutions" .= accept])
  (["Local anonymous (no policy)" | caller == Unspecified && not governed] ++
    ["Data scope: " ++ scope,"Structure: " ++ if null flags then "none" else unwords (map show flags),
    "Manage mandates: " ++ show manage,"Create evolutions: " ++ show create,"Accept evolutions: " ++ show accept])
  where
    (mode,name) = identity caller
    scope | not governed || caller == LocalOperator = "universal"
          | caller == Unspecified = "empty"
          | otherwise = "policy-dependent"
    (flags,manage,create,accept) = case decision of
      Nothing -> ([minBound..maxBound],True,True,True)
      Just (ReadDecision _ fs m c a) -> (fs,m,c,a)
