module Kyyn.Composition.Mandate (dispatchVisible, labelCaller, labelInvalidOperator, mandateSummary) where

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

dispatchVisible :: Host -> SelectedKb -> LocalCaller -> Cli.Command -> IO Response
dispatchVisible host (SelectedKb kb revision _) caller command
  | not (supported command) = pure mandateRefusal
  | otherwise = catch @IOException run (const (pure mandateRefusal))
  where
    run = do
      outcome <- withRuntimeResult host $ \settings ->
        runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening
          . runRootExecution . runMandateEvaluation $ runExceptT $ do
            view <- ExceptT (openVisibleRoot kb revision caller)
            let decision@(ReadDecision selected _ _ _ _) = visibleDecision view
            case command of
              Cli.ShowMandate -> pure (mandateSummary caller True (Just decision))
              Cli.Root (Cli.RootSchema request) -> schemaAnswer request (visibleSchema view)
              Cli.Root (Cli.RootAttribute request) ->
                attributeAnswer request (visibleSchema view) (pure (Right (visibleProjections view)))
              Cli.Root (Cli.RootAssertion request) -> ExceptT (pure
                (assertionAnswer request (visibleSchema view) (visibleProjections view) selected))
              Cli.Root (Cli.RootQuery request) ->
                answerQuery request (visibleQueries view) (queryVisible view)
              _ -> pure mandateRefusal
      -- A failure during preparation or validation can contain private facts.
      pure $ case outcome of
        Right (Right (Right response)) -> browsingContext revision Nothing response
        _ -> mandateRefusal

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
