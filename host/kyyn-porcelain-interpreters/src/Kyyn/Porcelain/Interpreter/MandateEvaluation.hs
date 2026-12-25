{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.MandateEvaluation (runMandateEvaluation, registration) where

import Kyyn.Types.Caller (Caller(..))
import Control.Monad (unless)
import Kyyn.Domain.SourceProposal (coversSource)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Aeson (Value(..), toJSON)
import qualified Data.Aeson.KeyMap as Keys
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Error.Static (catchError)
import Kyyn.Domain.CompiledEntry (compiledEntries, entryDescription)
import Kyyn.Domain.DataType (Shape(..), ScalarKind(..))
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Failure (OperationalFailure)
import Kyyn.Domain.FileTree (files)
import Kyyn.Domain.Guest (InspectedVocabulary(..))
import Kyyn.Domain.Mandate
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.Plugin (bindingModule)
import Kyyn.Domain.Root (Root(..))
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, inferValue)
import Kyyn.Plumbing.Capability.Failure (Failure)
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation, GuestSelection(..), compileGuest, guestSources)
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution, executeEntry)
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection, describeGuest)
import Kyyn.Plumbing.Protocol.Mandate (decodeMandateReply, decodeToolDecisions, changeRequest, checkVerdict)
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation(..))
import Kyyn.Porcelain.Protocol.AssertionStore (checkedKnowledge, loadChecked)
import Kyyn.Porcelain.Validated (Validated, validatedValue)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Snapshot (snapshotValue)
import qualified Kyyn.Types.Guest as G
import Kyyn.Types.Mandate (Purpose)

refused :: [Diagnostic]
refused = [errorDiagnostic "mandate.refused" "Cannot establish access to this knowledge base"]

-- Check the accepted record before choosing a route. Unknown keys include
-- misspellings of mandates, so they cannot silently grant universal access.
registration :: (Shape,Value) -> Either [Diagnostic] (Maybe Text)
registration (Record types,Object fields)
  | Keys.member "schemaType" fields = Left [errorDiagnostic "root.storage"
      "kb.dhall contains schemaType from before typed assertions. Convert this KB by hand. See ‘Convert an existing KB’ in kyyn-v2 guide."]
  | not (null unexpected) = Left [errorDiagnostic "root.storage" ("Unexpected kb.dhall fields: " ++ unwords unexpected)]
  | otherwise = case (lookup "mandates" types, Keys.lookup "mandates" fields) of
      (Nothing,Nothing) -> Right Nothing
      (Just (Optional (Scalar TextScalar)),Just (Object choice)) ->
        case (Keys.lookup "tag" choice, Keys.lookup "value" choice) of
          (Just (String "None"),Nothing) -> Right Nothing
          (Just (String "Some"),Just (String binding))
            | Right _ <- bindingModule (Text.unpack binding) -> Right (Just binding)
          _ -> invalid
      _ -> invalid
  where
    unexpected = [key | (key,_) <- types, key `notElem`
      ["attributes","projections","mandates","manifesto","schemaMetadata","validator","queries","tools","outputs","views","model"]]
    invalid = Left [errorDiagnostic "mandate.registration"
      "Expected mandates = None Text or Some with a qualified policy binding such as Access.policy"]
registration _ = Left [errorDiagnostic "root.storage" "Expected a kb.dhall record"]

runMandateEvaluation
  :: (DhallHandling :> es, GuestCompilation :> es, GuestInspection :> es, GuestExecution :> es, Failure :> es)
  => Eff (MandateEvaluation : es) a -> Eff es a
runMandateEvaluation = interpret $ \_ -> \case
  AuthoriseSource caller validated purpose required -> runExceptT $ do
    let Root schema assertions _ _ = validatedValue validated
    full <- ExceptT (pure (checkedKnowledge <$> loadChecked schema assertions))
    decision@(ReadDecision visible _ _ _ _) <- ExceptT (evaluate (LocalRead caller) validated ReadView)
    unless (visible == full && coversSource purpose decision required) (throwE refused)
  AuthoriseTools caller validated names -> evaluate caller validated (ToolNames names)
  AuthoriseRead caller validated -> evaluate caller validated ReadView
  AuthoriseAssertions caller validated purpose changes -> evaluate (LocalRead caller) validated (Check purpose changes)

data Request a where
  ToolNames :: [Text] -> Request [Text]
  ReadView :: Request ReadDecision
  Check :: Purpose -> [K.Changes] -> Request ()

evaluate :: (DhallHandling :> es, GuestCompilation :> es, GuestInspection :> es, GuestExecution :> es, Failure :> es)
  => ReadCaller -> Validated Root -> Request a -> Eff es (Either [Diagnostic] a)
evaluate caller validated request = do
  let Root schema assertions code _ = validatedValue validated
      check result = either (const (throwE refused)) pure result
      governed who accepted binding = do
        captured <- check (guestSources RootEntries (files code))
        program <- ExceptT (compileGuest captured)
        description <- ExceptT (describeGuest program)
        entry <- case [(e,b,v) | e <- compiledEntries program description,
            G.MandateEntry _ b (InspectedVocabulary v _ _) <- [entryDescription e]] of
          [(e,b,v)] | b == binding && v == schema -> pure e
          _ -> throwE refused
        case (request,who) of
          (Check purpose changes,Just principal) -> do
            batch <- check (changeRequest principal accepted purpose changes)
            reply <- ExceptT (Right <$> executeEntry entry (toJSON batch))
            check (checkVerdict batch reply)
          (Check _ _,_) -> throwE refused
          (ToolNames _,Nothing) -> pure []
          (ToolNames names,Just principal) -> do
            raw <- check (snapshotValue accepted)
            reply <- ExceptT (Right <$> executeEntry entry (toJSON (G.MandateTools principal raw names)))
            check (decodeToolDecisions names reply)
          (ReadView,Nothing) -> pure (ReadDecision K.empty [] False False False)
          (ReadView,Just acting) -> do
            raw <- check (snapshotValue accepted)
            reply <- ExceptT (Right <$> executeEntry entry (toJSON (G.MandateRead acting raw)))
            check (decodeMandateReply accepted reply)
      evaluateRequest = runExceptT $ do
        accepted <- checkedKnowledge <$> check (loadChecked schema assertions)
        let unrestricted = case request of
              ToolNames names -> names
              ReadView -> ReadDecision accepted [minBound..maxBound] True True True
              Check _ _ -> ()
            ordinary who = do
              source <- case [b | (p,b) <- files code, relativeName p == "kb.dhall"] of
                [bytes] -> check (Text.decodeUtf8' bytes)
                _ -> throwE refused
              definition <- ExceptT (inferValue source)
              policy <- check (registration definition)
              case policy of
                Nothing | ToolNames _ <- request -> throwE refused
                Nothing | PolicyRequired {} <- caller -> throwE refused
                Nothing -> pure unrestricted
                Just binding -> governed who accepted binding
        case readIdentity caller of
          Operator -> pure unrestricted
          Anonymous -> ordinary Nothing
          Identified acting -> ordinary (Just acting)
  -- Exceptions, build diagnostics and malformed replies may contain hidden data.
  catchError @OperationalFailure (either (const (Left refused)) Right <$> evaluateRequest)
    (\_ _ -> pure (Left refused))
