{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.MandateEvaluation (runMandateEvaluation, registration) where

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
import Kyyn.Plumbing.Protocol.Mandate (decodeMandateReply)
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation(..))
import Kyyn.Porcelain.Protocol.AssertionStore (checkedKnowledge, loadChecked)
import Kyyn.Porcelain.Validated (validatedValue)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Snapshot (snapshotValue)
import qualified Kyyn.Types.Guest as G
import Kyyn.Types.Mandate (principalKey)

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
      ["attributes","projections","mandates","schemaMetadata","validator","queries","tools","outputs","views","model"]]
    invalid = Left [errorDiagnostic "mandate.registration"
      "Expected mandates = None Text or Some with a qualified policy binding such as Access.policy"]
registration _ = Left [errorDiagnostic "root.storage" "Expected a kb.dhall record"]

runMandateEvaluation
  :: (DhallHandling :> es, GuestCompilation :> es, GuestInspection :> es, GuestExecution :> es, Failure :> es)
  => Eff (MandateEvaluation : es) a -> Eff es a
runMandateEvaluation = interpret $ \_ -> \case
  AuthoriseRead caller validated -> do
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
          case who of
            Nothing -> pure (ReadDecision K.empty [] False False False)
            Just principal -> do
              raw <- check (snapshotValue accepted)
              reply <- ExceptT (Right <$> executeEntry entry (toJSON (G.MandateRead (principalKey principal) raw)))
              check (decodeMandateReply accepted reply)
        evaluateRead = runExceptT $ do
          accepted <- checkedKnowledge <$> check (loadChecked schema assertions)
          let unrestricted = ReadDecision accepted [minBound..maxBound] True True True
              ordinary who = do
                source <- case [b | (p,b) <- files code, relativeName p == "kb.dhall"] of
                  [bytes] -> check (Text.decodeUtf8' bytes)
                  _ -> throwE refused
                definition <- ExceptT (inferValue source)
                policy <- check (registration definition)
                case policy of
                  Nothing -> pure unrestricted
                  Just binding -> governed who accepted binding
          case caller of
            LocalOperator -> pure unrestricted
            Unspecified -> ordinary Nothing
            Impersonate principal -> ordinary (Just principal)
    -- Exceptions, build diagnostics and malformed replies may contain hidden data.
    catchError @OperationalFailure (either (const (Left refused)) Right <$> evaluateRead)
      (\_ _ -> pure (Left refused))
