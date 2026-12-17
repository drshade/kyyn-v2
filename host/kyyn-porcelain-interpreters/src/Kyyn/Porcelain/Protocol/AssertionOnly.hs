-- Interpret only the alternatives generated for the accepted vocabulary.
-- There are no callbacks, query expressions, recipe state or target inputs.
module Kyyn.Porcelain.Protocol.AssertionOnly (planAssertions) where

import Agentic.Aeson (fromAeson)
import Control.Monad (unless, foldM)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE, withExceptT)
import Data.Aeson (Value, (.:), withObject)
import Data.Aeson.Types (Parser, parseEither)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Effectful (Eff, (:>))
import Kyyn.Domain.AssertionProposal (AssertionProposalStep(..), AssertionEffects(..))
import Kyyn.Domain.Contract (descriptionOf)
import Kyyn.Domain.DataType (Shape(Record))
import Kyyn.Domain.Diagnostic (errorDiagnostic)
import Kyyn.Porcelain.Capability.EvolutionAuthoring (ProposalProblem(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.EvolutionScope (ScopeReport(..))
import Kyyn.Domain.FileTree (FileTree, fileTree)
import Kyyn.Domain.Path (relativePath)
import Kyyn.Domain.Root (Root(..))
import Kyyn.Domain.SnapshotReport (SnapshotStep(..), StepOrigin(..), assertionChanges)
import Kyyn.Domain.Vocabulary (CheckedVocabulary, CheckedAttribute(..), rootSchema)
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, decodeValue)
import Kyyn.Plumbing.Protocol.AssertionProposal (stepsShape, parseSteps)
import Kyyn.Porcelain.Protocol.AssertionStore (checkedKnowledge, loadChecked, checkKnowledge, exportChecked)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Assertion.Value (storeValue)
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Types.Vocabulary (bindingName)

planAssertions :: DhallHandling :> es => Root -> Text
  -> Eff es (Either ProposalProblem (Root, EvolutionReport, [AssertionEffects], FileTree))
planAssertions (Root schema facts code recipes) source = runExceptT $ do
  let invalid message = throwE (ProposalInput [errorDiagnostic "proposal.invalid" message])
      require = either (const (throwE ProposalDenied)) pure
  unless (not (null (rootSchema schema))) (invalid "The accepted vocabulary has no attributes")
  raw <- withExceptT ProposalInput (ExceptT (decodeValue (Record [("steps",stepsShape schema)]) source))
  steps <- either invalid pure (parseEither (withObject "proposal" (\o -> o .: "steps" >>= parseSteps)) raw)
  unless (not (null steps)) (invalid "Supply at least one proposal step")
  unless (all (\(AssertionProposalStep _ edits) -> not (null edits)) steps)
    (invalid "Supply at least one edit in every step")
  base <- checkedKnowledge <$> require (loadChecked schema facts)
  (final,reports,actions) <- require (foldM step (base,[],[]) steps)
  target <- require (checkKnowledge schema final >>= exportChecked schema)
  change <- require (relativePath "proposal.dhall" >>= \path -> fileTree [(path,T.encodeUtf8 source)])
  let ordered = SnapshotStep TargetProjection (Rationale "" []) [] : reverse reports
      report = EvolutionReport [] ordered (ScopeReport (map (const []) ordered) []) []
  pure (Root schema target code recipes, report, reverse actions, change)
  where
    step (before,reports,actions) (AssertionProposalStep why edits) = do
      (after,requested) <- foldM apply (before,[]) edits
      let report = SnapshotStep Authored why (assertionChanges before after)
      pure (after,report:reports,AssertionEffects (reverse requested) (K.difference before after):actions)
    apply (current,actions) edit = do
      (next,request) <- parseEither (applyEdit schema current) edit
      pure (next,request:actions)

-- Keep an explicit assertion even if it is already present. A replacement
-- must also cover the concrete displaced value, including intermediate ones.
applyEdit :: CheckedVocabulary -> K.Knowledge -> Value -> Parser (K.Knowledge,K.Changes)
applyEdit schema current = withObject "RootEdit" $ \edit -> do
  tag <- edit .: "tag"
  payload <- edit .: "value"
  let checked = either (fail . T.unpack) pure
      remove row = do
        next <- checked (K.withdraw row current)
        pure (next,K.Changes [row] [])
  case [(bindingName name,key,card,contract) | CheckedAttribute name key card contract <- rootSchema schema,
          tag == "Edit_" <> bindingName name || tag == "WithdrawOne_" <> bindingName name] of
    [(name,key,card,contract)]
      | tag == "WithdrawOne_" <> name, card == K.One -> do
          entity <- edit .: "value" >>= checked . K.entityId
          case K.values entity key current of
            [value] -> remove (K.Assertion entity key value)
            _ -> fail "Absent value"
      | tag == "Edit_" <> name -> withObject "attribute edit" (\operation -> do
          action <- operation .: "tag"
          fields <- operation .: "value"
          entity <- fields .: "entity" >>= checked . K.entityId
          value <- fields .: "value" >>= checked . storeValue (descriptionOf contract) . fromAeson
          let row = K.Assertion entity key value
          case (action :: Text) of
            "Withdraw" -> remove row
            "Assert" -> do
              let next = K.assert card row current
                  K.Changes old _ = K.difference current next
              pure (next,K.Changes old [row])
            _ -> fail "Unexpected edit") payload
    _ -> fail "Unknown edit"
