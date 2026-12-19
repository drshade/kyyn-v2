-- | Open one trusted host selection. There is intentionally no input for
-- a draft, an arbitrary validated root or a decision from another request.
module Kyyn.Porcelain.Operation.VisibleRoot
  ( VisibleRoot, openVisibleRoot, visibleContext, visibleManifesto, visibleSchema, visibleDecision
  , visibleQueries, visibleProjections, queryVisible, projectVisible ) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic, CheckResult(..), errorDiagnostic)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.Guest (ProjectionDescriptor)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Mandate (ReadCaller, readIdentity, ReadDecision(..))
import Kyyn.Domain.Query (ProjectionReport, QueryDescriptor, QueryResult(..))
import Kyyn.Domain.Root (CheckedValue, Root(..))
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation, authoriseRead)
import Kyyn.Porcelain.Capability.RootExecution
import Kyyn.Porcelain.Capability.RootOpening (RootOpening)
import Kyyn.Porcelain.Capability.RootStore (RootStore)
import Kyyn.Porcelain.Operation.Root (prepareRootAt, projectKnowledge)
import Kyyn.Porcelain.Operation.Validation (checkPreparedRoot)

data VisibleRoot = VisibleRoot (KnowledgeBase, GitRevision, ReadCaller)
  CheckedVocabulary ReadDecision [QueryDescriptor] [ProjectionDescriptor] (Maybe Text) ReadInput

visibleContext :: VisibleRoot -> (KnowledgeBase, GitRevision, ReadCaller)
visibleContext (VisibleRoot selection _ _ _ _ _ _) = selection

visibleManifesto :: VisibleRoot -> Maybe Text
visibleManifesto (VisibleRoot _ _ _ _ _ purpose _) = purpose

visibleSchema :: VisibleRoot -> CheckedVocabulary
visibleSchema (VisibleRoot _ schema _ _ _ _ _) = schema

visibleDecision :: VisibleRoot -> ReadDecision
visibleDecision (VisibleRoot _ _ decision _ _ _ _) = decision

visibleQueries :: VisibleRoot -> [QueryDescriptor]
visibleQueries (VisibleRoot _ _ _ qs _ _ _) = qs

visibleProjections :: VisibleRoot -> [ProjectionDescriptor]
visibleProjections (VisibleRoot _ _ _ _ ps _ _) = ps

openVisibleRoot :: (RootOpening :> es, RootExecution :> es, RootStore :> es, MandateEvaluation :> es)
  => KnowledgeBase -> GitRevision -> ReadCaller -> Eff es (Either [Diagnostic] VisibleRoot)
openVisibleRoot kb revision caller = runExceptT $ do
  let denied = [errorDiagnostic "mandate.refused" "Cannot establish access to this knowledge base"]
  prepared <- ExceptT (either (const (Left denied)) Right <$> prepareRootAt kb revision)
  checked <- ExceptT (Right <$> checkPreparedRoot prepared)
  case checked of
    Rejected _ -> throwE denied
    Passed valid _ -> do
      decision@(ReadDecision selected _ _ _ _) <- ExceptT (authoriseRead caller valid)
      let Root schema _ _ _ = preparedRoot prepared
      pure (VisibleRoot (kb,revision,caller) schema decision (preparedQueries prepared)
        (preparedProjections prepared) (preparedManifesto prepared) (readInput prepared selected))

queryVisible :: RootExecution :> es => VisibleRoot -> QueryDescriptor -> CheckedValue
  -> Eff es (Either [Diagnostic] CheckedValue)
queryVisible (VisibleRoot (_,_,caller) _ _ _ _ _ bindings) descriptor args = do
  result <- send (ExecuteQuery (readIdentity caller) bindings descriptor args)
  pure (fmap (\(QueryResult value _) -> value) result)

projectVisible :: RootExecution :> es => VisibleRoot -> Text -> Eff es (Either [Diagnostic] ProjectionReport)
projectVisible (VisibleRoot _ _ (ReadDecision selected _ _ _ _) _ catalogue _ bindings) name =
  runExceptT (projectKnowledge catalogue selected name (send . ExecuteProjection bindings name))
