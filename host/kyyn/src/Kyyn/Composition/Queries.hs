{-# LANGUAGE TupleSections, TypeApplications #-}
module Kyyn.Composition.Queries (dispatchQueries, answerQuery) where

import Kyyn.Domain.Mandate (LocalCaller, ReadCaller(..), readIdentity)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.List (intercalate)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Effectful.Error.Static (catchError)
import Kyyn.Configuration (Host, SelectedKb(..))
import Kyyn.Composition.Runtime
import Kyyn.Domain.Contract (contractId, contractShape)
import Kyyn.Domain.DataType (Shape(..))
import Kyyn.Domain.Diagnostic (Diagnostic(..), Severity(..), errorDiagnostic)
import Kyyn.Domain.Evolution
import Kyyn.Domain.Failure (OperationalFailure)
import Kyyn.Domain.Git (GitRevision, Repository, TreePath(..), revisionName)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.Workspace (EvolutionState(..))
import Kyyn.Plumbing.Capability.Failure (Failure)
import qualified Kyyn.Plumbing.Capability.Git as Git
import qualified Kyyn.Porcelain.Capability.EvolutionStore as Store
import Kyyn.Porcelain.Capability.RootStore (rootLocation)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Domain.Query (QueryDescriptor(..), QueryResult(..))
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, renderType, decodeValue, encodeValue)
import qualified Kyyn.Porcelain.Operation.Root as Root
import Kyyn.Porcelain.Capability.RootExecution (prepareRoot, preparedQueries, queryRoot)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.Queries
import Kyyn.Surfaces.RootBrowsing (browsingContext)
import Kyyn.Surfaces.Result (Response(..), refusal)

dispatchQueries :: LocalCaller -> Host -> Cli.QueryCommand -> SelectedKb -> IO Response
dispatchQueries caller host command (SelectedKb kb@(KnowledgeBase repository _) revision _) = withRuntime host $ \settings -> finish $
  fmap (fmap (either refusal id)) $
  runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening
    . runWorkspaceSnapshotCodec . runEvolutionStore . runRootExecution $ runExceptT $ do
    (base,prepared,notices) <- case draft of
      Nothing -> do
        prepared <- ExceptT (Root.prepareRootAt kb revision)
        notices <- ExceptT (Right <$> unreadWork kb repository revision)
        pure (revision,prepared,notices)
      Just identity -> do
        (base,root) <- ExceptT (Root.freshDraft kb identity)
        (base,,[]) <$> ExceptT (prepareRoot root)
    -- Once a root is selected, a refusal says what was read and what was not, as a success does.
    let run descriptor args = fmap (fmap (\(QueryResult value _) -> value)) (queryRoot (readIdentity (LocalRead caller)) prepared descriptor args)
    answered <- ExceptT (Right <$> runExceptT (answerQuery command (preparedQueries prepared) run))
    let Response outcome value messages diagnostics context = browsingContext base draft (either refusal id answered)
    pure (Response outcome value messages (notices ++ diagnostics) context)
  where
    draft = case command of
      Cli.ListQueries selected -> selected
      Cli.ShowQuery _ selected -> selected
      Cli.ExecuteQuery _ _ selected -> selected

answerQuery :: DhallHandling :> es => Cli.QueryCommand -> [QueryDescriptor]
  -> (QueryDescriptor -> CheckedValue -> Eff es (Either [Diagnostic] CheckedValue))
  -> ExceptT [Diagnostic] (Eff es) Response
answerQuery command queries run = do
  let select name = case [q | q@(QueryDescriptor n _ _ _) <- queries, n == name] of
        [one] -> pure one
        _ -> throwE [errorDiagnostic "query.unknown" ("No registered query named " ++ name)]
  case command of
    Cli.ListQueries _ -> pure (queryListResult queries)
    Cli.ShowQuery name _ -> do
      descriptor@(QueryDescriptor _ _ input output) <- select name
      queryDescriptionResult descriptor <$> (ExceptT (Right <$> renderType (contractShape input)))
        <*> (ExceptT (Right <$> renderType (contractShape output)))
    Cli.ExecuteQuery name supplied _ -> do
      descriptor@(QueryDescriptor _ _ input output) <- select name
      arguments <- case supplied of
        Just text -> ExceptT (decodeValue (contractShape input) (Text.pack text))
        Nothing | contractShape input == Record [] -> ExceptT (decodeValue (Record []) (Text.pack "{=}"))
        Nothing -> throwE [errorDiagnostic "query.arguments" "This query requires --input; inspect its contract with root query show."]
      result@(CheckedValue _ value) <- ExceptT (run descriptor (CheckedValue (contractId input) arguments))
      rendered <- ExceptT (encodeValue (contractShape output) value)
      pure (queryValueResult result rendered)

-- Advisory warnings for a read of the accepted root: work that this read did not include.
-- Each probe is isolated: neither a refusal nor an operational failure of one may fail
-- the read or hide the other's warning.
unreadWork :: (Git.Git :> es, Store.EvolutionStore :> es, Failure :> es)
  => KnowledgeBase -> Repository -> GitRevision -> Eff es [Diagnostic]
unreadWork kb repository revision = do
  listed <- probe (either (const Nothing) Just <$> Store.listEvolutions kb AllEvolutions)
  changed <- probe (either (const (pure Nothing)) (\path -> Just <$> Git.sourceChanges repository revision (Subtree path) []) (rootLocation kb))
  let open = [evolutionIdName identity ++ " (" ++ show state ++ ")"
        | EvolutionSummary (EvolutionWorkspace _ identity) _ state <- maybe [] id listed, state /= Accepted]
      paths = maybe [] id changed
      shown = take 5 (map relativeName paths)
      more = length paths - length shown
      warning code message = Diagnostic Warning (Text.pack code) (Text.pack message) Nothing
      accepted = "This read used the accepted root at " ++ revisionName revision ++ ". "
  pure ([warning "root.uncommitted-changes" (accepted ++ "Uncommitted changes were not read: " ++ intercalate ", " shown ++
          (if more > 0 then " and " ++ show more ++ " more" else "") ++ ".") | not (null paths)]
    ++ [warning "root.uncommitted-changes-unknown" (accepted ++ "Uncommitted changes under the root could not be inspected; inspect git status.")
          | Nothing <- [changed]]
    ++ [warning "root.open-evolutions" (accepted ++ "Open evolutions were not read: " ++ intercalate ", " open ++
          ". Add --evolution ID to read an evolution's checked candidate.") | not (null open)]
    ++ [warning "root.open-evolutions-unknown" (accepted ++ "Evolution workspaces could not be inspected; run kyyn-v2 evolution list.")
          | Nothing <- [listed]])
  where probe action = catchError @OperationalFailure action (\_ _ -> pure Nothing)
