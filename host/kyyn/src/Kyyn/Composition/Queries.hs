{-# LANGUAGE TupleSections #-}
module Kyyn.Composition.Queries (dispatchQueries) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.List (intercalate)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Kyyn.Configuration (Host, SelectedKb(..))
import Kyyn.Composition.Runtime
import Kyyn.Domain.Contract (contractId, contractShape)
import Kyyn.Domain.DataType (Shape(..))
import Kyyn.Domain.Diagnostic (Diagnostic(..), Severity(..), errorDiagnostic)
import Kyyn.Domain.Evolution
import Kyyn.Domain.Git (GitRevision, Repository, TreePath(..), revisionName)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.Workspace (EvolutionState(..), matchesQueryInputs)
import qualified Kyyn.Plumbing.Capability.Git as Git
import qualified Kyyn.Porcelain.Capability.EvolutionStore as Store
import Kyyn.Porcelain.Capability.RootStore (rootLocation)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.WorkspaceStore (runWorkspaceStore)
import Kyyn.Domain.Query (QueryDescriptor(..), QueryResult(..))
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Plumbing.Capability.DhallHandling (renderType, decodeValue, encodeValue)
import qualified Kyyn.Porcelain.Capability.Root as Root
import Kyyn.Porcelain.Capability.RootExecution (prepareRoot, preparedQueries, selectQuery, queryRoot)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.Queries
import Kyyn.Surfaces.RootBrowsing (browsingContext)
import Kyyn.Surfaces.Result (Response(..), refusal)

dispatchQueries :: Host -> Cli.QueryCommand -> SelectedKb -> IO Response
dispatchQueries host command (SelectedKb kb@(KnowledgeBase repository _) revision _) = withRuntime host $ \settings -> finish $
  fmap (fmap (either refusal id)) $
  runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening
    . runWorkspaceStore . runEvolutionStore . runRootExecution $ runExceptT $ do
    (base,prepared,notices) <- case draft of
      Nothing -> do
        prepared <- ExceptT (Root.prepareRootAt kb revision)
        notices <- ExceptT (Right <$> unreadWork kb repository revision)
        pure (revision,prepared,notices)
      Just identity -> do
        let workspace = EvolutionWorkspace kb identity
            name = evolutionIdName identity
        state <- ExceptT (Store.readEvolutionState workspace)
        when (state == Accepted) (throwE [errorDiagnostic "query.accepted-evolution"
          ("Evolution " ++ name ++ " is accepted; omit --evolution to read the accepted root")])
        saved <- ExceptT (Store.loadCheckedCandidate workspace)
        case saved of
          Nothing -> throwE [errorDiagnostic "evolution.no-candidate"
            ("Run kyyn-v2 evolution check " ++ name ++ "; no successfully checked candidate is available")]
          Just (Candidate (EvolutionContext _ _ before captured) _ root) -> do
            current <- ExceptT (Store.readWorkspace workspace)
            unless (matchesQueryInputs captured current) (throwE [errorDiagnostic "evolution.stale-candidate"
              ("The workspace changed after its last successful check. Run kyyn-v2 evolution check " ++ name ++
                " before reading the draft")])
            (beforeRevision before,,[]) <$> ExceptT (prepareRoot root)
    let queries = preparedQueries prepared
        select name = ExceptT (pure (selectQuery prepared name))
    response <- case command of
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
            result@(QueryResult (CheckedValue _ value) _) <- ExceptT (queryRoot prepared descriptor (CheckedValue (contractId input) arguments))
            rendered <- ExceptT (encodeValue (contractShape output) value)
            pure (queryValueResult result rendered)
    let Response outcome value messages diagnostics context = browsingContext base draft response
    pure (Response outcome value messages (notices ++ diagnostics) context)
  where
    draft = case command of
      Cli.ListQueries selected -> selected
      Cli.ShowQuery _ selected -> selected
      Cli.ExecuteQuery _ _ selected -> selected

-- Advisory warnings for a read of the accepted root: work that this read did not include.
-- A failure to inspect that work must not fail the read itself.
unreadWork :: (Git.Git :> es, Store.EvolutionStore :> es) => KnowledgeBase -> Repository -> GitRevision -> Eff es [Diagnostic]
unreadWork kb repository revision = do
  listed <- Store.listEvolutions kb AllEvolutions
  changed <- either (const (pure [])) (\path -> Git.sourceChanges repository revision (Subtree path) []) (rootLocation kb)
  let open = [evolutionIdName identity ++ " (" ++ show state ++ ")"
        | EvolutionSummary (EvolutionWorkspace _ identity) _ state <- either (const []) id listed, state /= Accepted]
      shown = take 5 (map relativeName changed)
      more = length changed - length shown
      warning code message = Diagnostic Warning (Text.pack code) (Text.pack message) Nothing
      accepted = "This read used the accepted root at " ++ revisionName revision ++ ". "
  pure ([warning "root.uncommitted-changes" (accepted ++ "Uncommitted changes were not read: " ++ intercalate ", " shown ++
          (if more > 0 then " and " ++ show more ++ " more" else "") ++ ".") | not (null changed)]
    ++ [warning "root.open-evolutions" (accepted ++ "Open evolutions were not read: " ++ intercalate ", " open ++
          ". Add --evolution ID to read an evolution's checked candidate.") | not (null open)])
