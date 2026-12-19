{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.RootExecution
  ( RootExecution(..), ReadInput(..), readInput, readProjections, PreparedRoot, PreparedOutput(..), prepareRoot, preparedRoot, preparedManifesto, preparedProjections, preparedQueries, selectQuery, preparedPlugins, preparedOutputs, validateRoot, executeProjection, queryRoot ) where

import Kyyn.Types.Caller (Caller)
import Kyyn.Domain.Vocabulary (CheckedVocabulary)
import Kyyn.Domain.CompiledEntry (CompiledEntry)
import Kyyn.Types.Assertion (Knowledge)
import Kyyn.Domain.Guest (ProjectionDescriptor)
import Kyyn.Domain.CompiledEntry (entryDescription)
import Kyyn.Domain.Guest (InspectedVocabulary(..))
import Kyyn.Types.Guest (GuestEntry(ValidatorEntry))
import Data.Text (Text)
import Kyyn.Types.Assertion (EntityId)
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic, ValidationReport, errorDiagnostic)
import Kyyn.Domain.Root (Root(..), CheckedValue)
import Kyyn.Domain.Query (QueryDescriptor(..), QueryResult)
import Kyyn.Porcelain.RootExecution.Types (PreparedRoot(..), PreparedQuery(..), PreparedOutput(..))
import Kyyn.Domain.PreparedPlugin (PreparedPlugin)

-- A restricted invocation holds no source tree, recipe state or complete root.
data ReadInput = Complete PreparedRoot
  | Restricted CheckedVocabulary Knowledge CompiledEntry [PreparedQuery]

readInput :: PreparedRoot -> Knowledge -> ReadInput
readInput (PreparedRoot (Root schema _ _ _) _ entry queries _ _ _) selected =
  Restricted schema selected entry queries

data RootExecution :: Effect where
  PrepareRoot :: Root -> RootExecution m (Either [Diagnostic] PreparedRoot)
  ValidateRoot :: PreparedRoot -> RootExecution m (Either [Diagnostic] ValidationReport)
  ExecuteProjection :: ReadInput -> Text -> [EntityId]
    -> RootExecution m (Either [Diagnostic] [(EntityId,CheckedValue)])
  ExecuteQuery :: Caller -> ReadInput -> QueryDescriptor -> CheckedValue -> RootExecution m (Either [Diagnostic] QueryResult)

type instance DispatchOf RootExecution = Dynamic

prepareRoot :: RootExecution :> es => Root -> Eff es (Either [Diagnostic] PreparedRoot)
prepareRoot = send . PrepareRoot

validateRoot :: RootExecution :> es => PreparedRoot -> Eff es (Either [Diagnostic] ValidationReport)
validateRoot = send . ValidateRoot

preparedRoot :: PreparedRoot -> Root
preparedRoot (PreparedRoot root _ _ _ _ _ _) = root

preparedManifesto :: PreparedRoot -> Maybe Text
preparedManifesto (PreparedRoot _ _ _ _ _ _ purpose) = purpose

preparedProjections :: PreparedRoot -> [ProjectionDescriptor]
preparedProjections = readProjections . Complete

readProjections :: ReadInput -> [ProjectionDescriptor]
readProjections source = case entryDescription selected of
  ValidatorEntry _ (InspectedVocabulary _ _ entries) -> entries
  _ -> []
  where
    selected = case source of
      Complete (PreparedRoot _ _ entry _ _ _ _) -> entry
      Restricted _ _ entry _ -> entry

preparedQueries :: PreparedRoot -> [QueryDescriptor]
preparedQueries (PreparedRoot _ _ _ queries _ _ _) = [descriptor | PreparedQuery descriptor _ _ <- queries]

preparedPlugins :: PreparedRoot -> [PreparedPlugin]
preparedPlugins (PreparedRoot _ _ _ _ plugins _ _) = plugins

preparedOutputs :: PreparedRoot -> [PreparedOutput]
preparedOutputs (PreparedRoot _ _ _ _ _ outputs _) = outputs

executeProjection :: RootExecution :> es => PreparedRoot -> Text -> [EntityId]
  -> Eff es (Either [Diagnostic] [(EntityId,CheckedValue)])
executeProjection root name = send . ExecuteProjection (Complete root) name

queryRoot :: RootExecution :> es => Caller -> PreparedRoot -> QueryDescriptor -> CheckedValue -> Eff es (Either [Diagnostic] QueryResult)
queryRoot caller root descriptor = send . ExecuteQuery caller (Complete root) descriptor

selectQuery :: PreparedRoot -> String -> Either [Diagnostic] QueryDescriptor
selectQuery prepared name = case [q | q@(QueryDescriptor actual _ _ _) <- preparedQueries prepared, actual == name] of
  [query] -> Right query
  _ -> Left [errorDiagnostic "query.unknown" ("No registered query named " ++ name)]
