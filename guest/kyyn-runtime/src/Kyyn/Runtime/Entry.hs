module Kyyn.Runtime.Entry (Entry(..), Adapter(..), CapturedAdapter(..), pureAdapter, pureEntry, writeReply, entryActions, entryDescriptor) where

import qualified Data.Aeson as Json
import Data.Text (Text)
import Kyyn.Mandate (Caller)
import Kyyn.Types.Guest (InvocationContext(..), EntryDescription, Invocation(..), DescribedContract, CapturedContracts, entryNames)
import Kyyn.Runtime.Transport (Transport, writeValue)

-- Private adapters receive the invocation's existing transport. Interactive
-- entries may exchange capability requests before writing their final result.
type Action = Transport -> Json.Value -> IO ()
data Entry = ProjectedEntry Entry [(Text,Json.Value -> [Text] -> IO Json.Value)]
  | ContextEntry EntryDescription (InvocationContext -> Action)
  | CallerEntry EntryDescription (Caller -> Action)
  | Entry EntryDescription Action | DescriptionEntry EntryDescription | ConnectorGroup EntryDescription [(Text,Action)]
data Adapter contract = Adapter (Invocation contract) Action
data CapturedAdapter = CapturedAdapter Text Text (Adapter (CapturedContracts DescribedContract))

pureAdapter :: Invocation contract -> (Json.Value -> Either String Json.Value) -> Adapter contract
pureAdapter description run = Adapter description $ \transport argument ->
  either fail (writeReply transport) (run argument)

entryDescriptor :: Entry -> EntryDescription
entryDescriptor (ProjectedEntry entry _) = entryDescriptor entry
entryDescriptor (ContextEntry description _) = description
entryDescriptor (CallerEntry description _) = description
entryDescriptor (Entry description _) = description
entryDescriptor (DescriptionEntry description) = description
entryDescriptor (ConnectorGroup description _) = description

entryActions :: Entry -> [(Text,InvocationContext -> Action)]
entryActions (ProjectedEntry entry _) = entryActions entry
entryActions (DescriptionEntry _) = []
entryActions (Entry description run) = single description (withoutCaller run)
entryActions (ContextEntry description run) = single description run
entryActions (CallerEntry description run) = single description bind
  where
    bind (WithCaller caller) = run caller
    bind NoCaller = \_ _ -> fail "Missing execution caller"
entryActions (ConnectorGroup _ actions) = [(name,withoutCaller run) | (name,run) <- actions]

withoutCaller :: Action -> InvocationContext -> Action
withoutCaller run NoCaller = run
withoutCaller _ (WithCaller _) = \_ _ -> fail "Unexpected execution caller"

single :: EntryDescription -> a -> [(Text,a)]
single description run = case entryNames description of
  [name] -> [(name,run)]
  _ -> error "A single-entry adapter requires exactly one invocation name"

pureEntry :: EntryDescription -> (Json.Value -> Either String Json.Value) -> Entry
pureEntry description run = Entry description $ \transport argument ->
  either fail (writeReply transport) (run argument)

writeReply :: Transport -> Json.Value -> IO ()
writeReply = writeValue
