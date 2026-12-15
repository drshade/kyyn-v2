{-# LANGUAGE DeriveGeneric, OverloadedStrings #-}
module Kyyn.Types.KnowledgeBase (Lifetime(..), InteractionBindings(..), ChildReference(..), EventReference(..), Recipe(..), RecipeId(..), parseRecipeId, NamedRecipe(..), FlowEntryRef(..)) where

import GHC.Generics (Generic)
import Agentic.Contract (Contract)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Aeson (ToJSON(..), FromJSON(..), Value(..), object, withObject, (.=), (.:))
import Kyyn.Types.Json (exactObject)

-- | The name of an identified recipe in the selected root.
newtype RecipeId = RecipeId Text deriving (Eq, Ord, Show)

parseRecipeId :: Text -> Either Text RecipeId
parseRecipeId name
  | Text.null name = Left "recipe ID must not be empty"
  | otherwise = Right (RecipeId name)

-- | A recipe definition, stored state or report paired with its recipe ID.
data NamedRecipe a = NamedRecipe RecipeId a deriving (Eq, Show)

-- | Captured authority comes from the recipe declaration, never model output.
data InteractionBindings = InteractionBindings { children :: [ChildReference], events :: [EventReference] }
  deriving (Eq, Show)
data EventReference = EventReference
  { plugin :: Text, connector :: Text, instanceName :: Text, method :: Text }
  deriving (Eq, Show, Generic)
instance Contract EventReference
instance ToJSON EventReference where
  toJSON (EventReference p c i m) = object
    ["plugin" .= p,"connector" .= c,"instance" .= i,"event" .= m]
instance FromJSON EventReference where
  parseJSON = exactObject "event reference" ["plugin","connector","instance","event"] $ \fields ->
    EventReference <$> fields .: "plugin" <*> fields .: "connector" <*> fields .: "instance"
      <*> fields .: "event"
data ChildReference = ChildReference RecipeId FlowEntryRef deriving (Eq, Show)
instance ToJSON ChildReference where
  toJSON (ChildReference (RecipeId ident) (FlowEntryRef entry)) =
    object ["recipe" .= ident, "flow" .= entry]
instance FromJSON ChildReference where
  parseJSON = exactObject "child flow reference" ["recipe","flow"] $ \fields ->
    ChildReference <$> (RecipeId <$> fields .: "recipe") <*> (FlowEntryRef <$> fields .: "flow")
instance ToJSON InteractionBindings where
  toJSON (InteractionBindings refs selectedEvents) = object ["children" .= refs,"events" .= selectedEvents]
instance FromJSON InteractionBindings where
  parseJSON = exactObject "interactive bindings" ["children","events"] $ \fields ->
    InteractionBindings <$> fields .: "children" <*> fields .: "events"

data Lifetime = Ordinary | Interactive InteractionBindings deriving (Eq, Show)
instance ToJSON Lifetime where
  toJSON Ordinary = object ["tag" .= String "Ordinary"]
  toJSON (Interactive bindings) = object ["tag" .= String "Interactive", "value" .= bindings]
instance FromJSON Lifetime where
  parseJSON value = do
    tag <- withObject "recipe lifetime" (.: "tag") value
    case tag :: Text of
      "Ordinary" -> exactObject "ordinary lifetime" ["tag"] (const (pure Ordinary)) value
      "Interactive" -> exactObject "interactive lifetime" ["tag","value"]
        (\fields -> Interactive <$> fields .: "value") value
      _ -> fail "Unknown recipe lifetime"

-- | A task guided by instructions or implemented by an authored flow.
-- The enclosing NamedRecipe carries the recipe ID.
data Recipe
  = OpenAgent { lifetime :: Lifetime, instructions :: Text }
  | ClosedAgent { lifetime :: Lifetime, flow :: FlowEntryRef }
  deriving (Eq, Show)

-- | The qualified name of an authored flow, for example Tasks.reconcile.
newtype FlowEntryRef = FlowEntryRef Text deriving (Eq, Show)
