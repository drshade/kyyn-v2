{-# LANGUAGE RankNTypes, ScopedTypeVariables, TypeApplications, OverloadedStrings, OverloadedRecordDot #-}
module Kyyn.Runtime.RecipeEntry (recipeEntry) where

import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Aeson as Json
import qualified Data.Aeson.Types as Json
import Agentic.Aeson (fromAeson)
import Kyyn.Runtime.ModelWire (valueCodec)
import qualified Agentic.Describe as Flow
import Agentic.Runtime (FlowError)
import qualified Agentic as A
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import Kyyn.Contract
import Kyyn.Recipe (RecipeInput(..), RecipeProposal(..))
import Kyyn.Types.Guest
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import Kyyn.Types.Plugin (FetchError(..))
import Kyyn.Types.Program (Program)
import Kyyn.Runtime.Contract (runtimeCodec)
import Kyyn.Runtime.Entry (Entry(..), writeReply)
import Kyyn.Runtime.Transport (Transport)
import Kyyn.Runtime.Plugin (execute, eitherCodec)
import Kyyn.Runtime.AssertionQuery (Root, CompiledRoot, snapshot)
import qualified Kyyn.Runtime.Json as Wire

recipeEntry :: forall input state edits calls. (Contract input, Contract state)
  => Text -> CompiledRoot -> [Text] -> (Wire.Codec state -> Wire.Codec (RecipeProposal edits state))
  -> (forall a. Transport -> Integer -> calls a -> IO a)
  -> A.Runtime (ExceptT FetchError (Program calls))
  -> A.Agentic (ExceptT FetchError (Program calls)) (RecipeInput Root input state) (RecipeProposal edits state)
  -> Either FlowError Flow.Description -> Either ProjectionError Entry
recipeEntry reference compiledRoot flowSources proposal dispatch runtime selected description = do
  (root@(DescribedRoot v _ _),handles) <- compiledRoot
  input <- compileContract (contract @input)
  state <- compileContract (contract @state)
  let contracts = RecipeContracts root
        (describeContract input.description (SchemaMetadata [] []) flowSources)
        (describeContract state.description (SchemaMetadata [] []) flowSources)
      run context transport value = do
        invocation <- either fail pure (Json.parseEither Json.parseJSON value)
        case (context,invocation) of
          (NoCaller,RenderRecipe format) -> do
            described <- either (fail . show) pure description
            let render = case format of Tree -> Flow.renderTree; Dot -> Flow.dot; Mermaid -> Flow.mermaid
            writeReply transport (Json.String (render described))
          (NoCaller,CaptureRecipeGraph) -> do
            described <- either (fail . show) pure description
            writeReply transport (Json.object ["graph" Json..= Wire.encodeWith valueCodec (Flow.flowGraphValue (Flow.flowGraph described)),
              "mermaid" Json..= Flow.mermaid described])
          (WithCaller caller,RunRecipe rootValue inputValue stateValue) -> do
            decodedRoot <- either fail pure (snapshot v handles rootValue)
            decodedInput <- decode input inputValue
            decodedState <- decode state stateValue
            let check (Right (RecipeProposal (_:_) _)) | null handles =
                  Left (FetchError "An empty vocabulary permits only state changes")
                check result = result
                action = A.interpret runtime selected (RecipeInput caller decodedRoot decodedInput decodedState)
            execute transport (eitherCodec (proposal (runtimeCodec state.codec)))
              (dispatch transport) (check <$> runExceptT action)
          _ -> fail "Invalid caller context for recipe operation"
  pure (ContextEntry (RecipeEntry ("$recipe." <> reference) reference contracts) run)
  where
    decode compiled = either (fail . Text.unpack) pure . compiled.codec.decode . fromAeson

