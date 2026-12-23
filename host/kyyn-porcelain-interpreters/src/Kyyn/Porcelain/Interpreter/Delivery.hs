{-# LANGUAGE GADTs, LambdaCase, DataKinds #-}
module Kyyn.Porcelain.Interpreter.Delivery (runDelivery) where

import Kyyn.Types.Guest (InvocationContext(..))
import Data.Aeson (Value(..), toJSON)
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Error.Static (catchError)
import Effectful.State.Static.Local (evalState, get, put)
import System.FilePath ((</>), takeDirectory, takeFileName)
import Kyyn.Domain.CompiledEntry (entryProgram)
import Kyyn.Plumbing.Protocol.GuestInvocation (encodeInvocation)
import Kyyn.Types.Guest (SinkInvocation(..))
import Kyyn.Domain.Contract (contractId, contractShape)
import Kyyn.Domain.Diagnostic (errorDiagnostic)
import Kyyn.Domain.Failure (OperationalFailure)
import Kyyn.Domain.Output (PublicationOutcome(..))
import Kyyn.Domain.Path (DirectoryScope, directoryScope, relativePath, scopePath)
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, encodeValue)
import Kyyn.Plumbing.Capability.Failure (Failure)
import Kyyn.Plumbing.Capability.FileSystem (FileSystem, publishBytes)
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution, executeGuest)
import Kyyn.Plumbing.Capability.ProcessExecution (ProcessExit(..))
import Kyyn.Plumbing.Protocol.Frame (Frame(..), jsonFrame)
import Kyyn.Plumbing.Protocol.PluginMessages (PluginFrame(..), decodeFrameWith, encodeResponse, success)
import Kyyn.Plumbing.Protocol.Sink (decodeSinkCall, parseSinkResult, sinkRejection)
import Kyyn.Porcelain.Capability.Delivery
import Kyyn.Domain.PreparedPlugin (ConfiguredConnector(..), PreparedConnector(..))

runDelivery :: (GuestExecution :> es, FileSystem :> es, DhallHandling :> es, Failure :> es)
  => DirectoryScope -> Eff (Delivery : es) a -> Eff es a
runDelivery base = interpret $ \_ -> \case
  InvokeSink (ConfiguredConnector _ _ PreparedEventConnector{} _) _ _ ->
    pure (FailedBeforeDispatch (errorDiagnostic "output.sink-required" "An event connector cannot publish an output."))
  InvokeSink (ConfiguredConnector _ _ PreparedLiveConnector{} _) _ _ ->
    pure (FailedBeforeDispatch (errorDiagnostic "output.sink-required" "A live connector cannot publish an output."))
  InvokeSink (ConfiguredConnector _ _ PreparedConnector{} _) _ _ ->
    pure (FailedBeforeDispatch (errorDiagnostic "output.sink-required" "A source connector cannot publish an output."))
  InvokeSink (ConfiguredConnector _ _ PreparedSinkConnector {configContract = configType,
    sinkInputContract = inputType,sinkOptionsContract = optionsType,sinkResultContract = resultType,sinkEntry = entry}
    (CheckedValue configId config)) (CheckedValue optionsId options) (CheckedValue inputId input) -> do
    let contracts = [(configType,configId,config),(optionsType,optionsId,options),(inputType,inputId,input)]
    checked <- mapM (\(contract,identity,value) -> if contractId contract /= identity
      then pure (Left [errorDiagnostic "output.contract" "Sink argument belongs to a different contract."])
      else encodeValue (contractShape contract) value) contracts
    case concat [diagnostics | Left diagnostics <- checked] of
      problem:_ -> pure (FailedBeforeDispatch problem)
      [] -> evalState (1 :: Integer,False) $ do
        let uncertain message = do
              (_,dispatched) <- get @(Integer,Bool)
              pure ((if dispatched then Uncertain else FailedBeforeDispatch) (errorDiagnostic "output.delivery" message))
            decode (Frame metadata body)
              | Bytes.null body = decodeFrameWith decodeSinkCall metadata
              | otherwise = Left "Unexpected body in sink frame"
            respond frame = case decode frame of
              Right (HostRequest identity (path,content)) -> do
                (expected,dispatched) <- get @(Integer,Bool)
                if identity /= expected then pure Nothing else do
                  let target = scopePath base </> path
                  reply <- case (directoryScope (takeDirectory target),relativePath (takeFileName target)) of
                    (Right directory,Right file) | not (null path) && '\0' `notElem` path -> do
                      put (expected + 1,True)
                      result <- publishBytes directory file (Text.encodeUtf8 content)
                      pure (either sinkRejection (const (success (String (Text.pack target)))) result)
                    _ -> put (expected + 1,dispatched) >> pure (sinkRejection "Invalid output path")
                  pure (Just (jsonFrame (encodeResponse identity reply)))
              _ -> pure Nothing
        (do
          (lastFrame,ProcessExit status stderr) <- executeGuest (entryProgram entry) (jsonFrame (encodeInvocation NoCaller entry
            (toJSON (SinkInvocation config options input)))) respond
          if status /= 0 then uncertain ("Sink exited unsuccessfully: " ++ show stderr) else case decode lastFrame of
            Right (Completed result) -> case parseSinkResult result of
              Left problem -> uncertain problem
              Right (Left (kind,message)) -> pure ((if kind == "Rejected" then RejectedByDestination else Uncertain)
                (errorDiagnostic "output.sink" message))
              Right (Right value) -> encodeValue (contractShape resultType) value >>= \case
                Left diagnostics -> uncertain ("Invalid sink result: " ++ show diagnostics)
                Right _ -> pure (Acknowledged (CheckedValue (contractId resultType) value))
            _ -> uncertain "Sink did not complete with a typed result")
          `catchError` \_ (failure :: OperationalFailure) -> uncertain (show failure)
