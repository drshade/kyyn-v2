module Kyyn.Porcelain.Protocol.PluginBroker (answerAcquisition, executeCapturedRead, conversation, conversationWithBody, conversationAcquisition, answerEvidence, protocolFailure) where

import Kyyn.Types.Guest (InvocationContext(..))
import Data.Aeson (Value, object, (.=), toJSON)
import Data.ByteString (ByteString)
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Map.Strict as Map
import Effectful (Eff, (:>), raise)
import Effectful.State.Static.Local (evalState, get, put)
import Kyyn.Domain.CompiledEntry (CompiledEntry, entryProgram)
import Kyyn.Plumbing.Protocol.GuestInvocation (encodeInvocation)
import Kyyn.Types.Guest (CapturedInvocation(..))
import Kyyn.Domain.Contract (CheckedContract, contractShape)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evidence (EvidenceSnapshotRef(..))
import Kyyn.Domain.EvidenceIndex (EvidenceIndex(..), indexBlobs)
import Kyyn.Porcelain.Capability.EvidenceStore (EvidenceStore, readCapturedEvidence)
import qualified Kyyn.Plumbing.Capability.BlobStorage as Blobs
import Kyyn.Domain.Failure (OperationalFailure(..), ProcessDiagnostic(..), ProcessOperation(..))
import Kyyn.Domain.Path (DirectoryScope, scopePath, directoryScope, sourcePath, sourceName)
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Types.Plugin (FetchError(..))
import Kyyn.Plumbing.Capability.ConcurrentExecution (ConcurrentExecution, concurrentlyBounded)
import Kyyn.Plumbing.Protocol.AcquisitionBatch
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution, executeGuest)
import Kyyn.Plumbing.Capability.ProcessExecution (ProcessExit(..))
import Kyyn.Plumbing.Capability.Failure (Failure, raiseFailure)
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, encodeValue)
import qualified Kyyn.Plumbing.Capability.FileAcquisition as Files
import Kyyn.Plumbing.Protocol.PluginMessages
import Kyyn.Plumbing.Protocol.Frame (Frame(..), jsonFrame)
import System.FilePath (takeDirectory, takeFileName, (</>))

answerAcquisition :: (EvidenceStore :> es, Failure :> es, Files.FileAcquisition :> es)
  => DirectoryScope -> Maybe EvidenceIndex -> PluginCall -> Eff es Value
answerAcquisition base prior call = case call of
  ListFiles directory recursive -> case directoryScope (scopePath base </> directory) of
    Left message -> pure (failure message)
    Right scope -> either failure (success . toJSON . map sourceName) <$> Files.listSourceFiles scope recursive
  ReadText path -> case (,) <$> directoryScope (scopePath base </> takeDirectory path) <*> sourcePath (takeFileName path) of
    Left message -> pure (failure message)
    Right (scope,name) -> either failure (\(Files.CapturedText contents (Files.EvidenceFingerprint fingerprint) resolved) ->
      success (object ["contents" .= contents,"fingerprint" .= fingerprint,"path" .= resolved])) <$> Files.readSourceText scope name
  other -> answerEvidence prior other

executeCapturedRead :: (EvidenceStore :> es, Blobs.BlobStorage :> es, GuestExecution :> es, Failure :> es, DhallHandling :> es)
  => CompiledEntry -> CheckedValue -> EvidenceIndex -> CheckedContract
  -> Eff es (Either [Diagnostic] (Either FetchError Value))
executeCapturedRead program (CheckedValue _ arguments) current@(EvidenceIndex (EvidenceSnapshotRef instanceRef _ _) _ _ _ _) result = do
  let refs = indexBlobs current
  output <- conversationWithBody (\(Frame bytes body) -> if Bytes.null body then decodeFrame bytes else Left "Unexpected raw body")
    program (toJSON (CapturedInvocation arguments (Text.pack "selected"))) $ \call -> case call of
      ReadBlob ref | ref `elem` refs -> do
        bytes <- Blobs.readBlobAt instanceRef ref
        pure $ either (\(FetchError message) -> (failure (Text.unpack message),Bytes.empty))
          (\raw -> (success (object []),raw)) bytes
      ReadBlob _ -> pure (failure "Blob reference is not in this captured input",Bytes.empty)
      _ -> (,Bytes.empty) <$> answerEvidence (Just current) call
  case output of
    Left problem -> pure (Right (Left problem))
    Right value -> fmap (fmap (const (Right value))) (encodeValue (contractShape result) value)

answerEvidence :: (EvidenceStore :> es, Failure :> es) => Maybe EvidenceIndex -> PluginCall -> Eff es Value
answerEvidence prior call = case call of
  ListEvidence token -> do
    checkToken token
    pure (success (toJSON (maybe [] (\(EvidenceIndex _ _ _ values _) -> Map.keys values) prior)))
  ReadEvidence token key -> do
    checkToken token
    selected <- case prior of
      Nothing -> pure Nothing
      Just index -> readCapturedEvidence index key >>= either (protocolFailure . show) pure
    pure (success (maybe (object ["tag" .= ("None" :: String)])
      (\value -> object ["tag" .= ("Some" :: String),"value" .= evidenceValue value]) selected))
  _ -> protocolFailure "Filesystem acquisition is unavailable in this invocation"
  where
    checkToken token | token == "selected" = pure ()
                     | otherwise = protocolFailure "Unknown evidence snapshot handle"

conversation :: (GuestExecution :> es, Failure :> es)
  => InvocationContext -> (ByteString -> Either String (PluginFrame call)) -> CompiledEntry -> Value
  -> (call -> Eff es Value) -> Eff es (Either FetchError Value)
conversation context decode program arguments respond = do
  exchange context (\(Frame bytes body) -> if Bytes.null body then decode bytes else Left "Unexpected raw body")
    program arguments (\call -> (,) <$> respond call <*> pure Bytes.empty)

conversationWithBody :: (GuestExecution :> es, Failure :> es)
  => (Frame -> Either String (PluginFrame call)) -> CompiledEntry -> Value
  -> (call -> Eff es (Value,ByteString)) -> Eff es (Either FetchError Value)
conversationWithBody = exchange NoCaller

exchange :: (GuestExecution :> es, Failure :> es)
  => InvocationContext -> (Frame -> Either String (PluginFrame call)) -> CompiledEntry -> Value
  -> (call -> Eff es (Value,ByteString)) -> Eff es (Either FetchError Value)
exchange context decode program arguments respond = do
  (output,ProcessExit status stderr) <- evalState (1 :: Integer) $ executeGuest (entryProgram program) (jsonFrame (encodeInvocation context program arguments)) $ \bytes -> do
    frame <- either protocolFailure pure (decode bytes)
    case frame of
      HostRequest identity call -> do
        expected <- get
        if identity /= expected then protocolFailure "Unexpected guest request ID" else put (expected + 1)
        (value,body) <- raise (respond call)
        pure (Just (Frame (encodeResponse identity value) body))
      Completed _ -> pure Nothing
  finishConversation decode output status stderr

conversationAcquisition :: (ConcurrentExecution :> es, GuestExecution :> es, Failure :> es)
  => Int -> (Frame -> Either String (PluginFrame call)) -> CompiledEntry -> Value
  -> (call -> Eff es (Value,ByteString)) -> Eff es (Either FetchError Value)
conversationAcquisition width decode program arguments respond = do
  (output,ProcessExit status stderr) <- evalState (1 :: Integer) $ executeGuest (entryProgram program) (jsonFrame (encodeInvocation NoCaller program arguments)) $ \bytes -> do
    frame <- either protocolFailure pure (decodeAcquisitionFrame width decode bytes)
    let checkId identity = do
          expected <- get
          if identity /= expected then protocolFailure "Unexpected guest request ID" else put (expected + 1)
    case frame of
      Single (HostRequest identity call) -> do
        checkId identity
        (value,body) <- raise (respond call)
        pure (Just (Frame (encodeResponse identity value) body))
      Batch requests -> do
        mapM_ (checkId . fst) requests
        replies <- raise (concurrentlyBounded width (map (respond . snd) requests))
        pure (Just (encodeBatchResponse (zip (map fst requests) replies)))
      Single (Completed _) -> pure Nothing
  finishConversation decode output status stderr

finishConversation :: Failure :> es => (Frame -> Either String (PluginFrame call))
  -> Frame -> Int -> ByteString -> Eff es (Either FetchError Value)
finishConversation decode output status stderr = do
  if status /= 0 then raiseFailure (RuntimeUnavailable (ProcessDiagnostic WaitForExit
    ("Plugin exited " ++ show status ++ ": " ++ diagnostics stderr))) else do
    frame <- either protocolFailure pure (decode output)
    case frame of
      Completed value -> case parseResult value of
        Left message -> protocolFailure message
        Right (Left message) -> pure (Left (FetchError (Text.pack message)))
        Right (Right result) -> pure (Right result)
      _ -> protocolFailure "Guest did not complete"

diagnostics :: ByteString -> String
diagnostics bytes = case Text.decodeUtf8' bytes of
  Left _ -> "Non-UTF-8 guest diagnostics"
  Right message -> unlines (takeWhile (\line -> line /= "CallStack (from HasCallStack):" &&
    line /= "HasCallStack backtrace:") (lines (Text.unpack message)))

protocolFailure :: Failure :> es => String -> Eff es a
protocolFailure message = raiseFailure (RuntimeUnavailable (ProcessDiagnostic ReadOutput message))
