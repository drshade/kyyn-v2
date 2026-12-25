{-# LANGUAGE DataKinds, GADTs, TypeApplications #-}
module ToolBrokerTests (toolBrokerTests) where

import Kyyn.Types.Caller (Caller(Anonymous))
import Control.Monad (unless, forM_)
import Data.List (isInfixOf)
import Data.Aeson (Value, object, (.=), encode, toJSON)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import qualified Kyyn.Plumbing.Protocol.Frame as Wire
import Effectful (Eff, runPureEff)
import Effectful.Dispatch.Dynamic (interpret, reinterpret, localSeqUnlift)
import Effectful.State.Static.Local (runState, modify)
import GuestFixture (fixtureProgram, fixtureTool, fixtureConnector, fixtureText)
import Kyyn.Domain.CompiledEntry (CompiledConnector(..))
import qualified Kyyn.Types.Guest as G
import qualified Kyyn.Types.Contract as D
import Kyyn.Domain.Contract (checkContract, contractId)
import Kyyn.Domain.Evidence
import Kyyn.Domain.EvidenceIndex (EvidenceIndex(EvidenceIndex))
import qualified Kyyn.Domain.EvidenceIndex as Index
import Kyyn.Domain.Plugin
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution(..))
import Kyyn.Plumbing.Capability.Judgement (Judgement)
import Kyyn.Plumbing.Capability.ModelTurn (ModelTurn)
import Kyyn.Plumbing.Capability.ProcessExecution (ProcessExit(..))
import Kyyn.Plumbing.Interpreter.Failure (runFailure)
import Kyyn.Domain.PreparedPlugin
import Kyyn.Porcelain.Capability.PluginRead (PluginRead(..))
import Kyyn.Porcelain.Capability.EvidenceStore (EvidenceStore)
import Kyyn.Porcelain.Protocol.ToolBroker (executeToolProgram)

toolBrokerTests :: IO ()
toolBrokerTests = do
  let contract = either (error . show) id (checkContract fixtureText (SchemaMetadata [] []))
      storedContract = either (error . show) id (checkContract
        (D.ScalarDescription (D.TypeIdentity "text" "Previous" "Text" []) D.TextScalar "Text" []) (SchemaMetadata [] []))
      plugin = either error id (pluginName "files")
      instanceName = either error id (connectorName "documents")
      binding = either error id (bindingName "documents")
      kind = either error id (connectorTypeName "Folder")
      methodNameValue = either error id (methodName "content")
      program = fixtureProgram "not executed"
      attached = fixtureConnector program "files" "Folder"
        (G.SourceEntries (G.Invocation "configure" contract)
          (G.Invocation "acquire" (G.StatelessContracts contract Nothing contract)) Nothing
          [G.CapturedEntry "content" "Read" (G.Invocation "content" (G.CapturedContracts contract contract contract))])
      (acquire,configure,readContent) = case attached of
        CompiledSource _ _ acquisition configuration _ [(_,content)] -> (acquisition,configuration,content)
        _ -> error "Expected source fixture with one method"
      method = PreparedMethod methodNameValue "Read" contract contract readContent
      connector = PreparedConnector kind contract contract configure acquire [method] Nothing Nothing Nothing Nothing
      plugins = [PreparedPlugin (PreparedPackage plugin (PackageIdentity "package") [connector])
        [ConfiguredConnector instanceName binding connector (CheckedValue (contractId contract) (string "config"))]]
      snapshot = EvidenceSnapshotRef (ConnectorInstanceRef plugin "documents")
        (EvidenceProducer (PackageIdentity "previous-source") (contractId storedContract)) (FetchId "captured")
      captured = EvidenceIndex snapshot (FetchSummary (FetchId "captured") "2026-10-07" 1 0 0 Nothing) storedContract mempty Nothing
      recordReads :: Eff (PluginRead : es) a -> Eff es (a,Int)
      recordReads = reinterpret (runState (0 :: Int)) $ \_ operation -> case operation of
        LoadCapturedInput {} -> error "Recipe input was reread from latest instead of its pinned capture"
        ResolveCapturedBlobs {} -> error "Internal broker resolved surface paths"
        ExecuteCapturedMethod actual _ _ -> do
          unless (actual == captured { Index.payloadContract = contract }) (error "Captured evidence changed between reads")
          modify @Int (+ 1)
          pure (Right (Right (CheckedValue (contractId contract) (string "old contents"))))
      result = runPureEff . runFailure . noModel . noJudgement . noEvidence . recordReads . runConversation $
        executeToolProgram Anonymous (fixtureTool program contract) plugins Nothing [captured] (string "input")
  case result of
    Right (Right value,2) | value == string "completed" -> pure ()
    other -> fail ("Pinned conversation failed: " ++ show other)
  let source = ["plugin" .= string "files","connectorType" .= string "Folder","instance" .= string "documents",
                "method" .= string "content","input" .= string "one"]
      forbidden =
        [ ("flow","observe",object ["summary" .= object ["tag" .= string "Null"],"operation" .= object ["tag" .= string "None"]],"flow/observe is only available")
        , ("flow-control","inspect",object ["id" .= string "child","outputContract" .= fixtureText],"flow-control is only available")
        , ("flow-journal","initialise",object ["namespace" .= string "test","revision" .= string "1"],"flow-journal is only available")
        , ("plugin","query",object (source ++ ["inputContract" .= fixtureText,"outputContract" .= fixtureText]),"Live queries are only available")
        ] ++ [(capability,operation,object source,"Unsupported tool capability or method") |
              (capability,operation) <- [("plugin","acquire"),("plugin","deliver"),("tool","execute"),("evolution","accept")]]
  forM_ forbidden $ \(capability,operation,args,expected) -> do
    let refused = runPureEff . runFailure . noModel . noJudgement . noEvidence . noReads
          . forbiddenConversation capability operation args $
            executeToolProgram Anonymous (fixtureTool program contract) plugins Nothing [captured] (string "input")
    case refused of
      Left diagnostics | isInfixOf expected (show diagnostics) -> pure ()
      other -> fail ("Unexpected broker response to " ++ capability ++ "/" ++ operation ++ ": " ++ show other)
  putStrLn "Tool broker uses supplied evidence captures for every read without loading latest."
  where string :: String -> Value
        string = toJSON

runConversation :: Eff (GuestExecution : es) a -> Eff es a
runConversation = interpret $ \env operation -> case operation of
  ExecuteCompiled {} -> error "Unexpected one-shot execution"
  ExecuteGuest _ _ respond -> localSeqUnlift env $ \unlift -> do
    mapM_ (unlift . respond . Wire.jsonFrame . frame) ["1","2"]
    pure (Wire.jsonFrame (Lazy.toStrict (encode (object ["tag" .= ("Completed" :: String),
      "result" .= object ["tag" .= ("Right" :: String),"value" .= ("completed" :: String)]]))), ProcessExit 0 "")
  where
    frame :: String -> ByteString
    frame ident = Lazy.toStrict (encode (object ["tag" .= ("HostRequest" :: String),"id" .= ident,
      "capability" .= ("plugin" :: String),"method" .= ("read" :: String),"arguments" .= object
      ["plugin" .= ("files" :: String),"connectorType" .= ("Folder" :: String),"instance" .= ("documents" :: String),
       "method" .= ("content" :: String),"input" .= ("one" :: String)]]))

noReads :: Eff (PluginRead : es) a -> Eff es a
noReads = interpret $ \_ _ -> error "Unexpected plugin read"

noModel :: Eff (ModelTurn : es) a -> Eff es a
noModel = interpret $ \_ _ -> error "Unexpected model call"
noJudgement :: Eff (Judgement : es) a -> Eff es a
noJudgement = interpret $ \_ _ -> error "Unexpected judgement call"

noEvidence :: Eff (EvidenceStore : es) a -> Eff es a
noEvidence = interpret $ \_ _ -> error "Captured method fixture unexpectedly read payloads"

forbiddenConversation :: String -> String -> Value -> Eff (GuestExecution : es) a -> Eff es a
forbiddenConversation capability operation args = interpret $ \env request -> case request of
  ExecuteCompiled {} -> error "Unexpected one-shot execution"
  ExecuteGuest _ _ respond -> localSeqUnlift env $ \unlift -> do
    _ <- unlift (respond (Wire.jsonFrame (Lazy.toStrict (encode (object
      ["tag" .= ("HostRequest" :: String), "id" .= ("1" :: String),
       "capability" .= capability, "method" .= operation, "arguments" .= args])))))
    error "Forbidden request was acknowledged"
