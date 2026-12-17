{-# LANGUAGE GADTs, LambdaCase #-}
module Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Aeson (Key, Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.DataType (Shape(..), ScalarKind(..))
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FileTree (files, fileTree)
import Kyyn.Domain.Git (gitRevision, revisionName)
import Kyyn.Domain.Path (relativePath, relativeName)
import Kyyn.Types.Mandate (principal, principalKey)
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Domain.Workspace
import Kyyn.Domain.Recipe (recipeId, RecipeId(..))
import qualified Kyyn.Plumbing.Capability.DhallHandling as Dhall
import Kyyn.Porcelain.Capability.WorkspaceSnapshotCodec (WorkspaceSnapshotCodec(..))

runWorkspaceSnapshotCodec :: Dhall.DhallHandling :> es => Eff (WorkspaceSnapshotCodec : es) a -> Eff es a
runWorkspaceSnapshotCodec = interpret $ \_ -> \case
  ReadWorkspaceSnapshot tree -> runExceptT $ do
    path <- checked (relativePath "manifest.dhall")
    bytes <- checked (maybe (Left "Missing manifest.dhall") Right (lookup path (files tree)))
    source <- checked (either (Left . show) Right (Text.decodeUtf8' bytes))
    -- Keep the original kind type for ordinary workspaces. An assertion
    -- proposal carries its own originator and has no recipe or code variant.
    (_,raw) <- ExceptT (Dhall.inferValue source)
    WorkspaceManifest actor _ _ _ _ selected <- checked (parseManifest raw)
    decoded <- ExceptT (fmap (either (Left . (errorDiagnostic "workspace.manifest"
      "Invalid workspace manifest fields or acceptance identity." :)) Right)
      (Dhall.decodeValue (manifestShape actor selected) source))
    manifest <- checked (parseManifest decoded)
    checked (projectWorkspace manifest tree)
  EncodeWorkspaceSnapshot (WorkspaceSnapshot manifest@(WorkspaceManifest acceptor revision name explanation state kind) target change notes) -> runExceptT $ do
    encoded <- ExceptT (Dhall.encodeValue (manifestShape acceptor kind) (object $
      [ "before" .= object ["revision" .= revisionName revision]
      , "name" .= name, "explanation" .= explanation, "state" .= object ["tag" .= show state]
      , "kind" .= case kind of
          AssertionOnly who -> object ["tag" .= ("AssertionOnly" :: String), "value" .= principalKey who]
          AdHoc -> object ["tag" .= ("AdHoc" :: String)]
          RecipeBased (RecipeId ident) -> object ["tag" .= ("RecipeBased" :: String), "value" .= ident]
      ] <> case acceptor of
        Just LocalOperator -> ["acceptedBy" .= object ["tag" .= ("Operator" :: String)]]
        Just (Impersonate who) -> ["acceptedBy" .= object ["tag" .= ("Principal" :: String),"value" .= principalKey who]]
        _ -> []))
    manifestPath <- checked (relativePath "manifest.dhall")
    entries <- checked (traverse (\(pathName,bytes) -> (,bytes) <$> relativePath pathName)
      [(prefix ++ relativeName path,bytes) | (prefix,tree) <-
        [("target/",target),("change/",change),("notes/",notes)], (path,bytes) <- files tree])
    tree <- checked (fileTree ((manifestPath,Text.encodeUtf8 encoded) : entries))
    _ <- checked (projectWorkspace manifest tree)
    pure tree

manifestShape :: Maybe LocalCaller -> EvolutionKind -> Shape
manifestShape actor kind = Record $
  [ ("before", Record [("revision", Scalar TextScalar)])
  , ("name", Scalar TextScalar)
  , ("explanation", Scalar TextScalar)
  , ("state", Union [("Draft", Nothing), ("Ready", Nothing), ("Accepted", Nothing)])
  , ("kind", Union (case kind of
      AssertionOnly _ -> [("AssertionOnly", Just (Scalar TextScalar))]
      _ -> [("AdHoc", Nothing), ("RecipeBased", Just (Scalar TextScalar))]))
  ] ++ [("acceptedBy",Union [("Operator",Nothing),("Principal",Just (Scalar TextScalar))]) | actor /= Nothing]

parseManifest :: Value -> Either String WorkspaceManifest
parseManifest value = do
  before <- field "before" value
  revision <- field "revision" before >>= string >>= gitRevision
  name <- field "name" value >>= string
  explanation <- field "explanation" value >>= string
  state <- field "state" value >>= field "tag" >>= string >>= \tag -> case tag of
    "Draft" -> Right Draft
    "Ready" -> Right Ready
    "Accepted" -> Right Accepted
    _ -> Left "Unknown evolution state"
  selected <- field "kind" value
  kind <- field "tag" selected >>= string >>= \tag -> case tag of
    "AdHoc" -> Right AdHoc
    "AssertionOnly" -> AssertionOnly <$> (field "value" selected >>= string >>= either (Left . Text.unpack) Right . principal . Text.pack)
    "RecipeBased" -> RecipeBased <$> (field "value" selected >>= string >>= recipeId)
    _ -> Left "Unknown evolution kind"
  acceptor <- case field "acceptedBy" value of
    Left _ -> Right Nothing
    Right _ | state /= Accepted -> Left "Only an accepted evolution may carry an accepting identity"
    Right actor -> case field "tag" actor >>= string of
      Right "Operator" -> Right (Just LocalOperator)
      Right "Principal" -> Just . Impersonate <$> (field "value" actor >>= string >>= either (Left . Text.unpack) Right . principal . Text.pack)
      _ -> Left "Invalid acceptance identity"
  pure (WorkspaceManifest acceptor revision name explanation state kind)
  where
    field :: Key -> Value -> Either String Value
    field key (Object fields) = maybe (Left "Missing workspace manifest field") Right (Keys.lookup key fields)
    field _ _ = Left "Expected workspace manifest record"
    string (String text) = Right (Text.unpack text)
    string _ = Left "Expected workspace manifest text"

checked :: Either String a -> ExceptT [Diagnostic] (Eff es) a
checked = either (throwE . pure . errorDiagnostic "workspace.read") pure
