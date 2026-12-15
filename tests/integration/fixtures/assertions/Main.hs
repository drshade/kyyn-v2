-- Compiled with the actual generated bindings. The schema contains an
-- unqueried product whose contract must also hold before validation.
module Main where

import qualified Data.Aeson as J
import Data.Text (Text)
import qualified Data.List.NonEmpty as NE
import Kyyn.Schema
import System.Environment (getArgs)
import qualified Kyyn.Runtime.Bindings as Runtime
import Kyyn.Validation
import KyynQueryBindings
import qualified Kyyn.Runtime.AssertionQuery as R
import qualified Kyyn.Runtime.Json as W
import Kyyn.Runtime.Transport

data Payee = Payee Text EntityId

payee :: EntityId -> Projection Payee
payee e = Payee <$> require e name <*> require e manager

validate :: Root -> ValidationReport
validate root = ValidationReport (runQueryOn root checks)
  where
    checks = having rolesOf "approved" >>= fmap concat . traverse inspect
    inspect e = do
      answer <- project (payee e)
      pure [Diagnostic Error "payee.missing" "Missing payee input"
              (Just (AssertionLocation (entityKey s) (attributeKey a) Nothing))
           | Left missing <- [answer], Missing s a <- NE.toList missing]

query :: Text -> Query [Text]
query key = do
  let e = either (error . show) id (entityId key)
  selected <- having rolesOf "approved"
  tags <- values e rolesOf
  found <- lookupOne e name
  repeated <- if e `elem` selected then lookupOne e name else pure Nothing
  pure (map entityKey selected ++ tags ++ [x | Just x <- [found,repeated]])

main :: IO ()
main = withTransport $ \t -> do
  v <- J.eitherDecodeFileStrict "runtime/vocabulary.json" >>= either fail pure
  raw <- readJson t >>= either fail pure . W.parseValue
  args <- getArgs
  let forged = either (error . show) id (Runtime.bind (attribute "stale" :: AttributeDecl 'One Text))
      broken root = runQueryOn root (subjects forged) `seq` ValidationReport []
      validator = if args == ["stale"] then broken else validate
      handles = [R.Handle name,R.Handle manager,R.Handle rolesOf,R.Handle addresses]
      result = do
        report <- R.validateRoot v handles validator raw
        answer <- R.executeQuery v handles W.textCodec (W.listCodec W.textCodec) query raw (J.String "acme")
        pure (W.record [("report",report),("answer",answer)])
  writeValue t (either (W.encodeWith W.stringCodec) id result)
