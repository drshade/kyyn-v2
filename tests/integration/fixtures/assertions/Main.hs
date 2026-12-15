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
import qualified Kyyn.Workspace.Target as T
import Kyyn.Workspace.FactEdits
import qualified Kyyn.Runtime.AssertionEvolution as E
import Kyyn.Runtime.TargetEvolution (definitionBinding)
import Kyyn.Recipe (RecipeProposal(..),ProposedStep(..))
import Kyyn.Evolution (Rationale(..),Declaration(..), Subject(AttributeBinding), withSources, edit, zoom, facts, openRecipe)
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
      result | args == ["evolve"] = E.executeEvolution v handles [] workspaceReason evolution raw
             | args == ["recipe"] = do
                 let state = either (error . show) id (Runtime.recipeType @Text "Data.Text.Text")
                     binding = definitionBinding (openRecipe state "Approve")
                     proposal = RecipeProposal [ProposedStep (why "Reclassify")
                       [Edit_rolesOf (Retract acme "approved"), Edit_rolesOf (Assert acme "supplier"),
                        Withdraw_name acme]] "done"
                     codec = proposalCodec W.textCodec
                 frozen <- W.decodeWith codec (W.encodeWith codec proposal)
                 E.executeEvolution v handles [binding] workspaceReason
                   (E.recipeEvolution "review" state (applyProposal (why "Record completion") frozen)) raw
             | otherwise = do
        report <- R.validateRoot v handles validator raw
        answer <- R.executeQuery v handles W.textCodec (W.listCodec W.textCodec) query raw (J.String "acme")
        pure (W.record [("report",report),("answer",answer)])
  writeValue t (either (W.encodeWith W.stringCodec) id result)

why :: Text -> Rationale
why x = Rationale x []

workspaceReason :: Rationale
workspaceReason = why "Workspace"

acme :: EntityId
acme = either (error . show) id (entityId "acme")

evolution :: E.Evolution Root
evolution = E.prepareWith preparation $ \old ->
  edit (why "Rename") (zoom facts $ do
    T.assert acme name "New"
    x <- T.queryEdit (lookupOne acme name)
    T.assert acme rolesOf (maybe "missing" id x)) <>
  edit (why "Restore") (zoom facts $ do
    T.withdrawOne acme name
    mapM_ (\(e,x) -> T.assert e name x) old) <>
  edit (why "No net change") (zoom facts $ T.assert acme rolesOf "temp" >> T.retract acme rolesOf "temp")
  where
    preparation = do
      old <- T.readAttributeValues @Text "old"
      withSources [Remove (AttributeBinding "Schema.old"), Add (AttributeBinding "Schema.name")] $
        T.migrateAttribute @Text (why "Move names") "old" name (\_ -> Right)
      pure old
