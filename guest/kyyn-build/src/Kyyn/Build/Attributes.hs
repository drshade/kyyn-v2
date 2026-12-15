{-# LANGUAGE OverloadedStrings #-}
-- | Generate only from qualified references accepted by the manifest parser.
module Kyyn.Build.Attributes (schemaEntry, runtimeVocabulary, queryBindings, targetBindings, proposalBindings, monomorphic) where

import Control.Monad (forM_)
import Data.List (nub, intercalate)
import qualified Data.Text as T
import Kyyn.Build.Manifest (Reference, referenceModule, referenceName)
import Kyyn.Build.Reification (expandSynonyms)
import Kyyn.Types.Contract (fingerprint)
import Kyyn.Types.Vocabulary (vocabularyId, bindingName, queryExports, editExports, Vocabulary, attributes)
import Kyyn.Types.Assertion (Descriptor(..), Cardinality(..))
import Language.Haskell.TH

-- Refuse polymorphic exports before a use site can instantiate or default them.
-- The fully applied AttributeDecl type and Contract instance are checked by bind.
monomorphic :: [Name] -> Q [Dec]
monomorphic exports = do
  forM_ exports $ \name -> do
    ty <- reifyType name >>= expandSynonyms
    case ty of
      ForallT (_:_) _ _ -> reject name
      ForallT _ (_:_) _ -> reject name
      ForallVisT {} -> reject name
      _ -> pure ()
  pure []
  where reject name = fail ("Attribute declaration must be monomorphic: " ++ show name)

imports :: [Reference] -> [String]
imports refs = map (("import qualified " ++) . T.unpack) (nub (map referenceModule refs))

schemaEntry :: FilePath -> [Reference] -> Reference -> String
schemaEntry output refs annotations = unlines $
  ["{-# LANGUAGE TemplateHaskell #-}",
   "module KyynGuestSchemaEntry where",
   "import qualified Kyyn.Build.Attributes as Build",
   "import qualified Kyyn.Runtime.Bindings as Runtime",
   "import qualified Kyyn.Types.Vocabulary as V",
   "import qualified Data.Aeson as Json",
   "import qualified Data.ByteString.Lazy as Bytes"] ++ imports (annotations:refs) ++
  ["$(Build.monomorphic [" ++ intercalate "," ["'" ++ name | name <- names] ++ "])",
   "main :: IO ()",
   "main = case sequence [" ++ intercalate "," entries ++ "] >>= V.checkVocabulary " ++ meta ++ " of",
   "  Left problem -> fail (show problem)",
   "  Right checked -> Bytes.writeFile " ++ show output ++ " (Json.encode checked)"]
  where
    names = map (T.unpack . referenceName) refs
    meta = T.unpack (referenceName annotations)
    entries = ["either (Left . (" ++ show (name ++ ": ") ++ " <>)) " ++
               "(\\h -> Right (" ++ show name ++ ", Runtime.descriptor h)) (Runtime.bind " ++ name ++ ")"
              | name <- names]

queryBindings :: [Reference] -> String
queryBindings refs = unlines $
  ["{-# OPTIONS_GHC -Wno-missing-signatures #-}",
   "module KyynQueryBindings (" ++ intercalate ", " (api ++ map (T.unpack . bindingName . referenceName) refs) ++ ") where",
   "import Kyyn.Runtime.AssertionQuery (" ++ intercalate ", " api ++ ")",
   "import qualified Prelude as P",
   "import qualified Kyyn.Runtime.Bindings as Runtime"] ++ imports refs ++
  concat [["-- | Checked attribute declared by " ++ name ++ ".",
           T.unpack (bindingName ref) ++ " = P.either (P.error P.. P.show) P.id (Runtime.bind " ++ name ++ ")"]
          | ref <- map referenceName refs, let name = T.unpack ref]
  where api = ["Root","Query","Projection","Missing(..)"] ++ map T.unpack queryExports

targetBindings :: String
targetBindings = unlines
  ["module Kyyn.Workspace.Target (module KyynQueryBindings, " ++ api ++ ") where",
   "import KyynQueryBindings", "import qualified Kyyn.Schema",
   "import Kyyn.Runtime.AssertionEvolution (" ++ api ++ ")"]
  where api = intercalate ", " (map T.unpack editExports)

proposalBindings :: Vocabulary -> String
proposalBindings v = unlines $
  ["{-# LANGUAGE TemplateHaskell #-}",
   "module Kyyn.Workspace.AssertionEdits (RootEdit(..), applyRootEdit, proposalCodec, applyProposal, AssertionEdit(..)) where",
   "import qualified KyynQueryBindings as Fields",
   "import Kyyn.Build.Edits (attributeEdits)",
   "import qualified Kyyn.Edit as Edit",
   "import qualified Kyyn.Schema as Schema",
   "import qualified Kyyn.Runtime.AssertionEvolution as Proposal",
   "import Kyyn.Runtime.AssertionEvolution (AssertionEdit(..))",
   "import qualified Kyyn.Runtime.Bindings as Runtime",
   "import qualified Kyyn.Runtime.Proposal as Codec",
   "import Kyyn.Runtime.Json (Codec(..))",
   "import Kyyn.Recipe (RecipeProposal(..), ProposedStep(..), RecipeEvolution, recipeEdit, editAssertions, putRecipeState)",
   "import Kyyn.Evolution (Rationale)",
   "withdrawSelected h e = Proposal.withdrawOne e h",
   "$(attributeEdits ''Fields.Root [" ++ intercalate "," handles ++ "])",
   "applyProposal :: Rationale -> RecipeProposal RootEdit state -> RecipeEvolution Fields.Root state",
   "applyProposal reason (RecipeProposal steps state) = foldMap apply steps <> recipeEdit reason (putRecipeState state)",
   "  where apply (ProposedStep why edits) = recipeEdit why (editAssertions (mapM_ applyRootEdit edits))",
   "proposalCodec :: Codec state -> Codec (RecipeProposal RootEdit state)"] ++
  if null handles then ["proposalCodec = Codec.stateOnlyProposalCodec"]
  else ["proposalCodec = Codec.recipeProposalCodec (either (error . show) id (Runtime.contractCodec @RootEdit))"]
  where
    handles = ["('Fields." ++ T.unpack (bindingName name) ++ "," ++ show (card == One) ++ ")"
              | (name,Descriptor _ card _) <- attributes v]

-- The installed guest has no build tree. Reconstruct the selected vocabulary
-- from the very handles used for execution and pin it to the inspected identity.
runtimeVocabulary :: Reference -> Vocabulary -> String
runtimeVocabulary annotations checked = unlines $
  ["module KyynGuestVocabulary (vocabulary, handles) where",
   "import qualified KyynQueryBindings as Fields",
   "import Kyyn.Runtime.AssertionQuery (CheckedHandle(..))",
   "import Kyyn.Runtime.Bindings (descriptor)",
   "import Kyyn.Types.Contract (fingerprint)",
   "import Kyyn.Types.Vocabulary (Vocabulary, vocabularyId, checkVocabulary)"] ++ imports [annotations] ++
  ["handles :: [CheckedHandle]",
   "handles = [" ++ intercalate "," ["Handle " ++ h | (_,h) <- selected] ++ "]",
   "vocabulary :: Either String Vocabulary",
   "vocabulary = do",
   "  v <- either (Left . show) Right (checkVocabulary " ++ T.unpack (referenceName annotations) ++
      " [" ++ intercalate "," ["(" ++ show n ++ ", descriptor " ++ h ++ ")" | (n,h) <- selected] ++ "])",
   "  if fingerprint (vocabularyId v) == " ++ show (fingerprint (vocabularyId checked)) ++
     " then Right v else Left \"Vocabulary changed since inspection\""]
  where selected = [(name,"Fields." ++ T.unpack (bindingName name)) | (name,_) <- attributes checked]
