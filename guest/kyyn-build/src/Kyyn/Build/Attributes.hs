{-# LANGUAGE OverloadedStrings #-}
-- | Generate only from qualified references accepted by the manifest parser.
module Kyyn.Build.Attributes (schemaEntry, queryBindings, monomorphic) where

import Control.Monad (forM_)
import Data.List (nub, intercalate)
import qualified Data.Text as T
import Kyyn.Build.Manifest
import Kyyn.Build.Reification (expandSynonyms)
import Kyyn.Types.Vocabulary (bindingName, queryExports)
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
