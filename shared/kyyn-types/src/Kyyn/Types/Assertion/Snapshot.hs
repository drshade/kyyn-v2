{-# LANGUAGE OverloadedStrings #-}
-- | Structural wire snapshots have no source lines or application dependency.
module Kyyn.Types.Assertion.Snapshot
  ( snapshotValue, parseSnapshot, contractIssues, ReadAccess(..), accessValue ) where

import Control.Monad (unless)
import qualified Data.Aeson as J
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as T
import Kyyn.Types.Assertion
import Kyyn.Types.Assertion.Value (loadValue)
import Kyyn.Types.Vocabulary (Vocabulary, attributes)
import Kyyn.Types.Wire (parseWire)

snapshotValue :: Knowledge -> Either String J.Value
snapshotValue = fmap J.toJSON . traverse (parseWire . rowBytes) . assertions

parseSnapshot :: J.Value -> Either Text Knowledge
parseSnapshot (J.Array xs) = do
  rows <- traverse parseTriple (toList xs)
  k <- knowledge rows
  unless (rows == assertions k) (Left "unordered assertions")
  pure k
parseSnapshot _ = Left "expected assertion array"

-- File input keeps original lines even when reporting order corrections.
contractIssues :: Vocabulary -> [(Integer,Assertion)] -> [(Integer,Text)]
contractIssues vocabulary rows = concat (zipWith check rows previous)
  where
    byId = [(a,d) | (_,d@(Descriptor a _ _)) <- attributes vocabulary]
    previous = Nothing : [Just (e,a) | (_,Assertion e a _) <- rows]
    check (i,Assertion e a v) prior =
      let reject msg = (i,entityKey e <> " / " <> attributeKey a <> ": " <> msg)
      in case lookup a byId of
        Nothing -> [reject "undeclared attribute"]
        Just (Descriptor _ card desc) ->
          [reject "multiple values for One" | card == One && prior == Just (e,a)] ++
          [reject msg | Left msg <- [loadValue desc v]]

data ReadAccess = AttributeRead AttributeId | SubjectRead EntityId AttributeId deriving (Eq,Show)

accessValue :: ReadAccess -> J.Value
accessValue (AttributeRead a) = J.object ["tag" J..= T.pack "Attribute","attribute" J..= attributeKey a]
accessValue (SubjectRead e a) = J.object ["tag" J..= T.pack "Subject","entity" J..= entityKey e,"attribute" J..= attributeKey a]
