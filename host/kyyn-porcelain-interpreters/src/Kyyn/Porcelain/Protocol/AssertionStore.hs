-- | Pure root-relative file adapter. Preparation needs structural loading
-- even when the target vocabulary cannot yet interpret the input.
module Kyyn.Porcelain.Protocol.AssertionStore
  ( loadStored, loadChecked, exportChecked, checkKnowledge, CheckedKnowledge, checkedKnowledge
  ) where

import Data.Bifunctor (first)
import qualified Data.ByteString as B
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Kyyn.Domain.Diagnostic (Diagnostic(..), DiagnosticLocation(..), Severity(..))
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Domain.Path (relativePath, relativeName)
import Kyyn.Domain.Root (isFactPath)
import Kyyn.Types.Assertion
import Kyyn.Types.Assertion.Value (loadValue)
import Kyyn.Types.Contract (validateDescription)

path :: Text
path = "assertions.jsonl"

problem :: Text -> Integer -> Text -> Diagnostic
problem code line message = Diagnostic Error code message (Just (SourceLocation path line 1))

loadStored :: FileTree -> Either [Diagnostic] Knowledge
loadStored tree
  | any (isFactPath . fst) entries = Left [problem "assertion.layout" 1 "Remove the residual facts tree"]
  | otherwise = case [b | (p,b) <- entries, relativeName p == T.unpack path] of
      [bytes] -> decodeFile bytes
      _ -> Left [problem "assertion.missing" 1 "Required assertion file is absent"]
  where entries = files tree

decodeFile :: B.ByteString -> Either [Diagnostic] Knowledge
decodeFile bytes = do
  let rows = zip [1..] (B.split 10 bytes)
      terminated = B.null bytes || B.last bytes == 10
      content = if terminated && not (null rows) then init rows else rows
      finalLine = toInteger (length content)
      parse (i,b) = case parseRow (if i == 1 then stripBOM b else b) of
        Left err -> Left [problem "assertion.invalid" i err]
        Right x -> Right (x,i,b)
  parsed <- traverse parse content
  let ordered = sortOn (\(x,_,_) -> x) parsed
      duplicates =
        [problem "assertion.duplicate" j ("Duplicate assertion on lines " <> number i <> " and " <> number j)
        | ((x,i,_),(y,j,_)) <- zip ordered (drop 1 ordered), x == y]
      corrections =
        [problem "assertion.canonical" i
           ("Expected at line " <> number dest <> " followed by LF: " <> decodeUtf8 expected)
        | (dest,(x,i,b)) <- zip [1..] ordered, let expected = rowBytes x
        , dest /= i || b /= expected || (not terminated && i == finalLine)]
  case duplicates ++ corrections of
    [] -> first (\err -> [problem "assertion.invalid" 1 err]) (knowledge [x | (x,_,_) <- ordered])
    issues -> Left issues
  where
    number = T.pack . show
    stripBOM b = maybe b id (B.stripPrefix (B.pack [239,187,191]) b)

-- Retain the checked descriptors so exporting against another vocabulary
-- cannot accidentally launder a previous structural check.
data CheckedKnowledge = CheckedKnowledge (Map.Map AttributeId Descriptor) Knowledge

checkedKnowledge :: CheckedKnowledge -> Knowledge
checkedKnowledge (CheckedKnowledge _ k) = k

loadChecked :: [Descriptor] -> FileTree -> Either [Diagnostic] CheckedKnowledge
loadChecked ds tree = loadStored tree >>= checkKnowledge ds

checkKnowledge :: [Descriptor] -> Knowledge -> Either [Diagnostic] CheckedKnowledge
checkKnowledge ds k = do
  let vocabulary = Map.fromList [(a,d) | d@(Descriptor a _ _) <- ds]
      rows = assertions k
      check i (Assertion e a v) previous =
        let reject msg = Left [problem "assertion.contract" i (entityKey e <> " / " <> attributeKey a <> ": " <> msg)]
        in case Map.lookup a vocabulary of
          Nothing -> reject "undeclared attribute"
          Just (Descriptor _ card desc)
            | card == One && previous == Just (e,a) -> reject "multiple values for One"
            | otherwise -> either reject (const (Right ())) (loadValue desc v)
  if Map.size vocabulary /= length ds
    then Left [problem "attribute.duplicate" 1 "Duplicate attribute ID"]
    else mapM_ (\(Descriptor _ _ desc) -> first (\msg -> [problem "attribute.invalid" 1 msg])
               (validateDescription desc)) ds
  sequence_ (zipWith3 check [1..] rows (Nothing : [Just (e,a) | Assertion e a _ <- rows]))
  pure (CheckedKnowledge vocabulary k)

-- Return just the data subtree. The caller composes it with the other root files.
exportChecked :: CheckedKnowledge -> Either [Diagnostic] FileTree
exportChecked (CheckedKnowledge _ k) = first (\e -> [problem "assertion.layout" 1 (T.pack e)]) $ do
  p <- relativePath (T.unpack path)
  fileTree [(p, B.concat [rowBytes x <> "\n" | x <- assertions k])]
