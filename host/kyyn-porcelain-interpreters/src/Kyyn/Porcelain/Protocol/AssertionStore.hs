-- | Pure root-relative file adapter. Preparation needs structural loading
-- even when the target vocabulary cannot yet interpret the input.
module Kyyn.Porcelain.Protocol.AssertionStore
  ( legacyLayout, decodeSnapshot, encodeSnapshot, loadStored, loadChecked, exportChecked, checkKnowledge, CheckedKnowledge, checkedKnowledge
  ) where

import Data.Bifunctor (first)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as Lines
import Data.List (sortOn, groupBy)
import Data.Aeson (Value)
import Kyyn.Domain.Vocabulary (CheckedVocabulary, vocabularyId)
import qualified Kyyn.Domain.Vocabulary as V
import qualified Data.Text as T
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8)
import Kyyn.Domain.Diagnostic (Diagnostic(..), DiagnosticLocation(..), Severity(..))
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Domain.Path (relativePath, relativeName)
import Data.List (isPrefixOf)
import Kyyn.Types.Assertion hiding (Value)
import Kyyn.Types.Assertion.Snapshot
import Kyyn.Types.Contract (ContractId)

path :: Text
path = "assertions.jsonl"

problem :: Text -> Integer -> Text -> Diagnostic
problem code line message = Diagnostic Error code message (Just (SourceLocation path line 1))

legacyLayout :: String
legacyLayout = "Found the old root/facts tree. Convert the KB by hand before removing it. See ‘Convert an existing KB’ in kyyn-v2 guide."

loadStored :: FileTree -> Either [Diagnostic] Knowledge
loadStored = loadRows (const [])

type Located = (Integer, Assertion)

loadRows :: ([Located] -> [Diagnostic]) -> FileTree -> Either [Diagnostic] Knowledge
loadRows validate tree
  | any (residual . relativeName . fst) entries = Left [problem "assertion.layout" 1 (T.pack legacyLayout)]
  | otherwise = case [b | (p,b) <- entries, relativeName p == T.unpack path] of
      [bytes] -> decodeFile validate bytes
      _ -> Left [problem "assertion.missing" 1 "Required assertion file is absent"]
  where
    entries = files tree
    residual name = name == "facts" || "facts/" `isPrefixOf` name

decodeFile :: ([Located] -> [Diagnostic]) -> B.ByteString -> Either [Diagnostic] Knowledge
decodeFile validate bytes =
  case malformed ++ duplicates ++ corrections ++ validate located of
    [] -> first (\err -> [problem "assertion.invalid" 1 err]) (knowledge (map snd located))
    issues -> Left issues
  where
    terminated = B.null bytes || B.last bytes == 10
    content = Lines.lines bytes
    finalLine = toInteger (length content)
    parsed = [(i,b,parseRow (if i == 1 then stripBOM b else b)) | (i,b) <- zip [1..] content]
    malformed = [problem "assertion.invalid" i err | (i,_,Left err) <- parsed]
    ordered = sortOn key [(x,i,b) | (i,b,Right x) <- parsed]
    key (x,_,_) = x
    groups = groupBy (\a b -> key a == key b) ordered
    unique = [r | r:_ <- groups]
    located = [(i,x) | (x,i,_) <- unique]
    duplicates =
      [problem "assertion.duplicate" j ("Duplicate assertion on lines " <> number i <> " and " <> number j)
      | (_,i,_):rest <- groups, (_,j,_) <- rest]
    -- Keep original locations for diagnostics. With malformed rows the
    -- destination can only describe the decodable subset of the input.
    suffix = if null malformed then "" else " among decodable rows"
    corrections =
      [problem "assertion.canonical" i
         ("Expected at line " <> number dest <> suffix <> " followed by LF: " <> decodeUtf8 expected)
      | (dest,(x,i,b)) <- zip [1..] unique, let expected = rowBytes x
      , dest /= i || b /= expected || (not terminated && i == finalLine)]
    number = T.pack . show
    stripBOM b = maybe b id (B.stripPrefix (B.pack [239,187,191]) b)

data CheckedKnowledge = CheckedKnowledge ContractId Knowledge

checkedKnowledge :: CheckedKnowledge -> Knowledge
checkedKnowledge (CheckedKnowledge _ k) = k

loadChecked :: CheckedVocabulary -> FileTree -> Either [Diagnostic] CheckedKnowledge
loadChecked vocabulary tree =
  CheckedKnowledge (vocabularyId vocabulary) <$> loadRows (contractProblems vocabulary) tree

checkKnowledge :: CheckedVocabulary -> Knowledge -> Either [Diagnostic] CheckedKnowledge
checkKnowledge vocabulary k =
  case contractProblems vocabulary (zip [1..] (assertions k)) of
    [] -> Right (CheckedKnowledge (vocabularyId vocabulary) k)
    issues -> Left issues

contractProblems :: CheckedVocabulary -> [Located] -> [Diagnostic]
contractProblems vocabulary rows =
  [problem "assertion.contract" i msg | (i,msg) <- contractIssues (V.vocabulary vocabulary) rows]

-- A checked file and a guest payload use the same contract boundary.
decodeSnapshot :: CheckedVocabulary -> Value -> Either [Diagnostic] CheckedKnowledge
decodeSnapshot v raw = do
  k <- first (pure . problem "assertion.snapshot" 1) (parseSnapshot raw)
  checkKnowledge v k

encodeSnapshot :: CheckedVocabulary -> CheckedKnowledge -> Either [Diagnostic] Value
encodeSnapshot v (CheckedKnowledge ident k)
  | ident /= vocabularyId v = Left [problem "assertion.vocabulary" 1 "Checked against a different vocabulary"]
  | otherwise = first (pure . problem "assertion.snapshot" 1 . T.pack) (snapshotValue k)

-- Return just the data subtree. The caller composes it with the other root files.
exportChecked :: CheckedVocabulary -> CheckedKnowledge -> Either [Diagnostic] FileTree
exportChecked target (CheckedKnowledge ident k)
  | ident /= vocabularyId target = Left [problem "assertion.vocabulary" 1 "Checked against a different vocabulary"]
  | otherwise = first (\e -> [problem "assertion.layout" 1 (T.pack e)]) $ do
      p <- relativePath (T.unpack path)
      fileTree [(p, B.concat [rowBytes x <> "\n" | x <- assertions k])]
