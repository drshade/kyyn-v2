-- | Pure root-relative file adapter. Preparation needs structural loading
-- even when the target vocabulary cannot yet interpret the input.
module Kyyn.Porcelain.Protocol.AssertionStore
  ( loadStored, loadChecked, exportChecked, checkKnowledge, CheckedKnowledge, checkedKnowledge
  ) where

import Data.Bifunctor (first)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as Lines
import Data.List (sortOn, groupBy)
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
loadStored = loadRows (const [])

type Located = (Integer, Assertion)

loadRows :: ([Located] -> [Diagnostic]) -> FileTree -> Either [Diagnostic] Knowledge
loadRows validate tree
  | any (isFactPath . fst) entries = Left [problem "assertion.layout" 1 "Remove the residual facts tree"]
  | otherwise = case [b | (p,b) <- entries, relativeName p == T.unpack path] of
      [bytes] -> decodeFile validate bytes
      _ -> Left [problem "assertion.missing" 1 "Required assertion file is absent"]
  where entries = files tree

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

type Vocabulary = Map.Map AttributeId Descriptor

data CheckedKnowledge = CheckedKnowledge Vocabulary Knowledge

checkedKnowledge :: CheckedKnowledge -> Knowledge
checkedKnowledge (CheckedKnowledge _ k) = k

loadChecked :: [Descriptor] -> FileTree -> Either [Diagnostic] CheckedKnowledge
loadChecked ds tree = do
  vocabulary <- checkDescriptors ds
  CheckedKnowledge vocabulary <$> loadRows (contractProblems vocabulary) tree

checkKnowledge :: [Descriptor] -> Knowledge -> Either [Diagnostic] CheckedKnowledge
checkKnowledge ds k = do
  vocabulary <- checkDescriptors ds
  case contractProblems vocabulary (zip [1..] (assertions k)) of
    [] -> Right (CheckedKnowledge vocabulary k)
    issues -> Left issues

checkDescriptors :: [Descriptor] -> Either [Diagnostic] Vocabulary
checkDescriptors ds = case duplicates ++ invalid of
  [] -> Right vocabulary
  issues -> Left issues
  where
    vocabulary = Map.fromList [(a,d) | d@(Descriptor a _ _) <- ds]
    duplicates = [problem "attribute.duplicate" 1 "Duplicate attribute ID" | Map.size vocabulary /= length ds]
    invalid = [problem "attribute.invalid" 1 (attributeKey a <> ": " <> msg)
              | Descriptor a _ desc <- ds, Left msg <- [validateDescription desc]]

contractProblems :: Vocabulary -> [Located] -> [Diagnostic]
contractProblems vocabulary rows = concat (zipWith check rows previous)
  where
    previous = Nothing : [Just (e,a) | (_,Assertion e a _) <- rows]
    check (i,Assertion e a v) prior =
      let reject msg = problem "assertion.contract" i (entityKey e <> " / " <> attributeKey a <> ": " <> msg)
      in case Map.lookup a vocabulary of
        Nothing -> [reject "undeclared attribute"]
        Just (Descriptor _ card desc) ->
          [reject "multiple values for One" | card == One && prior == Just (e,a)] ++
          [reject msg | Left msg <- [loadValue desc v]]

-- Return just the data subtree. The caller composes it with the other root files.
exportChecked :: CheckedKnowledge -> Either [Diagnostic] FileTree
exportChecked (CheckedKnowledge _ k) = first (\e -> [problem "assertion.layout" 1 (T.pack e)]) $ do
  p <- relativePath (T.unpack path)
  fileTree [(p, B.concat [rowBytes x <> "\n" | x <- assertions k])]
