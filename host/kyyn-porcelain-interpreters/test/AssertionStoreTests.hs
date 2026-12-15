-- Pure FileTree boundary, including structural migration inputs and typed reload.
-- Does not select a Git revision, execute a guest or run business validators.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless, forM_)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.List (subsequences)
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Text as T
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.FileTree
import Kyyn.Domain.Path
import Kyyn.Porcelain.Protocol.AssertionStore
import Kyyn.Types.Assertion
import Kyyn.Types.Contract
import Kyyn.Domain.Vocabulary (checkElements)
import Kyyn.Types.Vocabulary
import Kyyn.Types.SchemaMetadata

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

snapshot :: ByteString -> IO FileTree
snapshot bytes = do
  p <- right (relativePath "assertions.jsonl")
  right (fileTree [(p,bytes)])

main :: IO ()
main = do
  let row = "[\"acme\",\"name\",\"Acme\"]"
      second = "[\"acme\",\"name\",\"New\"]"
      scalar kind = ScalarDescription (TypeIdentity "pkg" "Schema" "A" []) kind "value" []
      text = scalar TextScalar
  name <- right (attributeIdFromText "name")
  let one = Descriptor name One text
      many = Descriptor name Many text
  zero <- snapshot ""
  noFile <- right (fileTree [])
  check "missing is not empty" (isLeft (loadStored noFile))
  let vocab entries = either (Left . show) (either (Left . show) Right . checkElements) (checkVocabulary (SchemaMetadata [] [] []) entries)
  none <- right (vocab [])
  single <- right (vocab [("Schema.name",one)])
  multiple <- right (vocab [("Schema.name",many)])
  renamed <- right (vocab [("Schema.newName",many)])
  reference <- right (vocab [("Schema.name",Descriptor name One (scalar EntityIdScalar))])
  k0 <- right (loadChecked none zero)
  check "empty file" (exportChecked none k0 == Right zero)
  old <- right (relativePath "facts/root.dhall")
  mixed <- right (fileTree ((old,"{=}") : files zero))
  check "no mixed stores" (isLeft (loadStored mixed))
  two <- snapshot (row <> "\n" <> second <> "\n")
  check "decode before applying cardinality" (isLeft (loadChecked single two))
  check "unknown attribute" (isLeft (loadChecked none two))
  check "duplicate declaration" (isLeft (vocab [("Schema.name",one),("Schema.other",many)]))
  k <- right (loadChecked multiple two)
  check "checked round trip" (exportChecked multiple k == Right two)
  check "cannot export under renamed binding" (isLeft (exportChecked renamed k))
  fresh <- right (checkKnowledge renamed (checkedKnowledge k))
  check "rechecking preserves triples" (exportChecked renamed fresh == Right two)
  check "structural read" (loadStored two == Right (checkedKnowledge k))
  wrong <- snapshot "[\"acme\",\"name\",[\"ref\",\"Acme\"]]\n"
  check "reference is not text" (isLeft (loadChecked single wrong))
  _ <- right (loadChecked reference wrong)
  reversed <- snapshot (second <> "\n" <> row <> "\n")
  case loadStored reversed of
    Left [Diagnostic Error _ m (Just (SourceLocation "assertions.jsonl" 2 1)),
          Diagnostic Error _ n (Just (SourceLocation _ 1 1))] ->
      check "suggest destination lines" ("line 1" `T.isInfixOf` m && "line 2" `T.isInfixOf` n)
    _ -> fail "expected two corrections"
  duplicate <- snapshot (row <> "\n" <> row <> "\n")
  case loadStored duplicate of
    Left [Diagnostic Error "assertion.duplicate" msg _] ->
      check "both source lines" ("1 and 2" `T.isInfixOf` msg)
    _ -> fail "expected duplicate diagnostic"
  forM_ [row, row <> "\r\n", " " <> row <> "\n", row <> "\n\n", "\n",
         "\xff\n", "[\"\",\"name\",true]\n", "[\"acme\",\"\",true]\n"] $ \bad -> do
    tree <- snapshot bad
    check ("accepted invalid bytes " ++ show bad) (isLeft (loadStored tree))
  forM_ ["null","1","[]","[\"ref\",\"\"]","[\"none\",true]","[\"case\",\"\"]",
         "[\"record\",[[\"a\",true],[\"a\",false]]]","[\"blob\",[\"record\",[]]]",
         "[\"scalar\",\"decimal\",[\"100\"],\"1.001\"]","[\"scalar\",\"integer\",[],\"01\"]",
         "[\"scalar\",\"date\",[],\"2025-02-29\"]","[\"scalar\",\"probability\",[],\"10001\"]",
         "[\"scalar\",\"invalid\",[],\"1\"]"] $ \bad ->
    check ("accepted invalid payload " ++ show bad) (isLeft (parseRow ("[\"e\",\"a\"," <> bad <> "]")))
  let escaped = encodeUtf8 "[\"雪\",\"name\",\"\\u000a\\u0000\\\"\\\\🌍\"]"
  x <- right (parseRow escaped)
  check "canonical string" (rowBytes x == escaped)
  -- UTF-16 code-unit ordering would reverse these two subjects.
  bmp <- right (parseRow (encodeUtf8 "[\"\xffff\",\"name\",\"Acme\"]"))
  astral <- right (parseRow (encodeUtf8 "[\"\x10000\",\"name\",\"Acme\"]"))
  check "UTF-8 tuple order" (bmp < astral)
  let prefix = "[\"acme\",\"name\","
      unsorted = prefix <> "[\"record\",[[\"z\",true],[\"a\",\"\\u0041\"]]]]\n"
      canonical = "[\"acme\",\"name\",[\"record\",[[\"a\",\"A\"],[\"z\",true]]]]"
  unorderedFields <- snapshot unsorted
  case loadStored unorderedFields of
    Left [Diagnostic Error "assertion.canonical" msg _] ->
      check "canonical field order and escaping" (T.isSuffixOf canonical msg)
    _ -> fail "expected corrected record"
  repeated <- snapshot (row <> "\n" <> second <> "\n" <> row <> "\n")
  case loadStored repeated of
    Left [Diagnostic Error "assertion.duplicate" _ _] -> pure ()
    _ -> fail "duplicates must not displace distinct rows"
  broken <- snapshot (second <> "\n!\n" <> row <> "\n" <> row <> "\n?\n[\"acme\",\"unknown\",true]\n")
  case loadChecked single broken of
    Left issues -> do
      let locations code = [i | Diagnostic Error c _ (Just (SourceLocation _ i _)) <- issues, c == code]
      check "all malformed" (locations "assertion.invalid" == [2,5])
      check "duplicate among valid rows" (locations "assertion.duplicate" == [4])
      check "reversed valid rows" (all (\i -> elem i (locations "assertion.canonical")) [1,3])
      check "typed failures at original positions" (locations "assertion.contract" == [1,6])
    Right _ -> fail "accepted mixed corruption"
  let inputs = [row,second,escaped,"[\"\\u0001\",\"a\",true]","[\"a\",\"a\",false]","[\"a\",\"a\",true]"]
  universe <- traverse (right . parseRow) inputs
  states <- traverse (right . knowledge) (subsequences universe)
  forM_ states $ \before -> forM_ states $ \after -> do
    let Changes removed added = difference before after
        apply start deletes inserts = knowledge ([v | v <- assertions start, v `notElem` deletes] ++ inserts)
    check "delta and inverse" (apply before removed added == Right after && apply after added removed == Right before)
