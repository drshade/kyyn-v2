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
  k0 <- right (loadChecked [] zero)
  check "empty file" (exportChecked k0 == Right zero)
  old <- right (relativePath "facts/root.dhall")
  mixed <- right (fileTree ((old,"{=}") : files zero))
  check "no mixed stores" (isLeft (loadStored mixed))
  two <- snapshot (row <> "\n" <> second <> "\n")
  check "decode before applying cardinality" (isLeft (loadChecked [one] two))
  check "unknown attribute" (isLeft (loadChecked [] two))
  check "duplicate declaration" (isLeft (loadChecked [one,many] zero))
  k <- right (loadChecked [many] two)
  check "checked round trip" (exportChecked k == Right two)
  check "structural read" (loadStored two == Right (checkedKnowledge k))
  wrong <- snapshot "[\"acme\",\"name\",[\"ref\",\"Acme\"]]\n"
  check "reference is not text" (isLeft (loadChecked [one] wrong))
  _ <- right (loadChecked [Descriptor name One (scalar EntityIdScalar)] wrong)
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
  let inputs = [row,second,escaped,"[\"\\u0001\",\"a\",true]","[\"a\",\"a\",false]","[\"a\",\"a\",true]"]
  universe <- traverse (right . parseRow) inputs
  states <- traverse (right . knowledge) (subsequences universe)
  forM_ states $ \before -> forM_ states $ \after -> do
    let Changes removed added = difference before after
        apply start deletes inserts = knowledge ([v | v <- assertions start, v `notElem` deletes] ++ inserts)
    check "delta and inverse" (apply before removed added == Right after && apply after added removed == Right before)
