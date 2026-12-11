-- Guest API lookup over a catalogue preserves type/constructor names and
-- compiler documentation, and refuses unknown modules and symbols.
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Monad (unless)
import Kyyn.Domain.GuestApi

main :: IO ()
main = do
  let symbols = [ExportDescription "Item" "data Item = Item Text" "Example.Item" Nothing ExportType,
        ExportDescription "Item" "Item :: Text -> Item" "Example.Item" Nothing ExportConstructor,
        ExportDescription "make" "make :: Text -> Item" "Original.make"
          (Just "Create an item: café.\n  Example indentation.") ExportValue]
      selected = ModuleDescription "Example" "src/Example.hs" Nothing ["instance Eq Item"] symbols
      catalogue = [selected]
  assert "list modules" (listModules catalogue == ["Example"])
  assert "module projection" (findModule catalogue "Example" == Right selected)
  assert "type/constructor namespaces" (findSymbol catalogue "Example.Item" == Right ("Example",take 2 symbols))
  assert "unknown module" (refused (findModule catalogue "Missing"))
  assert "unknown symbol" (refused (findSymbol catalogue "make"))
  putStrLn "Guest API catalogue names, documentation and refusals pass."

refused :: Either a b -> Bool
refused (Left _) = True
refused _ = False

assert :: String -> Bool -> IO ()
assert label ok = unless ok (fail label)
