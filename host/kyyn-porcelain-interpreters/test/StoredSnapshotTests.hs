-- Real hermetic Dhall storage decoding without any compiler/root inspection.
-- Covers path identities, membership integrity, inferred empty types and recipe
-- state presence; target decoding/validation and publication are separate tests.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Kyyn.Types.KnowledgeBase (Lifetime(..))
import Control.Monad (unless, forM_)
import Data.Aeson.Types (parseEither)
import Data.Aeson (Value(..), object, (.=))
import qualified Data.ByteString as Bytes
import Data.Either (isLeft)
import Effectful (runPureEff)
import Kyyn.Domain.FileTree (fileTree)
import Kyyn.Domain.Path (relativePath)
import Kyyn.Domain.StoragePath
import Kyyn.Domain.StoredSnapshot
import Kyyn.Domain.Recipe (RecipeDefinition(..))
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.KnowledgeBase (FlowEntryRef(..))
import Kyyn.Plumbing.Interpreter.DhallHandling (runDhallHandling)
import Kyyn.Porcelain.Protocol.RecipePersistence (encodeRecipes)
import Kyyn.Porcelain.Protocol.SnapshotWire
import Kyyn.Porcelain.Protocol.AssertionEvolution (readReply, EvolutionSource(..))
import Kyyn.Types.SnapshotWire (parseEvolutionSnapshot, evolutionValue)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Porcelain.Protocol.StoredSnapshot

main :: IO ()
main = do
  recipeBytes <- right (runPureEff (runDhallHandling (encodeRecipes
    [Fact (FactId "weekly") (ClosedRecipe Ordinary (FlowEntryRef "BrokenFlow.run"))])))
  let original =
        [("assertions.jsonl","[\"a\",\"name\",\"Alice\"]\n[\"b\",\"name\",\"Bob\"]\n")
        ,("recipes.dhall", recipeBytes)
        ,("recipes/weekly/state.dhall", "{ seen = [] : List Text }")
        ,("src/BrokenFlow.hs", "this deliberately cannot compile")
        ,("kb.dhall", "this is deliberately not a valid manifest")]
      replace path bytes = [(name,if name == path then bytes else value) | (name,value) <- original]
      without path = filter ((/= path) . fst) original
      reject label input = assert label (isLeft (readSnapshot input))
  snapshot@(StoredSnapshot knowledge recipes) <- right (readSnapshot original)
  encoded <- right (encodeSnapshotWire snapshot)
  wire <- right (evolutionValue encoded)
  let observation origin = object ["origin" .= String origin, "before" .= wire, "after" .= wire,
        "rationale" .= object ["explanation" .= String "fixture","evidence" .= ([] :: [Value])],
        "declarations" .= [object ["operation" .= String "Add",
          "subject" .= object ["tag" .= String "Module","value" .= String "Review"]]]]
      parse source origin = readReply source (object ["tag" .= String "Succeeded","value" .=
        object ["after" .= wire,"steps" .= [observation origin]]])
  _ <- right (parse Workspace "authored")
  forM_ [(Workspace,"target-projection"),(SelectedRecipe "weekly","authored"),(ProjectionOnly,"authored")] $ \(source,origin) ->
    assert "restricted claim accepted" (isLeft (parse source origin))
  assert "stored shape emits null outside the wire profile" (nullFree wire)
  assert "stored snapshot JSON roundtrip changes shape" (parseEither parseEvolutionSnapshot wire == Right encoded)
  assert "lost stored assertion" (length (K.assertions knowledge) == 2)
  assert "closed recipe needs no executable" (case recipes of
    [Fact (FactId "weekly") (RecordedRecipe (ClosedRecipe Ordinary (FlowEntryRef "BrokenFlow.run")) _)] -> True
    _ -> False)
  reject "duplicate assertions accepted" (replace "assertions.jsonl" "[\"a\",\"name\",true]\n[\"a\",\"name\",true]\n")
  reject "missing assertion file" (without "assertions.jsonl")
  reject "residual storage accepted" (original ++ [("facts/root.dhall","{=}")])
  reject "invalid entity" (replace "assertions.jsonl" "[\"\",\"name\",true]\n")
  reject "missing state accepted" (without "recipes/weekly/state.dhall")
  reject "unlisted state accepted" (original ++ [("recipes/other/state.dhall", "{=}")])
  reject "state import accepted" (replace "recipes/weekly/state.dhall" "./other.dhall")
  reject "malformed state accepted" (replace "recipes/weekly/state.dhall" "None")
  reject "unsupported storage type" (replace "recipes/weekly/state.dhall" "{ real = 1.5 }")
  forM_ ["people", "Some people", "index", "con", "λ", "", "a/b", "~"] $ \name ->
    assert "storage path roundtrip failed" (decodeComponent (encodeComponent name) == Right name)
  forM_ ["~6", "~gg", "~FF", "~61", "Some people", "index"] $ \name ->
    assert "noncanonical path accepted" (isLeft (decodeComponent name))
  putStrLn "Stored snapshot checks passed"

readSnapshot :: [(String,Bytes.ByteString)] -> Either String StoredSnapshot
readSnapshot entries = do
  paths <- traverse (\(name,value) -> (,value) <$> relativePath name) entries
  tree <- fileTree paths
  either (Left . show) Right (runPureEff (runDhallHandling (readStoredSnapshot tree)))

assert :: String -> Bool -> IO ()
assert label condition = unless condition (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

nullFree :: Value -> Bool
nullFree Null = False
nullFree (Object fields) = all nullFree fields
nullFree (Array values) = all nullFree values
nullFree _ = True
