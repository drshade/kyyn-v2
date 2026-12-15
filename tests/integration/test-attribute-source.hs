-- Real compiler prepass and generated handle consumer, using the Cabal
-- package environment. No installed guest transport or runtime selection.
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (try, IOException)
import Control.Monad (unless)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Directory (withCurrentDirectory, createDirectory, doesFileExist)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess, callProcess)
import Kyyn.Build.Driver (prepareVocabulary)
import Kyyn.Build.Language (guestLanguageFlags)
import Kyyn.Build.Manifest (parseAttributeManifest)
import Kyyn.Types.Assertion
import Kyyn.Types.Vocabulary
import Kyyn.Types.SchemaMetadata

manifest :: T.Text -> T.Text -> T.Text
manifest refs annotations = T.unlines
  ["{ attributes = " <> refs, ", schemaMetadata = \"Schema." <> annotations <> "\""
  ,", validator = \"Validate.validate\""
  ,", queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text, inputMetadata : Text, resultMetadata : Text }"
  ,", outputs = [] : List { name : Text, description : Text, query : Text, sink : { plugin : Text, instanceName : Text, method : Text } }"
  ,", views = [] : List { name : Text, description : Text, path : Text }"
  ,", tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }"
  ,", model = None { provider : < OpenAI | Anthropic >, model : Text, credential : Text } }"]

main :: IO ()
main = withSystemTempDirectory "kyyn-vocabulary" $ \dir -> withCurrentDirectory dir $ do
  libdir <- takeWhile (/= '\n') <$> readProcess "ghc" ["--print-libdir"] ""
  createDirectory "src"
  writeFile "src/Types.hs" (unlines
    ["module Types where", "import Kyyn.Schema", "import Data.Text (Text)", "import GHC.Generics (Generic)",
     "data Address = Address { street :: Text } deriving stock Generic deriving anyclass Contract"])
  writeFile "src/Schema.hs" (unlines
    ["module Schema where", "import Kyyn.Schema", "import Data.Text (Text)", "import Types",
     "type Label = AttributeDecl 'One Text",
     "name :: Label", "name = attribute \"org-name\"",
     "addresses :: AttributeDecl 'Many Address", "addresses = attribute \"address\"",
     "duplicate :: Label", "duplicate = attribute \"org-name\"",
     "values :: Label", "values = attribute \"reserved\"",
     "badId :: Label", "badId = attribute \"\"",
     "legacy :: AttributeDecl 'One (Maybe FactId)", "legacy = attribute \"legacy\"",
     "poly :: AttributeDecl 'One a", "poly = attribute \"poly\"",
     "emptyMeta = SchemaMetadata [] [] []",
     "roles = SchemaMetadata [RoleDecl \"label\" \"Name\" Title] [AttributeRole \"org-name\" \"label\",FieldRole \"Types.Address\" \"street\" \"label\"] []"])
  writeFile "src/Validate.hs" "module Validate where\nvalidate = unfinished\n"
  let build path refs meta = do
        T.writeFile "kb.dhall" (manifest refs meta)
        prepareVocabulary "ghc" libdir path ["-v0"] ["src"]
      reject path refs = do
        result <- try (build path refs "emptyMeta") :: IO (Either IOException ([FilePath],Vocabulary))
        present <- doesFileExist (path ++ "/KyynQueryBindings.hs")
        unless (either (const True) (const False) result && not present) (fail ("accepted " ++ path))
      check label b = unless b (fail label)
  (sources,v) <- build "generated" "[\"Schema.name\",\"Schema.addresses\"]" "roles"
  check "schema closure" (sources == ["src/Schema.hs","src/Types.hs"])
  check "only selected exports" (map fst (attributes v) == ["Schema.addresses","Schema.name"])
  check "attribute title" (fmap attributeKey (entityTitle v) == Just "org-name")
  let entries = attributes v
      changed m xs = either (const False) ((/= vocabularyId v) . vocabularyId) (checkVocabulary m xs)
      checkBad m xs = either (const True) (const False) (checkVocabulary m xs)
      titles fields = SchemaMetadata [RoleDecl "t" "title" Title] fields []
      title k = AttributeRole k "t"
  check "registration order" (checkVocabulary (metadata v) (reverse entries) == Right v)
  check "title participates" (changed (SchemaMetadata [RoleDecl "label" "Name" Title]
    [FieldRole "Types.Address" "street" "label"] []) entries)
  check "cardinality participates" (changed (metadata v)
    [(n,Descriptor a (if c == Many then One else c) d) | (n,Descriptor a c d) <- entries])
  check "only reachable roles" ([elementMetadata (metadata v) d | (_,Descriptor _ _ d) <- entries] ==
    [SchemaMetadata [RoleDecl "label" "Name" Title] [FieldRole "Types.Address" "street" "label"] [],SchemaMetadata [] [] []])
  check "missing field" (checkBad (titles [FieldRole "Types.Address" "no" "t"]) entries)
  check "incompatible title role" (checkBad (SchemaMetadata [RoleDecl "t" "badge" Badge] [title "org-name"] []) entries)
  check "renaming participates" (changed (metadata v) [("Other." <> bindingName n,d) | (n,d) <- entries])
  check "unknown title" (checkBad (titles [title "missing"]) entries)
  check "wrong title" (checkBad (titles [title "address"]) entries)
  check "Many text title" (checkBad (metadata v)
    [(n,Descriptor a Many d) | (n,Descriptor a _ d) <- entries])
  check "duplicate titles" (checkBad (titles [title "org-name",title "org-name"]) entries)
  check "wrong list type" (either (const True) (const False) (parseAttributeManifest (manifest "[] : List Bool" "emptyMeta")))
  check "binding collision identifies both exports" (case parseAttributeManifest
      (manifest "[\"A.name\",\"B.name\"]" "emptyMeta") of
    Left problem -> all (\n -> n `T.isInfixOf` T.pack problem) ["A.name","B.name"]
    Right _ -> False)
  check "duplicate ID identifies both exports" (case checkVocabulary (metadata v)
      (entries ++ [("Schema.other",d) | ("Schema.name",d) <- entries]) of
    Left problem -> all (`T.isInfixOf` problem) ["org-name","Schema.name","Schema.other"]
    Right _ -> False)
  writeFile "Consumer.hs" (unlines
    ["module Consumer where", "import KyynQueryBindings",
     "import Kyyn.Schema", "import Types", "import Data.Text (Text)",
     "a :: Attribute 'One Text", "a = name", "b :: Attribute 'Many Address", "b = addresses"])
  callProcess "ghc" (guestLanguageFlags ++ ["-v0","-fno-code","-isrc","-igenerated","Consumer.hs"])
  (_,blank) <- build "empty" "[] : List Text" "emptyMeta"
  check "empty vocabulary" (null (attributes blank))
  reject "duplicate" "[\"Schema.name\",\"Schema.duplicate\"]"
  reject "badId" "[\"Schema.badId\"]"
  reject "legacy" "[\"Schema.legacy\"]"
  reject "poly" "[\"Schema.poly\"]"
  reject "reserved" "[\"Schema.values\"]"
  writeFile "src/KyynQueryBindings.hs" "module KyynQueryBindings where\n"
  reject "collision" "[\"Schema.name\"]"
  putStrLn "Attribute discovery and generated bindings passed."
