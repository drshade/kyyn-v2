-- Private attribute payloads and the generated edit wire shape.
{-# LANGUAGE TemplateHaskell, DeriveGeneric, DeriveAnyClass, DerivingStrategies #-}
{-# LANGUAGE DataKinds, TypeApplications, EmptyCase, OverloadedStrings, OverloadedRecordDot #-}
module Main (main) where

import Control.Monad (unless)
import qualified Agentic.Value as Value
import Kyyn.Build.Edits (attributeEdits)
import Kyyn.Contract
import qualified Kyyn.Edit as Edit
import qualified Kyyn.Runtime.Bindings as Bindings
import Control.Monad.Trans.State.Strict (execStateT)
import Kyyn.Runtime.AssertionQuery (Root, openRoot, runQueryOn, subjects, CheckedHandle(..))
import Kyyn.Types.Vocabulary (checkVocabulary)
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Runtime.AssertionEvolution as Proposal
import qualified EditProvider as Provider
import EmptyEditProvider ()

$(attributeEdits ''Root [('Provider.items,False)])

main :: IO ()
main = do
  compiled <- right (compileContract (contract @RootEdit))
  let selected = Edit_items Provider.appendOne
      encoded = compiled.codec.encode selected
      expected = Value.Object [("tag",Value.String "Edit_items"),("value",Value.Object
        [("tag",Value.String "Assert"),("value",Value.Object
          [("subject",Value.String "one"),("value",Value.Object [("amount",Value.String "2")])])])]
  unless (encoded == expected) (fail ("Generated edit wire shape changed: " ++ show encoded))
  decoded <- right (compiled.codec.decode encoded)
  vocabulary <- right (checkVocabulary (SchemaMetadata [] []) [("EditProvider.items", Bindings.descriptor Provider.items)])
  initial <- right (openRoot vocabulary [Handle Provider.items] K.empty)
  updated <- right (execStateT (applyRootEdit decoded) initial)
  unless (map K.entityKey (runQueryOn updated (subjects Provider.items)) == ["one"])
    (fail "Generated edit did not assert the private payload")

right :: Show e => Either e a -> IO a
right = either (fail . show) pure
