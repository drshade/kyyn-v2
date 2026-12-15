{-# LANGUAGE TemplateHaskell, EmptyCase, DerivingStrategies, DeriveGeneric #-}
module EmptyEditProvider (Root(..), RootEdit, applyRootEdit) where

import Kyyn.Build.Edits (attributeEdits)
import qualified Kyyn.Edit as Edit

data Root = Root

$(attributeEdits ''Root [])
