{-# LANGUAGE DataKinds #-}
module Main (items, Item(..)) where

import Data.Fixed (Fixed, E2)
import GHC.Generics (Generic)
import LanguageDefaults (languageWorks)
import Kyyn.Schema

data Item = Item { amount :: Fixed E2 }
  deriving stock (Generic) deriving anyclass (Contract)

items :: AttributeDecl 'Many Item
items | languageWorks = attribute "items"
      | otherwise = error "Guest language defaults did not execute as expected"
