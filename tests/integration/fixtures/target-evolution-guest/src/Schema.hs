{-# LANGUAGE DataKinds #-}
module Schema (items, total, Item(..)) where
import Data.Text (Text)
import GHC.Generics (Generic)
import Kyyn.Schema
items :: AttributeDecl 'Many Item
items = attribute "items"
total :: AttributeDecl 'One Integer
total = attribute "total"
data Item = Item { amount :: Integer, note :: Text }
  deriving stock (Generic) deriving anyclass (Contract)
