module Queries (Args, Total, total, inventory) where

import Data.Fixed (Fixed, E2)
import Kyyn.Mandate (Caller)
import Kyyn.Root
import Main (Item(..))

-- These types deliberately live beside code that imports generated bindings.
type Args = ()
type Total = Fixed E2

total :: Caller -> Args -> Query Total
total _ () = do
  keys <- entities items
  rows <- concat <$> traverse (\key -> values key items) keys
  pure (sum [item.amount | item <- rows])

inventory :: EntityProjection [Item]
inventory = select (with items) (collectMany items)
