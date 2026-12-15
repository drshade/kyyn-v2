module Queries (Args, Total, total) where

import Data.Fixed (Fixed, E2)
import KyynQueryBindings
import Main (Item(..))

-- These types deliberately live beside code that imports generated bindings.
type Args = ()
type Total = Fixed E2

total :: Args -> Query Total
total () = do
  keys <- subjects items
  rows <- concat <$> traverse (\key -> values key items) keys
  pure (sum [item.amount | item <- rows])
