{-# LANGUAGE DataKinds, OverloadedStrings, DeriveGeneric, DeriveAnyClass, DerivingStrategies, NoFieldSelectors #-}
module EditProvider (items, appendOne) where

import GHC.Generics (Generic)
import Kyyn.Schema
import Kyyn.Runtime.Bindings (bind)
import Kyyn.Evolution.Proposal (AssertionEdit(..))

data Hidden = Hidden { amount :: Integer }
  deriving stock (Generic) deriving anyclass (Contract)
items :: Attribute 'Many Hidden
items = either (error . show) id (bind (attribute "items"))
appendOne :: AssertionEdit Hidden
appendOne = Assert (either (error . show) id (entityId "one")) (Hidden 2)
