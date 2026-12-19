{-# LANGUAGE OverloadedStrings #-}
-- | Pure mandate decisions shared by the host and guest. Neither identity
-- verification nor the selection of a trusted policy belongs here.
module Kyyn.Types.Mandate
  ( Principal, principal, principalKey, Acting(..), GrantRequest(..)
  , Scope(..), PolicyError(..), none, universal, union, intersection, complement
  , DataMandate(..), Structure(..), Mandate(..), fullAccess, restrict
  , resolve, visible, Purpose(..), permitsChanges
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Kyyn.Types.Assertion (Assertion, Knowledge, Changes(..))
import qualified Kyyn.Types.Assertion as K

newtype Principal = Principal Text deriving (Eq, Ord, Show)

principal :: Text -> Either Text Principal
principal name
  | Text.null name = Left "empty principal"
  | otherwise = Right (Principal name)

principalKey :: Principal -> Text
principalKey (Principal name) = name

data Acting = Direct Principal | OnBehalfOf Principal Principal deriving (Eq, Show)

-- Only the trusted host constructs this context. Delegation always carries
-- an explicit verified limit, even when it is fullAccess.
data GrantRequest = WithoutPrincipal | As Principal | AsOperator | Delegated Principal Principal Mandate

data PolicyError = IncompatibleValue deriving (Eq, Show)
newtype Scope a = Scope { permits :: a -> Either PolicyError Bool }

none, universal :: Scope a
none = Scope (const (Right False))
universal = Scope (const (Right True))

-- Combine decisions only after evaluating both predicates. In particular
-- a successful grant cannot mask a codec error in a second grant.
combine :: (Bool -> Bool -> Bool) -> Scope a -> Scope a -> Scope a
combine f (Scope a) (Scope b) = Scope (\x -> f <$> a x <*> b x)

union, intersection :: Scope a -> Scope a -> Scope a
union = combine (||)
intersection = combine (&&)

complement :: Scope a -> Scope a
complement (Scope test) = Scope (fmap not . test)

data DataMandate = DataMandate
  { readable, assertable, withdrawable :: Scope Assertion }

data Structure
  = Attributes | Projections | Queries | Recipes | Validators
  | Tools | Plugins | Views | Outputs | Configuration | Source
  deriving (Eq, Ord, Enum, Bounded, Show)

data Mandate = Mandate
  { knowledge :: DataMandate
  , structure :: Structure -> Bool
  , manageMandates, createEvolutions, acceptEvolutions :: Bool }

constant :: Bool -> Mandate
constant flag = Mandate (DataMandate scope scope scope) (const flag) flag flag flag
  where scope = if flag then universal else none

fullAccess :: Mandate
fullAccess = constant True

combineMandates :: (Bool -> Bool -> Bool) -> Mandate -> Mandate -> Mandate
combineMandates f a b = Mandate
  (DataMandate (both readable) (both assertable) (both withdrawable))
  (\s -> f (structure a s) (structure b s))
  (f (manageMandates a) (manageMandates b))
  (f (createEvolutions a) (createEvolutions b))
  (f (acceptEvolutions a) (acceptEvolutions b))
  where both select = combine f (select (knowledge a)) (select (knowledge b))

instance Semigroup Mandate where (<>) = combineMandates (||)
instance Monoid Mandate where mempty = constant False

restrict :: Mandate -> Mandate -> Mandate
restrict = combineMandates (&&)

-- Nothing denotes an absent registration. Callers must propagate failures
-- loading a registered policy separately. Host limits always apply.
resolve :: GrantRequest -> Mandate -> Maybe (Acting -> Maybe Mandate) -> Mandate
resolve caller limit registered = restrict limit grant
  where
    lookupGrant acting = case registered of
      Nothing -> fullAccess
      Just policy -> maybe mempty id (policy acting)
    grant = case caller of
      AsOperator -> fullAccess
      WithoutPrincipal -> maybe fullAccess (const mempty) registered
      As who -> lookupGrant (Direct who)
      Delegated actor who ceilingGrant ->
        ceilingGrant `restrict` lookupGrant (OnBehalfOf actor who)
                     `restrict` lookupGrant (Direct who)

visible :: Mandate -> Knowledge -> Either PolicyError Knowledge
visible m = K.filterAssertions (permits (readable (knowledge m)))

data Purpose = Submit | Review | Accept deriving (Eq, Show)

-- Assertion effects of one step only. Structural effects, the original
-- requests and the authority of the other participant are separate checks.
permitsChanges :: Mandate -> Purpose -> Changes -> Either PolicyError Bool
permitsChanges m purpose (Changes removed added) = do
  let DataMandate r a w = knowledge m
      (flag,old,new) = case purpose of
        Submit -> (createEvolutions m, intersection r w, a)
        Review -> (True, r, r)
        Accept -> (acceptEvolutions m, intersection r w, intersection r a)
  withdrawalsOK <- traverse (permits old) removed
  additionsOK <- traverse (permits new) added
  pure (flag && and withdrawalsOK && and additionsOK)
