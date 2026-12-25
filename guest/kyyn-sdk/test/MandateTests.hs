{-# LANGUAGE DataKinds, OverloadedStrings #-}
-- Exercise one policy against a checked root and run the same query on
-- each resulting view. No host authentication or guest transport here.
module MandateTests (mandateTests) where

import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Kyyn.AssertionQuery as Q
import qualified Kyyn.Attribute as H
import Kyyn.Mandate
import Kyyn.Schema
import qualified Kyyn.Types.Assertion as K
import qualified Kyyn.Types.Mandate as M
import Kyyn.Types.Vocabulary (checkVocabulary)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

mandateTests :: IO ()
mandateTests = do
  let check label ok = unless ok (fail label)
  let tools names = mempty { invokeTools = namedTools names }
      invoke grant key = M.permits (invokeTools grant) key == Right True
      combined = tools ["alpha"] <> tools ["beta"]
  check "Tool grants" (invoke combined "alpha" && invoke combined "beta" &&
    not (invoke combined "Alpha" || invoke mempty "alpha") && invoke fullAccess "future")
  check "Tool limits" (invoke (restrict combined (tools ["alpha"])) "alpha" &&
    not (invoke (restrict combined (tools ["alpha"])) "beta"))
  check "Empty principal" (isLeft (M.principal ""))
  [sarah,james,mike,bot,unknown] <- traverse (right . M.principal) ["sarah","james","mike","bot","unknown"]
  owner <- right (H.bind (attribute "owner" :: AttributeDecl 'One EntityId))
  manager <- right (H.bind (attribute "manager" :: AttributeDecl 'One EntityId))
  amount <- right (H.bind (attribute "amount" :: AttributeDecl 'One Integer))
  vocabulary <- right (checkVocabulary (SchemaMetadata [] [])
    [("Sales.owner",H.descriptor owner),("Sales.manager",H.descriptor manager),("Sales.amount",H.descriptor amount)])
  let open = Q.openRoot vocabulary [Q.Handle owner,Q.Handle manager,Q.Handle amount]
      person = entityLiteral . principalKey
      one = entityLiteral "deal/1"
      two = entityLiteral "deal/2"
  facts <- right (H.assert one owner (person sarah) K.empty
    >>= H.assert two owner (person james)
    >>= H.assert (person sarah) manager (person mike)
    >>= H.assert (person james) manager (person mike)
    >>= H.assert one amount 5 >>= H.assert two amount 3)
  root <- right (open facts)
  let readOnly scope = mempty { knowledge = DataMandate scope none none }
      amountsFor accepted who = intersection (forAttribute amount)
        (forEntities (`elem` Q.runQueryOn accepted (Q.having owner who)))
      policy :: Policy
      policy who accepted
        | who == mike = Just (foldMap (readOnly . amountsFor accepted) (Q.runQueryOn accepted (Q.having manager (person mike))))
        | who == sarah || who == james = Just (readOnly (amountsFor accepted (person who)))
      policy _ _ = Nothing
      pipeline = do
        keys <- Q.entities amount
        sum . map (maybe 0 id) <$> traverse (\e -> Q.lookupOne e amount) keys
      grantFor accepted caller = M.resolve caller fullAccess (Just (\acting -> policy acting accepted))
      grant = grantFor root
      totalOn base m = do
        view <- right (M.visible m base)
        snapshot <- right (open view)
        pure (Q.runQueryOn snapshot pipeline)
  forM_ [(M.As sarah,5),(M.As james,3),(M.As mike,8),(M.As unknown,0),(M.WithoutPrincipal,0),
         (M.AsOperator,8),(M.As bot,0)] $ \(caller,expected) -> do
    actual <- totalOn facts (grant caller)
    check ("Pipeline total: " ++ show actual ++ " /= " ++ show expected) (actual == expected)
  let limited = M.resolve (M.As mike) (readOnly (amountsFor root (person james))) (Just (\who -> policy who root))
  narrowed <- totalOn facts limited
  check "Host limit lost on registered KB" (narrowed == 3)
  reassigned <- right (H.assert one owner (person james) facts)
  current <- right (open reassigned)
  after <- traverse (totalOn reassigned . grantFor current . M.As) [sarah,james,mike]
  check "Stale ownership grant" (after == [0,8,8])
  forM_ [M.WithoutPrincipal,M.As unknown,M.AsOperator] $ \caller -> do
    check "Unregistered default" (M.visible (M.resolve caller fullAccess Nothing) facts == Right facts)
    check "Host limit lost" (M.visible (M.resolve caller mempty Nothing) facts == Right K.empty)
  check "Operator invoked policy" (M.visible (M.resolve M.AsOperator fullAccess (error "policy evaluated")) facts == Right facts)
  let sales = grant (M.As sarah) <> grant (M.As james)
  check "Policy relationships leaked" (fmap (length . K.assertions) (M.visible sales facts) == Right 2)
  changed <- right (H.assert one amount 6 facts)
  let delta = K.difference facts changed
      allAmounts = forAttribute amount
      edit = DataMandate allAmounts allAmounts allAmounts
      allowed m purpose = M.permitsChanges m purpose delta == Right True
  forM_ [(False,False),(False,True),(True,False),(True,True)] $ \(create,accept) -> do
    let m = mempty { knowledge = edit, createEvolutions = create, acceptEvolutions = accept }
    check "Creation and acceptance coupled" (allowed m M.Submit == create && allowed m M.Accept == accept)
  forM_ [edit { withdrawable = none }, edit { assertable = none }, edit { readable = none }] $ \partial -> do
    let m = fullAccess { knowledge = partial }
    check "Partial replacement" (not (allowed m M.Accept || allowed m M.Submit))
  let future = forValues amount (> 5)
      reviewer = fullAccess { knowledge = edit { readable = complement future } }
  check "Hidden addition" (allowed reviewer M.Submit && not (allowed reviewer M.Review || allowed reviewer M.Accept))
  other <- right (H.bind (attribute "amount" :: AttributeDecl 'One Text))
  let wrong = forValues other (const True)
  forM_ [complement wrong, union universal wrong, intersection none wrong] $ \scope ->
    check "Codec error hidden by combinator" (M.visible (readOnly scope) facts == Left M.IncompatibleValue)
  check "Different attribute ID should not fail decoding"
    (M.visible (readOnly (forValues owner (const True))) facts == M.visible (readOnly (forAttribute owner)) facts)
  let structural = mempty { structure = (== Projections), manageMandates = True }
  check "Structure or governance lost" (all (\s -> structure (restrict fullAccess (mempty <> structural)) s == (s == Projections)) [minBound..maxBound]
    && manageMandates (mempty <> structural) && not (manageMandates (restrict mempty structural)))
