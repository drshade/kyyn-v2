{-# LANGUAGE TemplateHaskell #-}
module Kyyn.Build.Edits (attributeEdits) where

import Control.Monad (forM)
import GHC.Generics (Generic)
import Agentic.Contract (Contract)
import Language.Haskell.TH
import Kyyn.Build.Reification (expandSynonyms)

-- Read the inferred type from the checked handle, including private payload names.
attributeEdits :: Name -> [(Name,Bool)] -> Q [Dec]
attributeEdits root handles = do
  selected <- forM handles $ \(handle,single) -> do
    ty <- reifyType handle >>= expandSynonyms
    payload <- case ty of
      AppT (AppT _ _) value -> pure value
      _ -> fail ("Expected a typed attribute handle: " ++ show handle)
    let alternative prefix argument action =
          let constructor = mkName (prefix ++ nameBase handle)
              operation = mkName "operation"
              body = AppE (AppE (VarE (mkName action)) (VarE handle)) (VarE operation)
          in (NormalC constructor [(Bang NoSourceUnpackedness NoSourceStrictness,argument)],
              Clause [ConP constructor [] [VarP operation]] (NormalB body) [])
    pure (alternative "Edit_" (AppT (ConT (mkName "Proposal.AssertionEdit")) payload)
      "Proposal.applyAssertionEdit" : [alternative "WithdrawOne_" (ConT (mkName "Schema.EntityId"))
        "withdrawSelected" | single])
  editSum root (concat selected)

editSum :: Name -> [(Con,Clause)] -> Q [Dec]
editSum root selected = do
  let name = mkName "RootEdit"
      apply = mkName "applyRootEdit"
      unit = TupleT 0
      edit = AppT (AppT (ConT (mkName "Edit.Edit")) (ConT root)) unit
      derives = [DerivClause (Just StockStrategy) [ConT ''Generic]] ++
        [DerivClause (Just AnyclassStrategy) [ConT ''Contract] | not (null selected)]
      empty = mkName "impossible"
      clauses = if null selected then [Clause [VarP empty] (NormalB (CaseE (VarE empty) [])) []] else map snd selected
  pure [DataD [] name [] Nothing (map fst selected) derives,
    SigD apply (AppT (AppT ArrowT (ConT name)) edit),FunD apply clauses]
