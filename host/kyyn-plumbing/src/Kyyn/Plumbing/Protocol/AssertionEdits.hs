module Kyyn.Plumbing.Protocol.AssertionEdits (assertionEditShape) where

import qualified Data.Text as Text
import Kyyn.Domain.Contract (contractShape)
import Kyyn.Domain.DataType
import Kyyn.Domain.Vocabulary
import Kyyn.Types.Assertion (Cardinality(..))
import qualified Kyyn.Types.Contract as D
import Kyyn.Types.Vocabulary (bindingName)

-- Mirror the generated RootEdit alternatives. Only One permits withdrawal
-- without a value. Withdraw always identifies the complete triple.
assertionEditShape :: CheckedVocabulary -> Shape
assertionEditShape = Union . concatMap alternatives . rootSchema
  where
    entity = Scalar (ExactScalar D.EntityIdScalar)
    alternatives (CheckedAttribute name _ card payload) =
      let field = Text.unpack (bindingName name)
          row = Record [("entity",entity),("value",contractShape payload)]
      in ("Edit_" ++ field,Just (Union [("Assert",Just row),("Withdraw",Just row)])) :
         [("WithdrawOne_" ++ field,Just entity) | card == One]
