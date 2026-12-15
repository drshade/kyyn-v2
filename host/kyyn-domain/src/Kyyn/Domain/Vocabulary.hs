-- | A host-checked vocabulary. Every element has passed the same contract
-- checks as an ordinary query input before any snapshot can be opened.
module Kyyn.Domain.Vocabulary
  ( CheckedVocabulary, checkElements, vocabulary, vocabularyId, rootSchema
  , CheckedAttribute(..), lookupAttribute ) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Kyyn.Domain.Contract (CheckedContract, checkContract, ContractId)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Types.Assertion (AttributeId, Cardinality, Descriptor(..))
import qualified Kyyn.Types.Vocabulary as V

data CheckedAttribute = CheckedAttribute
  { binding :: Text, attribute :: AttributeId, cardinality :: Cardinality, element :: CheckedContract }
  deriving (Eq,Show)

data CheckedVocabulary = CheckedVocabulary V.Vocabulary (Map.Map AttributeId CheckedAttribute)
  deriving (Eq,Show)

vocabulary :: CheckedVocabulary -> V.Vocabulary
vocabulary (CheckedVocabulary v _) = v

vocabularyId :: CheckedVocabulary -> ContractId
vocabularyId = V.vocabularyId . vocabulary

rootSchema :: CheckedVocabulary -> [CheckedAttribute]
rootSchema (CheckedVocabulary _ schema) = Map.elems schema

lookupAttribute :: AttributeId -> CheckedVocabulary -> Maybe CheckedAttribute
lookupAttribute key (CheckedVocabulary _ schema) = Map.lookup key schema

checkElements :: V.Vocabulary -> Either [Diagnostic] CheckedVocabulary
checkElements v = CheckedVocabulary v . Map.fromDistinctAscList <$> traverse check (V.attributes v)
  where
    check (name,Descriptor key card d) = do
      contract <- checkContract d (V.elementMetadata (V.metadata v) d)
      pure (key,CheckedAttribute name key card contract)
