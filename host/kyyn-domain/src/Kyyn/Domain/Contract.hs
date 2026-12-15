module Kyyn.Domain.Contract
  ( CheckedContract, ContractId, checkContract
  , rootType, descriptionOf, metadataOf, contractShape, contractId, contractFingerprint, parseContractFingerprint ) where

import Control.Monad (unless, forM_)
import Data.List (nub)
import qualified Data.Text as Text
import Kyyn.Domain.DataType
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Types.Contract (ContractId, Description)
import qualified Kyyn.Types.Contract as D
import Kyyn.Types.SchemaMetadata
import Kyyn.Types.Vocabulary (checkFieldRoles)

parseContractFingerprint :: String -> Either String ContractId
parseContractFingerprint = either (Left . Text.unpack) Right . D.parseFingerprint . Text.pack

data CheckedContract = CheckedContract Description DataType SchemaMetadata Shape ContractId deriving (Eq, Show)

rootType :: CheckedContract -> DataType
rootType (CheckedContract _ t _ _ _) = t
metadataOf :: CheckedContract -> SchemaMetadata
metadataOf (CheckedContract _ _ m _ _) = m
contractShape :: CheckedContract -> Shape
contractShape (CheckedContract _ _ _ s _) = s
contractId :: CheckedContract -> ContractId
contractId (CheckedContract _ _ _ _ i) = i

descriptionOf :: CheckedContract -> Description
descriptionOf (CheckedContract description _ _ _ _) = description

contractFingerprint :: ContractId -> String
contractFingerprint = Text.unpack . D.fingerprint

checkContract :: Description -> SchemaMetadata -> Either [Diagnostic] CheckedContract
checkContract description meta = either (Left . pure . errorDiagnostic "schema.incoherent") Right $ do
  either (Left . Text.unpack) Right (D.validateDescription description)
  let root = descriptionType description
  validateStructure root
  let SchemaMetadata roles assignments = meta
      roleNames = [Text.unpack n | RoleDecl n _ _ <- roles]
  unique "role names" roleNames
  unless (all (not . null) roleNames) (Left "role names must not be empty")
  either (Left . Text.unpack) Right (checkFieldRoles [description] roles assignments)
  shape <- shapeOf root
  pure (CheckedContract description root meta shape (D.contractIdentity description meta))

unique :: (Eq a, Show a) => String -> [a] -> Either String ()
unique label xs = unless (length (nub xs) == length xs) (Left ("duplicate " ++ label ++ ": " ++ show xs))

validateStructure :: DataType -> Either String ()
validateStructure root = do
  _ <- shapeOf root
  forM_ (reachableTypes root) $ \t -> case t of
    Algebraic name _ cs -> do
      unless (not (null cs)) (Left (name ++ ": empty constructor set"))
      unique (name ++ " constructor tags") [shortName n | Constructor n _ <- cs]
      forM_ cs $ \(Constructor n fs) -> do
        unique (n ++ " fields") [f | (Just f,_) <- fs]
        unless (all (not . null) [f | (Just f,_) <- fs]) (Left (n ++ ": empty field name"))
    _ -> pure ()

shortName :: String -> String
shortName = reverse . takeWhile (/= '.') . reverse
