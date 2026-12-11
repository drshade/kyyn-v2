{-# LANGUAGE DeriveAnyClass, OverloadedRecordDot #-}
module Kyyn.Domain.GuestApi
  ( ApiModule, ApiSymbol, ModuleDescription(..), ExportDescription(..), ExportKind(..), WorkspaceCatalogue(..)
  , ApiSelection(..), ApiOrigin(..), ApiEntry(..)
  , listModules, findModule, findSymbol ) where

import qualified Data.Text as Text
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Types.Guest (ModuleDescription(..), ExportDescription(..), ExportKind(..))
import Kyyn.Domain.Evolution (EvolutionWorkspace)
import Kyyn.Domain.Git (GitRevision)

data WorkspaceCatalogue = WorkspaceCatalogue
  { workspace :: EvolutionWorkspace, beforeRevision :: GitRevision, modules :: [ApiModule] }
  deriving (Eq, Show)

-- Discovery uses the compiler-owned protocol descriptions directly.
type ApiModule = ModuleDescription
type ApiSymbol = ExportDescription

data ApiSelection = ListApiModules | InspectApiModule String | InspectApiSymbol String
  deriving (Eq, Show)
data ApiOrigin = SdkOrigin | GeneratedOrigin | KbOrigin | PluginOrigin deriving (Eq, Show)
data ApiEntry = ApiEntry ApiOrigin ApiModule deriving (Eq, Show)

listModules :: [ApiModule] -> [String]
listModules = map (Text.unpack . moduleName)

findModule :: [ApiModule] -> String -> Either [Diagnostic] ApiModule
findModule catalogue selected = case [m | m <- catalogue, Text.unpack m.moduleName == selected] of
  [m] -> Right m
  _ -> Left [errorDiagnostic "guest.module-not-found"
    ("Unknown guest module " ++ selected ++ "; use guest module list")]

findSymbol :: [ApiModule] -> String -> Either [Diagnostic] (String,[ApiSymbol])
findSymbol catalogue selected =
  case [(Text.unpack m.moduleName,s) | m <- catalogue, s <- m.moduleExports,
          Text.unpack m.moduleName ++ "." ++ Text.unpack s.exportName == selected] of
    [] -> Left [errorDiagnostic "guest.symbol-not-found"
      ("Unknown guest symbol " ++ selected ++ "; use guest module show MODULE")]
    found@((m,_):_) -> Right (m,map snd found)
