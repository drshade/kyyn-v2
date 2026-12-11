module Kyyn.Domain.PluginPackage (installedPackageTree) where

import Data.ByteString (ByteString)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Domain.Path (relativePath, relativeName)
import Kyyn.Domain.Plugin (PluginManifest, entryModule)
import Kyyn.Domain.Root (pluginSourceLocation, pluginOriginLocation)

-- The files an installed package holds in a KB: the package source below the
-- plugin source location, plus its encoded origin. The manifest's entry module
-- must be present in the source.
installedPackageTree :: PluginManifest -> FileTree -> ByteString -> Either [Diagnostic] FileTree
installedPackageTree manifest source origin = do
  entry <- checked (relativePath ("src/" ++ map modulePath (entryModule manifest) ++ ".hs"))
  case lookup entry (files source) of
    Nothing -> Left [errorDiagnostic "plugin.entry-missing" ("Missing entry source: " ++ relativeName entry)]
    Just _ -> do
      copied <- traverse (\(path, bytes) -> do
        target <- checked (relativePath (relativeName pluginSourceLocation ++ "/" ++ relativeName path))
        pure (target, bytes)) (files source)
      checked (fileTree ((pluginOriginLocation, origin) : copied))
  where
    modulePath '.' = '/'
    modulePath c = c
    checked = either (Left . pure . errorDiagnostic "plugin.path-invalid") Right
