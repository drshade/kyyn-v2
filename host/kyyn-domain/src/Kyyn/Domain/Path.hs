module Kyyn.Domain.Path
  ( DirectoryScope, RelativePath, SourcePath, directoryScope, relativePath, sourcePath, scopePath, relativeName
  , sourceName, scopedPath, scopedSourcePath ) where

import System.FilePath (isAbsolute, normalise, (</>))

newtype DirectoryScope = DirectoryScope FilePath deriving (Eq, Show)
newtype RelativePath = RelativePath FilePath deriving (Eq, Ord, Show)
-- | A file below an external source folder. KB and Git paths keep 'RelativePath';
-- a source folder is someone else's tree, so any name it can hold as text is valid.
newtype SourcePath = SourcePath FilePath deriving (Eq, Ord, Show)

directoryScope :: FilePath -> Either String DirectoryScope
directoryScope path
  | isAbsolute path && '\0' `notElem` path = Right (DirectoryScope (normalise path))
  | otherwise = Left "directory scope must be an absolute path"

relativePath :: FilePath -> Either String RelativePath
relativePath path
  | null path || isAbsolute path || any (`elem` path) ['\\', '\0', ':'] = invalid
  | any (`elem` ["", ".", ".."]) (segments path) = invalid
  | otherwise = Right (RelativePath path)
  where
    invalid = Left "file path must contain nonempty relative components, without . or .."

-- File names that are not valid UTF-8 reach Haskell as lone surrogates. They
-- cannot become evidence identifiers, so they are refused by name.
sourcePath :: FilePath -> Either String SourcePath
sourcePath path
  | any (\character -> character >= '\xD800' && character <= '\xDFFF') path =
      Left ("source file name is not valid UTF-8: " ++ show path)
  | null path || isAbsolute path || '\0' `elem` path || any (`elem` ["", ".", ".."]) (segments path) =
      Left ("source file path must be relative, with nonempty components other than . and ..: " ++ show path)
  | otherwise = Right (SourcePath path)

segments :: FilePath -> [FilePath]
segments value = case break (== '/') value of
  (part, []) -> [part]
  (part, _:rest) -> part : segments rest

scopePath :: DirectoryScope -> FilePath
scopePath (DirectoryScope path) = path

relativeName :: RelativePath -> FilePath
relativeName (RelativePath path) = path

scopedPath :: DirectoryScope -> RelativePath -> FilePath
scopedPath scope path = scopePath scope </> relativeName path

sourceName :: SourcePath -> FilePath
sourceName (SourcePath path) = path

scopedSourcePath :: DirectoryScope -> SourcePath -> FilePath
scopedSourcePath scope path = scopePath scope </> sourceName path
