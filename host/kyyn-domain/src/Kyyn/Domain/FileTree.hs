module Kyyn.Domain.FileTree (FileTree, fileTree, files, FileChange(..), treeChanges) where

import Data.ByteString (ByteString)
import Data.List (nub, isPrefixOf, sortOn)
import Kyyn.Domain.Path (RelativePath, relativeName)

newtype FileTree = FileTree [(RelativePath, ByteString)] deriving (Eq, Show)

files :: FileTree -> [(RelativePath, ByteString)]
files (FileTree entries) = entries

fileTree :: [(RelativePath, ByteString)] -> Either String FileTree
fileTree entries
  | length names /= length (nub names) = Left "Duplicate file paths"
  | or [ (a ++ "/") `isPrefixOf` b | a <- names, b <- names ] = Left "File/directory collision"
  | otherwise = Right (FileTree (sortOn fst entries))
  where names = map (relativeName . fst) entries

data FileChange = FileAdded | FileRemoved | FileReplaced ByteString ByteString deriving (Eq, Show)

-- Paths whose presence or bytes differ, from the first tree to the second, in path order.
treeChanges :: FileTree -> FileTree -> [(RelativePath, FileChange)]
treeChanges (FileTree before) (FileTree after) = merge before after
  where
    merge [] new = [(path, FileAdded) | (path, _) <- new]
    merge old [] = [(path, FileRemoved) | (path, _) <- old]
    merge old@((left, was):olds) new@((right, now):news) = case compare left right of
      LT -> (left, FileRemoved) : merge olds new
      GT -> (right, FileAdded) : merge old news
      EQ | was == now -> merge olds news
         | otherwise -> (left, FileReplaced was now) : merge olds news
