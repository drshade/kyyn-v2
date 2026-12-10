-- Native text/fingerprint capture: stable reads, changed paths/contents and invalid
-- UTF-8 refusal. Source paths admit names KB paths refuse, such as colons and
-- backslashes. No guest compiler.

{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import Effectful (runEff)
import Kyyn.Domain.Path (directoryScope, relativePath, sourceName, sourcePath)
import Kyyn.Plumbing.Capability.FileAcquisition
import Kyyn.Plumbing.Interpreter.FileAcquisition (runFileAcquisitionIO)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)

main :: IO ()
main = withSystemTempDirectory "kyyn-file-acquisition-" $ \directory -> do
  let scope = either error id (directoryScope directory)
      path = either error id (sourcePath "source.txt")
      capture = runEff (runFileAcquisitionIO (readSourceText scope path))
      write = Bytes.writeFile (directory </> "source.txt")
  write "abc"
  first <- capture
  repeated <- capture
  unless (repeated == first) (fail "Stable file capture changed")
  case first of
    Right (CapturedText "abc" (EvidenceFingerprint token) resolved)
      | resolved == Text.pack (directory </> "source.txt") && Text.length token == 64 && Text.all (`elem` ("0123456789abcdef" :: String)) token -> pure ()
    _ -> fail "Expected captured content and lowercase SHA-256 fingerprint"
  Bytes.writeFile (directory </> "other.txt") "abc"
  moved <- runEff (runFileAcquisitionIO (readSourceText scope (either error id (sourcePath "other.txt"))))
  unless (moved /= first) (fail "Changed path did not change fingerprint")
  write "abcd"
  changed <- capture
  case changed of
    Right (CapturedText "abcd" token resolved) | first /= Right (CapturedText "abc" token resolved) -> pure ()
    _ -> fail "Changed bytes did not change captured text and fingerprint"
  write (Bytes.pack [255,254])
  invalid <- capture
  case invalid of
    Left _ -> pure ()
    Right _ -> fail "Invalid UTF-8 was captured as text"
  withSystemTempDirectory "kyyn-file-names-" $ \folder -> do
    let unusual = ["api/init(id:name:)/index.html","back\\slash.txt","new\nline.txt","spaced name.txt"]
        folderScope = either error id (directoryScope folder)
    mapM_ (\name -> createDirectoryIfMissing True (folder </> takeDirectory name) >> Bytes.writeFile (folder </> name) "text") unusual
    listed <- runEff (runFileAcquisitionIO (listSourceFiles folderScope True))
    case listed of
      Right names | map sourceName names == unusual -> mapM_ (\name -> do
        captured <- runEff (runFileAcquisitionIO (readSourceText folderScope name))
        case captured of
          Right (CapturedText "text" _ _) -> pure ()
          _ -> fail ("Listed source file was not readable: " ++ show name)) names
      other -> fail ("Unusual source file names were not listed in order: " ++ show (fmap (map sourceName) other))
  mapM_ (\name -> either (const (pure ())) (const (fail ("KB path rule admitted " ++ show name))) (relativePath name))
    ["init(id:name:)","back\\slash.txt"]
  mapM_ (\name -> either (const (pure ())) (const (fail ("Source path rule admitted " ++ show name))) (sourcePath name))
    ["","/absolute","a//b","a/./b","../a","nul\0name"]
  case sourcePath "bad\xDC80name" of
    Left message | "not valid UTF-8" `isInfixOf` message -> pure ()
    _ -> fail "A file name that is not valid UTF-8 was not refused by name"
  putStrLn "File acquisition: content/fingerprint capture, stable SHA-256, changes, invalid UTF-8 and unusual source file names passed."
