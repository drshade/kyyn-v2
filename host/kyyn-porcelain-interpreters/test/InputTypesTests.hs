-- Stored-shape scaffolding: compile the emitted declarations with GHC, and reject
-- shapes that cannot be represented faithfully. No old application is supplied.
{-# LANGUAGE OverloadedStrings #-}
module Main (main) where
import Control.Monad (unless, forM_)
import qualified Data.ByteString as Bytes
import Data.Either (isLeft)
import Kyyn.Build.Language (guestLanguageFlags)
import Kyyn.Domain.StoredSnapshot
import Kyyn.Domain.FileTree (files)
import Kyyn.Domain.Path (relativeName)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Porcelain.Protocol.InputTypes
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), takeDirectory)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import System.Exit (ExitCode(..))

main :: IO ()
main = do
  let snapshotOf rows = do
        knowledge <- traverse K.parseRow rows >>= K.knowledge
        pure (StoredSnapshot knowledge [])
  snapshot <- right (snapshotOf
    ["[\"one\",\"attachment\",[\"blob\",[\"record\",[[\"mediaType\",\"text/plain\"],[\"name\",[\"none\"]],[\"sha256\",\"0000000000000000000000000000000000000000000000000000000000000000\"],[\"size\",[\"scalar\",\"integer\",[],\"0\"]]]]]]",
     "[\"one\",\"name\",\"Lee\"]","[\"two\",\"count\",[\"scalar\",\"integer\",[],\"4\"]]",
     "[\"one\",\"person\",[\"record\",[[\"aliases\",[\"list\",[]]],[\"manager\",[\"none\"]],[\"status\",[\"case\",\"Pending\"]]]]]",
     "[\"two\",\"person\",[\"record\",[[\"aliases\",[\"list\",[\"B\"]]],[\"manager\",[\"some\",[\"ref\",\"one\"]]],[\"status\",[\"case\",\"Finished\",true]]]]]",
     "[\"two\",\"amount\",[\"scalar\",\"decimal\",[\"100\"],\"1.23\"]]"])
  (tree,warnings) <- right (scaffoldInputTypes "fixture-base" snapshot)
  assert "unexpected warning" (null warnings)
  assert "unexpected partial carrier set" (length (files tree) == 5)
  withSystemTempDirectory "kyyn-input-types" $ \directory -> do
    forM_ (files tree) $ \(path,bytes) -> do
      let destination = directory </> relativeName path
      createDirectoryIfMissing True (takeDirectory destination)
      Bytes.writeFile destination bytes
    (exit,output,errors) <- readProcessWithExitCode "cabal"
      (["exec","--","ghc"] ++ guestLanguageFlags ++ ["-fno-code","-Wall","-Werror","-package","kyyn-sdk","-i" ++ directory,
        "-outputdir",directory] ++ [directory </> relativeName path | (path,_) <- files tree]) ""
    assert ("Generated declarations do not compile: " ++ output ++ errors) (exit == ExitSuccess)
  let reject label values = do
        stored <- right (snapshotOf ["[\"one\",\"x\"," <> v <> "]" | v <- values])
        assert label (isLeft (scaffoldInputTypes "base" stored))
  reject "illegal field silently renamed" ["[\"record\",[[\"type\",true]]]"]
  reject "unrepresentable single union invented" ["[\"case\",\"Only\"]"]
  reject "illegal constructor silently renamed" ["[\"case\",\"lowercase\"]","[\"case\",\"Other\"]"]
  reject "nested constructor collision accepted"
    ["[\"record\",[[\"first\",[\"case\",\"Yes\"]],[\"second\",[\"case\",\"No\"]]]]",
     "[\"record\",[[\"first\",[\"case\",\"No\"]],[\"second\",[\"case\",\"Yes\"]]]]"]
  reject "heterogeneous values guessed" ["true","\"one\""]
  reject "missing list evidence" ["[\"list\",[]]"]
  reject "missing optional evidence" ["[\"none\"]"]
  putStrLn "Stored input declarations compile and unsupported shapes are diagnosed"
assert :: String -> Bool -> IO ()
assert message condition = unless condition (fail message)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
