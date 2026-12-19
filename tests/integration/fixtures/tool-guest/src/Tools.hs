module Tools (Args, Result, count, listCount) where

import Kyyn.Connectors (Tool, files)
import qualified Kyyn.Plugins.P_local_file.Files as Files
import qualified Kyyn.Plugins.P_local_file.Files.Evidence as Evidence
import Kyyn.Plugin (FetchError)
import Kyyn.Mandate (Caller)
import qualified Kyyn.Agentic

type Args = ()
type Result = Integer

count :: Caller -> Args -> Tool (Either FetchError Result)
count _ () = Files.count files ()

listCount :: Caller -> Args -> Tool (Either FetchError Result)
listCount _ () = fmap (fmap (toInteger . length)) (Evidence.listEvidenceIds files)
