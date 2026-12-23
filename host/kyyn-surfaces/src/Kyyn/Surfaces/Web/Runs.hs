{-# LANGUAGE OverloadedRecordDot, OverloadedStrings #-}
module Kyyn.Surfaces.Web.Runs (RunContent(..), runIndex, runPage) where

import Kyyn.Surfaces.Flows (callerText)
import Control.Monad (forM_)
import Data.Aeson (Value, encode)
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Lucid
import Lucid.Base (makeAttribute)
import Network.HTTP.Types (urlEncode)
import Kyyn.Domain.Recipe (RecipeId(..))
import Kyyn.Domain.Diagnostic (Diagnostic(..))
import Kyyn.Domain.FlowInstance (flowInstanceIdText)
import Kyyn.Domain.RecipeRun
import Kyyn.Domain.Evolution (evolutionIdName)
import Kyyn.Surfaces.Web.Flows (flowLink)
import Kyyn.Surfaces.Web.Inspection (pageDocument)
import Kyyn.Types.KnowledgeBase (FlowEntryRef(..))
import Kyyn.Domain.Git (revisionName)
import Kyyn.Domain.CompiledProgram (BuildIdentity(..))

data RunContent = RunHtml (Html ()) | RunJson Value

runIndex :: Maybe RecipeId -> RecipeRunListing -> Html ()
runIndex selected listing = document "Recipe runs" $ do
  let runs = listing.runs
  forM_ listing.unavailable $ \problem -> p_ [class_ "diagnostic"] (toHtml ("Recording unavailable: " <> problem.message))
  case selected of
    Nothing -> mempty
    Just (RecipeId name) -> p_ $ do
      toHtml ("Recipe: " <> name <> " · ")
      a_ [href_ "/runs"] "All runs"
  if null runs then p_ "No runs recorded yet." else table_ $ do
    thead_ $ tr_ $ mapM_ th_ ["Recipe / run", "Started", "Outcome", "Events", "Draft"]
    tbody_ $ forM_ runs $ \run -> tr_ $ do
      let RecipeId name = run.header.recipe
      td_ $ do
        a_ [href_ (runLink run.header.runId)] (toHtml (name <> " · " <> Text.pack (runIdText run.header.runId)))
      td_ (toHtml run.header.startedAt)
      td_ (toHtml (status run.status))
      td_ (toHtml (show run.eventCount))
      td_ $ case run.status of
        Completed draft -> a_ [href_ ("/evolutions/" <> Text.pack (evolutionIdName draft))] (toHtml (evolutionIdName draft))
        _ -> "—"

-- The second argument is the summary's JSON form, embedded for the viewer script.
runPage :: RecipeRunSummary -> Value -> Html ()
runPage run summary = document name $ do
  p_ [class_ "muted"] $ do
    toHtml (Text.pack (runIdText run.header.runId) <> " · " <> run.header.startedAt <> " · ")
    a_ [href_ ("/runs?recipe=" <> Text.decodeUtf8 (urlEncode True (Text.encodeUtf8 name)))] "Matching runs"
  forM_ run.header.instanceId $ \identity -> p_ $ "Interactive instance: " >> a_ [href_ (flowLink identity)] (toHtml (flowInstanceIdText identity))
  textarea_ [id_ "run-data", style_ "display:none", makeAttribute "aria-hidden" "true"]
    (toHtml (Text.decodeUtf8 (Bytes.toStrict (encode summary))))
  div_ [id_ "run-viewer"] $ do
    p_ [id_ "run-message", role_ "status"] "Loading recorded events…"
    div_ [class_ "toolbar"] $ do
      button_ [id_ "run-follow", type_ "button"] "Follow live"
      button_ [id_ "run-play", type_ "button"] "Play"
      label_ $ do
        "Speed "
        select_ [id_ "run-speed"] $ forM_ ["0.5","1","2","5","10"] $ \speed ->
          option_ ([value_ speed] ++ [selected_ "" | speed == "1"]) (toHtml (speed <> "×"))
      button_ [id_ "run-fit", type_ "button"] "Fit diagram"
      button_ [id_ "run-zoom-in", type_ "button"] "+"
      button_ [id_ "run-zoom-out", type_ "button"] "−"
    label_ [class_ "timeline"] $ do
      "Recorded time "
      input_ [id_ "run-seek", type_ "range", min_ "0", max_ "0", step_ "1", value_ "0"]
      output_ [id_ "run-time"] "0.00 s"
    div_ [id_ "run-outcome"] mempty
    div_ [class_ "run-layout"] $ do
      section_ [class_ "diagram", id_ "run-diagram", makeAttribute "aria-label" "Recorded flow graph"] mempty
      aside_ [id_ "run-inspector", makeAttribute "hidden" ""] mempty
    details_ $ do
      summary_ "Recording context"
      let FlowEntryRef flow = run.header.flow
      dl_ $ forM_ [("Recipe",name),("Initiator",callerText run.header.caller),("Flow",flow),("Before",Text.pack (revisionName run.header.before)),
          ("Started",run.header.startedAt),("Build",Text.pack run.header.build.derivationPath),
          ("Output",Text.pack run.header.build.outputPath)] $ \(label,value) -> do
        dt_ (toHtml (label :: Text.Text)); dd_ (toHtml value)
  script_ [src_ "/_inspection/run-viewer.mjs", type_ "module"] ("" :: Text.Text)
  where RecipeId name = run.header.recipe

runLink :: RecipeRunId -> Text.Text
runLink identity = "/runs/" <> Text.pack (runIdText identity)
status :: RunStatus -> Text.Text
status Active = "Active"
status Interrupted = "Interrupted"
status (Completed _) = "Completed"
status Failed = "Failed"
status Cancelled = "Cancelled"
status (Suspended count) = "Suspended · waiting on " <> Text.pack (show count) <> (if count == 1 then " reply" else " replies")
status Returned = "Returned"
document :: Text.Text -> Html () -> Html ()
document title body = pageDocument Nothing Nothing title
  (link_ [rel_ "stylesheet", href_ "/_inspection/run-viewer.css"]) body
