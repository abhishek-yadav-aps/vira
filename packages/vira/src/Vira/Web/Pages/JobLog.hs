{-# LANGUAGE OverloadedRecordDot #-}

module Vira.Web.Pages.JobLog where

import Data.ByteString qualified as BS
import Data.Text qualified as Text
import Effectful (Eff)
import Effectful.Error.Static (throwError)
import Htmx.Lucid.Core (hxGet_, hxSwap_, hxTrigger_)
import Lucid
import Lucid.Htmx.Contrib (hyperscript_)
import Servant hiding (throwError)
import Servant.API.ContentTypes.Lucid (HTML)
import Servant.Server.Generic (AsServer)
import System.Directory qualified as Directory
import System.FilePath ((</>))
import System.Posix.IO qualified as Posix
import Vira.App qualified as App
import Vira.App.CLI (WebSettings)
import Vira.State.Acid qualified as St
import Vira.State.Type (Job, JobId)
import Vira.State.Type qualified as St
import Vira.Web.LinkTo.Type qualified as LinkTo
import Vira.Web.Lucid (AppHtml, getLinkUrl, runAppHtml)
import Vira.Web.Stack qualified as Web
import Vira.Web.Stream.Log qualified as Log
import Prelude hiding (ask, asks)

data Routes mode = Routes
  { -- Raw build log
    _rawLog :: mode :- "raw" :> Get '[PlainText] Text
  , -- Raw output.log
    _rawBuildLog :: mode :- "raw" :> "output" :> Get '[PlainText] Text
  , -- Raw art.log
    _rawArtLog :: mode :- "raw" :> "art" :> Get '[PlainText] Text
  , -- Rendered output.log fragment for polling static jobs
    _renderBuildLog :: mode :- "render" :> "output" :> Get '[HTML] (Html ())
  , -- Rendered art.log fragment for polling static jobs
    _renderArtLog :: mode :- "render" :> "art" :> Get '[HTML] (Html ())
  , -- Stream build log
    _streamLog :: mode :- "stream" :> Log.StreamRoute
  }
  deriving stock (Generic)

handlers :: App.GlobalSettings -> App.ViraRuntimeState -> WebSettings -> JobId -> Routes AsServer
handlers globalSettings viraRuntimeState webSettings jobId = do
  Routes
    { _rawLog = Web.runAppInServant globalSettings viraRuntimeState webSettings $ rawLogHandler jobId
    , _rawBuildLog = Web.runAppInServant globalSettings viraRuntimeState webSettings $ rawBuildLogHandler jobId
    , _rawArtLog = Web.runAppInServant globalSettings viraRuntimeState webSettings $ rawArtLogHandler jobId
    , _renderBuildLog = Web.runAppInServant globalSettings viraRuntimeState webSettings . runAppHtml $ renderBuildLogHandler jobId
    , _renderArtLog = Web.runAppInServant globalSettings viraRuntimeState webSettings . runAppHtml $ renderArtLogHandler jobId
    , _streamLog = Web.runStreamHandler globalSettings viraRuntimeState $ Log.streamRouteHandler jobId
    }

rawLogHandler :: JobId -> Eff Web.AppServantStack Text
rawLogHandler jobId = do
  job <- App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
  liftIO $ renderCombinedRawLog <$> readJobLogs job

rawBuildLogHandler :: JobId -> Eff Web.AppServantStack Text
rawBuildLogHandler jobId = do
  job <- App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
  liftIO $ readJobLogFile BuildLogFile job

rawArtLogHandler :: JobId -> Eff Web.AppServantStack Text
rawArtLogHandler jobId = do
  job <- App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
  liftIO $ readJobLogFile ArtLogFile job

renderBuildLogHandler :: JobId -> AppHtml ()
renderBuildLogHandler jobId = do
  job <- lift $ App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
  logText <- liftIO $ readJobLogFileForUi BuildLogFile job
  Log.renderLogLines [logText]

renderArtLogHandler :: JobId -> AppHtml ()
renderArtLogHandler jobId = do
  job <- lift $ App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
  logText <- liftIO $ readJobLogFileForUi ArtLogFile job
  Log.renderLogLines [placeholderWhenEmpty logText]

view :: Job -> AppHtml ()
view job = do
  let jobActive = St.jobIsActive job
  if jobActive
    then Log.viewStream job
    else viewStaticLog job

viewStaticLog :: Job -> AppHtml ()
viewStaticLog job = do
  logs <- liftIO $ readJobLogsForUi job
  buildRenderUrl <- lift $ getLinkUrl $ LinkTo.JobOutputLogRender job.jobId
  artRenderUrl <- lift $ getLinkUrl $ LinkTo.JobArtLogRender job.jobId
  renderStaticLogPanels buildRenderUrl artRenderUrl job logs

data JobLogFile = BuildLogFile | ArtLogFile
data JobLogs = JobLogs
  { buildLog :: Text
  , artLog :: Text
  }

readJobLogs :: Job -> IO JobLogs
readJobLogs job =
  JobLogs
    <$> readJobLogFile BuildLogFile job
    <*> readJobLogFile ArtLogFile job

readJobLogFile :: JobLogFile -> Job -> IO Text
readJobLogFile logFile job =
  readOptionalLogFile $ case logFile of
    BuildLogFile -> job.jobWorkingDir </> "output.log"
    ArtLogFile -> job.jobWorkingDir </> "project" </> "logs" </> "art.log"

readJobLogsForUi :: Job -> IO JobLogs
readJobLogsForUi job = do
  logs <- readJobLogs job
  pure $
    JobLogs
      { buildLog = tailTextLines visibleLogLineCount logs.buildLog
      , artLog = tailTextLines visibleLogLineCount logs.artLog
      }

readJobLogFileForUi :: JobLogFile -> Job -> IO Text
readJobLogFileForUi logFile job =
  tailTextLines visibleLogLineCount <$> readJobLogFile logFile job

renderCombinedRawLog :: JobLogs -> Text
renderCombinedRawLog logs =
  Text.concat
    [ "=== output.log ===\n\n"
    , logs.buildLog
    , "\n\n=== project/logs/art.log ===\n\n"
    , logs.artLog
    ]

renderStaticLogPanels :: Text -> Text -> Job -> JobLogs -> AppHtml ()
renderStaticLogPanels buildRenderUrl artRenderUrl job logs =
  div_ [id_ staticLogContainerId, class_ "space-y-6"] $ do
    renderStaticLogPanel
      (buildLogContentTargetId job.jobId)
      buildRenderUrl
      "Build Output"
      logs.buildLog
      (LinkTo.JobOutputLog job.jobId, "View Output Log →")
    renderStaticLogPanel
      (artLogContentTargetId job.jobId)
      artRenderUrl
      "ART Output"
      (placeholderWhenEmpty logs.artLog)
      (LinkTo.JobArtLog job.jobId, "View ART Log →")

renderStaticLogPanel :: Text -> Text -> Text -> Text -> (LinkTo.LinkTo, Text) -> AppHtml ()
renderStaticLogPanel contentTargetId renderUrl title logText (actionLinkTo, actionLabel) = do
  div_ [class_ "space-y-4"] $ do
    div_ [class_ "flex items-center justify-between"] $ do
      h4_ [class_ "text-sm font-semibold text-gray-700 uppercase tracking-wider"] $ toHtml title
      rawLogUrl <- lift $ getLinkUrl actionLinkTo
      a_
        [ target_ "blank"
        , class_ "text-sm text-gray-600 hover:text-brand-600 transition-colors font-medium"
        , href_ rawLogUrl
        ]
        $ toHtml actionLabel
    div_
      [ class_ "h-[28vh] overflow-y-auto overflow-x-hidden bg-gray-900 rounded-lg border border-gray-200 shadow-sm"
      , hyperscript_ "on htmx:afterSwap or load or mutation set my scrollTop to my scrollHeight"
      ]
      $ pre_ [class_ "text-gray-100 p-4 text-sm h-full whitespace-pre-wrap break-all m-0 font-mono leading-normal"]
      $ code_
        [ id_ contentTargetId
        , hxGet_ renderUrl
        , hxTrigger_ "load, every 2s"
        , hxSwap_ "innerHTML"
        ]
      $ Log.renderLogLines [logText]

placeholderWhenEmpty :: Text -> Text
placeholderWhenEmpty logText
  | Text.null logText = "No ART log yet."
  | otherwise = logText

staticLogContainerId :: Text
staticLogContainerId = "job-log-panels"

buildLogContentTargetId :: JobId -> Text
buildLogContentTargetId jobId = "job-log-output-" <> show jobId

artLogContentTargetId :: JobId -> Text
artLogContentTargetId jobId = "job-log-art-" <> show jobId

visibleLogLineCount :: Int
visibleLogLineCount = 20

tailTextLines :: Int -> Text -> Text
tailTextLines lineCount txt =
  let logLines = lines txt
      lineCountToDrop = max 0 (length logLines - lineCount)
   in unlines $ drop lineCountToDrop logLines

readOptionalLogFile :: FilePath -> IO Text
readOptionalLogFile path = do
  exists <- Directory.doesFileExist path
  if exists
    then decodeUtf8 <$> readLogFileShared path
    else pure ""

{- | Read a file that might be open for writing by another process.
Uses POSIX IO to bypass GHC's file locking mechanism.
-}
readLogFileShared :: FilePath -> IO ByteString
readLogFileShared path = do
  fd <- Posix.openFd path Posix.ReadOnly Posix.defaultFileFlags
  h <- Posix.fdToHandle fd
  content <- BS.hGetContents h
  -- Force strict evaluation before returning
  let !result = BS.copy content
  pure result
