{-# LANGUAGE OverloadedRecordDot #-}

module Vira.Web.Pages.JobPage where

import Control.Concurrent.Async qualified as Async
import Data.Text qualified as T
import Data.Time (diffUTCTime)
import Effectful (Eff)
import Effectful.Colog.Simple (withLogContext)
import Effectful.Concurrent.Async (async)
import Effectful.Error.Static (throwError)
import Effectful.FileSystem (doesDirectoryExist, doesFileExist)
import Effectful.Git (BranchName, Commit (..), RepoName)
import Effectful.Reader.Dynamic qualified as ER
import Htmx.Lucid.Core (hxSwapS_, hxTarget_)
import Htmx.Lucid.Extra (hxDisabledElt_)
import Htmx.Servant.Response
import Htmx.Swap (Swap (InnerHTML))
import LogSink (Sink (..), sinkWrite)
import LogSink.Handle (drainHandleWith)
import Lucid
import Lucid.Htmx.Contrib (hxPostSafe_)
import Servant hiding (throwError)
import Servant.API.ContentTypes.Lucid (HTML)
import Servant.Server.Generic (AsServer)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process qualified as Process
import Vira.App qualified as App
import Vira.App.CLI (WebSettings)
import Vira.CI.Client qualified as Client
import Vira.Lib.TimeExtra (formatDuration)
import Vira.State.Acid qualified as St
import Vira.State.Core qualified as St
import Vira.State.Type (JobId)
import Vira.Supervisor.Task qualified as Supervisor
import Vira.Web.LinkTo.Type qualified as LinkTo
import Vira.Web.Lucid (AppHtml, getLink, runAppHtml)
import Vira.Web.Pages.JobLog qualified as JobLog
import Vira.Web.Stack qualified as Web
import Vira.Web.Widgets.Button qualified as W
import Vira.Web.Widgets.Card qualified as W
import Vira.Web.Widgets.Commit qualified as W
import Vira.Web.Widgets.Form qualified as W
import Vira.Web.Widgets.Layout qualified as W
import Vira.Web.Widgets.Modal (ErrorModal, viraGlobalModalId)
import Vira.Web.Widgets.Status qualified as W
import Vira.Web.Widgets.Time qualified as Time
import Web.FormUrlEncoded (FromForm (fromForm), parseUnique)
import Web.TablerIcons.Outline qualified as Icon
import Prelude hiding (asks, for_)

type FormReq a = ReqBody '[FormUrlEncoded] a

data StartArtInput = StartArtInput
  { merchantId :: Text
  , flowType :: Text
  , subFlowType :: Text
  , timeDuration :: Text
  }

instance FromForm StartArtInput where
  fromForm form =
    StartArtInput
      <$> parseUnique "merchantId" form
      <*> parseUnique "flowType" form
      <*> parseUnique "subFlowType" form
      <*> parseUnique "timeDuration" form

data Routes mode = Routes
  { -- Trigger a new build
    _build :: mode :- "new" :> Capture "repo" RepoName :> Capture "branch" BranchName :> Post '[HTML] (Headers '[HXRefresh] Text)
  , -- View a job
    _view :: mode :- Capture "job" JobId :> Get '[HTML] (Html ())
  , -- Log routes
    _log :: mode :- Capture "job" JobId :> "log" :> NamedRoutes JobLog.Routes
  , -- Kill an active job
    _kill :: mode :- Capture "job" JobId :> Post '[HTML] (Headers '[HXRefresh] Text)
  , -- Start ART for a completed successful job
    _startArt :: mode :- Capture "job" JobId :> "start-art" :> FormReq StartArtInput :> Post '[HTML] (Headers '[HXRefresh] (Maybe ErrorModal))
  , -- Stop ART process-compose stack for a job
    _stopArt :: mode :- Capture "job" JobId :> "stop-art" :> Post '[HTML] (Headers '[HXRefresh] (Maybe ErrorModal))
  }
  deriving stock (Generic)

handlers :: App.GlobalSettings -> App.ViraRuntimeState -> WebSettings -> Routes AsServer
handlers globalSettings viraRuntimeState webSettings = do
  Routes
    { _build = \x y -> Web.runAppInServant globalSettings viraRuntimeState webSettings (buildHandler x y)
    , _view = Web.runAppInServant globalSettings viraRuntimeState webSettings . runAppHtml . viewHandler
    , _log = JobLog.handlers globalSettings viraRuntimeState webSettings
    , _kill = Web.runAppInServant globalSettings viraRuntimeState webSettings . killHandler
    , _startArt = \jobId -> Web.runAppInServant globalSettings viraRuntimeState webSettings . startArtHandler jobId
    , _stopArt = Web.runAppInServant globalSettings viraRuntimeState webSettings . stopArtHandler
    }

buildHandler :: RepoName -> BranchName -> Eff Web.AppServantStack (Headers '[HXRefresh] Text)
buildHandler repoName branchName =
  withLogContext [("repo", show repoName), ("branch", show branchName)] $ do
    branch <- App.query (St.GetBranchByNameA repoName branchName) >>= maybe (throwError $ err404 {errBody = "No such branch"}) pure
    Client.enqueueJob repoName branchName branch.headCommit.id
    pure $ addHeader True "Ok"

viewHandler :: JobId -> AppHtml ()
viewHandler jobId = do
  job <- lift $ App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
  let crumbs =
        [ LinkTo.RepoListing
        , LinkTo.Repo job.repo
        , LinkTo.RepoBranch job.repo job.branch
        , LinkTo.Job jobId
        ]
  W.layout crumbs $ viewJob job

killHandler :: JobId -> Eff Web.AppServantStack (Headers '[HXRefresh] Text)
killHandler jobId = do
  supervisor <- ER.asks App.supervisor
  Supervisor.killTask supervisor jobId
  pure $ addHeader True "Killed"

startArtHandler :: JobId -> StartArtInput -> Eff Web.AppServantStack (Headers '[HXRefresh] (Maybe ErrorModal))
startArtHandler jobId input =
  withLogContext [("job", show jobId)] $ do
    job <- App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure
    case job.jobStatus of
      St.JobFinished St.JobSuccess _ -> pass
      _ -> throwError $ err409 {errBody = "Start ART is only available for successful jobs"}
    unless (startArtInputValid input) $
      throwError $
        err400 {errBody = "merchantId, flowType, subFlowType, and timeDuration are required"}

    let projectDir = job.jobWorkingDir </> "project"
    exists <- doesDirectoryExist projectDir
    unless exists $
      throwError $
        err404 {errBody = "Job project directory not found"}
    void $
      async $
        runLoggedProcess
          jobId
          projectDir
          (job.jobWorkingDir </> "output.log")
          [ ""
          , "=== ART start requested ==="
          , "merchantId: " <> input.merchantId
          , "flowType: " <> input.flowType
          , "subFlowType: " <> input.subFlowType
          , "timeDuration: " <> input.timeDuration
          , "command: nix develop --command just run-art "
              <> input.merchantId
              <> " "
              <> input.flowType
              <> " "
              <> input.subFlowType
              <> " "
              <> input.timeDuration
          ]
          (renderArtResult "start")
          ( ( Process.proc
                "nix"
                [ "develop"
                , "--command"
                , "just"
                , "run-art"
                , toString input.merchantId
                , toString input.flowType
                , toString input.subFlowType
                , toString input.timeDuration
                ]
            )
              { Process.cwd = Just projectDir
              , Process.std_out = Process.CreatePipe
              , Process.std_err = Process.CreatePipe
              }
          )

    pure $ addHeader True Nothing

stopArtHandler :: JobId -> Eff Web.AppServantStack (Headers '[HXRefresh] (Maybe ErrorModal))
stopArtHandler jobId =
  withLogContext [("job", show jobId)] $ do
    job <- App.query (St.GetJobA jobId) >>= maybe (throwError err404) pure

    let projectDir = job.jobWorkingDir </> "project"
        processComposeSocket = projectDir </> "data" </> "process-compose" </> "services.sock"
    projectDirExists <- doesDirectoryExist projectDir
    unless projectDirExists $
      throwError $
        err404 {errBody = "Job project directory not found"}
    socketExists <- doesFileExist processComposeSocket
    unless socketExists $
      throwError $
        err404 {errBody = "ART process-compose socket not found"}

    void $
      async $
        runLoggedProcess
          jobId
          projectDir
          (job.jobWorkingDir </> "output.log")
          [ ""
          , "=== ART stop requested ==="
          , "socket: " <> toText processComposeSocket
          , "command: process-compose down -u " <> toText processComposeSocket
          ]
          (renderArtResult "stop")
          ( (Process.proc "process-compose" ["down", "-u", processComposeSocket])
              { Process.cwd = Just projectDir
              , Process.std_out = Process.CreatePipe
              , Process.std_err = Process.CreatePipe
              }
          )

    pure $ addHeader True Nothing

runLoggedProcess :: JobId -> FilePath -> FilePath -> [Text] -> (ExitCode -> [Text]) -> Process.CreateProcess -> Eff Web.AppServantStack ()
runLoggedProcess jobId cwd outputLog startLines finishLines processSpec =
  withLogContext [("job", show jobId), ("cwd", toText cwd)] $ do
    let sink =
          Sink
            { sinkWrite = \line -> appendFileText outputLog (line <> "\n")
            , sinkFlush = pass
            , sinkClose = pass
            }
    liftIO $ do
      forM_ startLines (sinkWrite sink)
      (_, mStdoutH, mStderrH, ph) <- Process.createProcess processSpec
      stdoutH <- maybe (fail "Expected stdout handle") pure mStdoutH
      stderrH <- maybe (fail "Expected stderr handle") pure mStderrH
      exitCode <- Async.withAsync (drainHandleWith Prelude.id stdoutH sink) $ \stdoutAsync ->
        Async.withAsync (drainHandleWith Prelude.id stderrH sink) $ \stderrAsync -> do
          exitCode <- Process.waitForProcess ph
          Async.wait stdoutAsync
          Async.wait stderrAsync
          pure exitCode
      forM_ (finishLines exitCode) (sinkWrite sink)

startArtInputValid :: StartArtInput -> Bool
startArtInputValid input =
  not $ any (T.null . T.strip) [input.merchantId, input.flowType, input.subFlowType, input.timeDuration]

renderArtResult :: Text -> ExitCode -> [Text]
renderArtResult action = \case
  ExitSuccess ->
    [ "result: ART " <> action <> " completed successfully"
    , "=== ART " <> action <> " finished ==="
    ]
  ExitFailure code ->
    [ "result: ART " <> action <> " failed"
    , "exitCode: " <> show code
    , "=== ART " <> action <> " finished ==="
    ]

viewJob :: St.Job -> AppHtml ()
viewJob job = do
  let jobActive = St.jobIsActive job
      startArtEnabled = case job.jobStatus of
        St.JobFinished St.JobSuccess _ -> True
        _ -> False
      stopArtEnabled = startArtEnabled

  W.viraSection_ [] $ do
    div_ [class_ "grid gap-6 [grid-template-columns:minmax(0,1fr)_26rem] items-start"] $ do
      div_ [class_ "space-y-6 min-w-0"] $ do
        W.viraPageHeader_ ("Job #" <> (toText @String $ show job.jobId)) $ do
          div_ [class_ "space-y-4"] $ do
            div_ [class_ "flex items-start justify-between gap-4"] $ do
              div_ [class_ "flex min-w-0 items-center space-x-4"] $ do
                span_ "Commit:"
                W.viraCommitInfo_ job.commit
              div_ [class_ "shrink-0"] $
                viewJobStatus job.jobStatus

            div_ [class_ "flex flex-wrap items-center gap-x-6 gap-y-3 border-t pt-3 text-sm text-gray-600 dark:border-gray-700 dark:text-gray-300"] $ do
              div_ [class_ "flex items-center space-x-2"] $ do
                span_ [class_ "font-medium"] "Started:"
                Time.viraUTCTime_ job.jobCreatedTime
              case St.jobEndTime job of
                Just endTime -> do
                  div_ [class_ "flex items-center space-x-2"] $ do
                    span_ [class_ "font-medium"] "Finished:"
                    Time.viraUTCTime_ endTime
                  div_ [class_ "flex items-center space-x-2"] $ do
                    span_ [class_ "font-medium"] "Duration:"
                    let duration = diffUTCTime endTime job.jobCreatedTime
                    span_
                      [ class_ "cursor-help"
                      , title_ "Total time from job creation to completion"
                      ]
                      $ toHtml
                      $ formatDuration duration
                Nothing ->
                  div_ [class_ "flex items-center space-x-2"] $ do
                    span_ [class_ "font-medium"] "Status:"
                    case job.jobStatus of
                      St.JobStale -> span_ [class_ "text-gray-500 dark:text-gray-400"] "Stale"
                      St.JobPending -> span_ [class_ "text-gray-500 dark:text-gray-400"] "In progress"
                      St.JobRunning -> span_ [class_ "text-gray-500 dark:text-gray-400"] "In progress"
                      St.JobFinished {} -> span_ [class_ "text-gray-500 dark:text-gray-400"] "In progress" -- Should not happen due to outer case
        W.viraCard_ [class_ "p-6"] $ do
          JobLog.view job

      div_ [class_ "space-y-4 min-w-0"] $ do
        startArtLink <- lift $ getLink $ LinkTo.StartArt job.jobId
        stopArtLink <- lift $ getLink $ LinkTo.StopArt job.jobId
        W.viraCard_ [class_ "p-5"] $ do
          h3_ [class_ "mb-4 text-sm font-semibold text-gray-900 dark:text-gray-100"] "ART Controls"
          form_
            [ hxPostSafe_ startArtLink
            , hxTarget_ ("#" <> viraGlobalModalId)
            , hxSwapS_ InnerHTML
            , hxDisabledElt_ "find button"
            , class_ "space-y-3"
            ]
            $ do
              div_ [class_ "grid grid-cols-1 gap-3"] $ do
                W.viraFormGroup_
                  (W.viraLabel_ [for_ "art-merchant-id"] "Merchant ID")
                  ( artSelect_
                      [ id_ "art-merchant-id"
                      , name_ "merchantId"
                      , required_ ""
                      ]
                      $ option_ [value_ "flipkart", selected_ "selected"] "flipkart"
                  )
                W.viraFormGroup_
                  (W.viraLabel_ [for_ "art-flow-type"] "Flow Type")
                  ( artSelect_
                      [ id_ "art-flow-type"
                      , name_ "flowType"
                      , required_ ""
                      ]
                      $ option_ [value_ "NTB", selected_ "selected"] "NTB"
                  )
                W.viraFormGroup_
                  (W.viraLabel_ [for_ "art-sub-flow-type"] "Sub Flow Type")
                  ( artSelect_
                      [ id_ "art-sub-flow-type"
                      , name_ "subFlowType"
                      , required_ ""
                      ]
                      $ option_ [value_ "CHECKOUT", selected_ "selected"] "CHECKOUT"
                  )
                W.viraFormGroup_
                  (W.viraLabel_ [for_ "art-time-duration"] "Time Duration")
                  (W.viraInput_ [type_ "text", id_ "art-time-duration", name_ "timeDuration", value_ "1", required_ "", class_ "px-3 py-2"])
              div_ [class_ "flex flex-wrap items-center gap-3 pt-1"] $ do
                W.viraButton_
                  W.ButtonPrimary
                  ([type_ "submit", title_ "Start ART"] <> [disabled_ "disabled" | not startArtEnabled])
                  "Start ART"
                W.viraRequestButton_
                  W.ButtonSecondary
                  stopArtLink
                  ([title_ "Stop ART"] <> [disabled_ "disabled" | not stopArtEnabled])
                  "Stop ART"
                when jobActive $ do
                  killLink <- lift $ getLink $ LinkTo.Kill job.jobId
                  W.viraRequestButton_
                    W.ButtonDestructive
                    killLink
                    [title_ "Kill this job"]
                    $ do
                      W.viraButtonIcon_ $ toHtmlRaw Icon.ban
                      "Kill Job"
artSelect_ :: forall {result}. (Term [Attributes] result) => [Attributes] -> result
artSelect_ attrs =
  select_
    ( [ class_ "block w-full px-4 py-3 text-sm border border-gray-300 dark:border-gray-600 rounded-lg shadow-sm bg-white dark:bg-gray-700 dark:text-gray-100 focus:outline-none focus:ring-2 focus:ring-brand-500 focus:border-brand-500 transition-colors duration-200"
      ]
        <> attrs
    )

viewJobStatus :: (Monad m) => St.JobStatus -> HtmlT m ()
viewJobStatus status = do
  W.viraStatusBadge_ status
