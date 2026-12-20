module Main (main) where

import qualified Cli
import qualified Api
import qualified Config
import qualified ForecastCache
import qualified History
import qualified Outbox
import qualified Srs
import qualified SubmitWorker
import qualified Tui
import Util (groupDigits, isRateLimit, median, shortErr, strPadLeft, strPadRight, trySync)

import Control.Applicative ((<|>))
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, when)
import System.Environment (lookupEnv)
import System.Exit (die)

import Data.Time (addUTCTime, diffUTCTime, getCurrentTime, getCurrentTimeZone, utcToLocalTime, TimeZone, UTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.List (intercalate, nub, sort, sortOn)
import Data.Maybe (fromMaybe, isJust)
import Numeric (showFFloat)
import System.IO (hFlush, hPutStr, hPutStrLn, stderr, stdout)
import Data.Map.Strict qualified as M
import qualified Data.Set as Set
import qualified Data.Text as T

main :: IO ()
main = do
  opts <- Cli.parseCli
  cfg  <- Config.loadConfig

  envToken <- lookupEnv "WANIKANI_API_TOKEN"

  let token =
        Cli.optToken opts
        <|> envToken
        <|> Config.cfgToken cfg

  let requireToken =
        maybe
          (die "Missing API token. Provide --token, set WANIKANI_API_TOKEN, or put token=... into ~/.config/minaosou/config")
          pure
          token

  let runLeechList t history = do
        tz <- getCurrentTimeZone
        let entries = sortOn (negate . leechTotal) (M.elems (History.activeLeeches history))
        subjects <- Api.getSubjectsByIds t (map History.leSubjectId entries)
        let subjMap = M.fromList [ (Api.subjId s, s) | s <- subjects ]

        putStrLn "Item                        Lvl  Meaning  Reading  Last seen"
        putStrLn "--------------------------------------------------------------"
        mapM_ (putStrLn . fmtLeechRow tz subjMap) entries

      -- | Practice tracked leeches, batch-size at a time (worst first).
      -- Unlike 'study', the queue comes straight from leeches.json (not
      -- WaniKani's "available reviews"), and results are never submitted to
      -- WaniKani -- 'submitFn' here just records the round locally so a
      -- clean answer can let a leech drop off the list (see
      -- History.applyPracticeSession).
      runLeechStudy t initialHistory = do
        user <- Api.getUser t
        summary0 <- Api.getSummary t
        userSynonyms <- Api.getMeaningSynonyms t
        let batchSize =
              Config.cfgBatchSize cfg <|> Just Config.defaultBatchSize
            rqAfter =
              fromMaybe Config.defaultRequeueAfter (Config.cfgRequeueAfter cfg)
            audioAutoplay = fromMaybe False (Config.cfgAudioAutoplay cfg)
            audioPlayer   = Config.cfgAudioPlayer cfg
            raw = fromMaybe 10 batchSize
            n   = if raw == 0 then maxBound else raw
            orderedIds = map History.leSubjectId
                           (sortOn (negate . leechTotal)
                             (M.elems (History.activeLeeches initialHistory)))

            loop history remainingIds
              | null remainingIds = pure ()
              | otherwise = do
                  let (batchIds, restIds) = splitAt n remainingIds
                  now <- getCurrentTime
                  tz  <- getCurrentTimeZone

                  leechSubjects <- applyStudyMaterials userSynonyms
                                     <$> Api.getSubjectsByIds t batchIds
                  allSubjMap <- fetchSubjectContext t userSynonyms leechSubjects
                  asgs <- Api.getAssignmentsBySubjectIds t batchIds
                  let subjToAsg = M.fromList [ (Api.asSubjectId a, a) | a <- asgs ]
                      asgToInfo = M.fromList
                        [ (Api.asId asg, (subj, asg))
                        | subj <- leechSubjects
                        , Just asg <- [M.lookup (Api.subjId subj) subjToAsg]
                        ]
                      priorWrong = History.historyCounts history
                      refreshSummary = do
                        now'     <- getCurrentTime
                        summary' <- Api.getSummary t
                        pure (now', summary')
                      submitPractice _ subs =
                        pure Tui.SubmitResult
                          { Tui.srMessage = "Practice recorded locally (not submitted to WaniKani)."
                          , Tui.srHasMore = not (null restIds)
                          , Tui.srDetails = [ (Tui.subAssignmentId s, fmtLeechPractice asgToInfo s) | s <- subs ]
                          , Tui.srPending = 0
                          }

                  (wantsMore, sessionCounts) <-
                    Tui.runStudyTui
                      Tui.StudyConfig
                        { Tui.scRequeueAfter  = rqAfter
                        , Tui.scAudioPlayer   = audioPlayer
                        , Tui.scAudioAutoplay = audioAutoplay
                        , Tui.scPracticeOnly  = True
                        , Tui.scSubmitAsYouGo = False
                        }
                      user summary0 now tz allSubjMap subjToAsg priorWrong leechSubjects
                      refreshSummary submitPractice (submitSynonymWith t) Tui.noSync
                  now2 <- getCurrentTime
                  -- 'Nothing' means the practice round was abandoned before
                  -- finishing; leave the leech history untouched rather than
                  -- retiring subjects that were never fully answered.
                  let history' = case sessionCounts of
                        Nothing -> history
                        Just cs -> History.applyPracticeSession now2 batchIds cs history
                  History.saveHistory history'
                  if wantsMore && not (null restIds)
                    then loop history' restIds
                    else pure ()

        loop initialHistory orderedIds

      runStudy studyOpts = do
        t <- requireToken
        let batchSize =
              Cli.studyBatchSize studyOpts
              <|> Config.cfgBatchSize cfg
              <|> Just Config.defaultBatchSize
            rqAfter =
              fromMaybe Config.defaultRequeueAfter
                (Cli.studyRequeueAfter studyOpts <|> Config.cfgRequeueAfter cfg)
            audioAutoplay = fromMaybe False (Config.cfgAudioAutoplay cfg)
            raw = fromMaybe 10 batchSize
            n   = if raw == 0 then maxBound else raw
            -- Send each review as its item is completed, instead of all of
            -- them at the end of the batch.
            asYouGo =
              Cli.studySubmitAsYouGo studyOpts
              || fromMaybe False (Config.cfgSubmitAsYouGo cfg)
        now  <- getCurrentTime
        tz   <- getCurrentTimeZone
        user <- Api.getUser t
        summary <- Api.getSummary t
        userSynonyms <- Api.getMeaningSynonyms t

        -- Reviews an earlier run answered but did not get to WaniKani. The
        -- worker starts with them queued, so they go out in the background
        -- while this session is already under way.
        loaded <- Outbox.loadOutbox
        let leftovers = Outbox.ldEntries loaded
        reportOutboxLoad loaded

        let deps = SubmitWorker.Deps
              { SubmitWorker.dSend = \e stamp -> case Outbox.eWhat e of
                  Outbox.Review wrongMeaning wrongReading ->
                    SubmitWorker.Reviewed <$>
                      Api.createReview t (Outbox.eAssignment e) wrongMeaning wrongReading stamp
              , SubmitWorker.dStillOpen = \kind ids -> case kind of
                  Outbox.ReviewKind -> do
                    now' <- getCurrentTime
                    Api.getStillAvailableAssignmentIds t now' ids
              -- Entries this version cannot read ride along on every write.
              , SubmitWorker.dPersist  = Outbox.saveOutbox (Outbox.ldForeign loaded)
              , SubmitWorker.dNow      = getCurrentTime
              , SubmitWorker.dBackoff  = SubmitWorker.defaultBackoff
              , SubmitWorker.dWaveSize = SubmitWorker.defaultWaveSize
              }

        SubmitWorker.withWorker deps leftovers $ \worker ->
          -- Whichever request the limiter holds back -- one of the worker's
          -- or the status refresh after a batch -- the worker's snapshot is
          -- where the TUI reads the countdown from.
          Api.withThrottleListener (SubmitWorker.noteThrottled worker) $ do
            let runBatch = do
                  SubmitWorker.beginBatch worker
                  -- Assignments with a review still in the outbox stay
                  -- "available" on WaniKani until that review lands. Leave
                  -- them out, so nothing already answered is asked again.
                  -- Read before asking what is due: a review delivered in
                  -- between is then merely left out of this batch, never
                  -- asked twice.
                  inOutbox <- SubmitWorker.outboxIds worker Outbox.ReviewKind
                  now2 <- getCurrentTime
                  asAll <- Api.getAvailableAssignments t now2 n
                  let as = filter (\a -> not (Api.asId a `Set.member` inOutbox)) asAll
                  if null as
                    then putStrLn "No reviews available right now."
                    else do
                      let subjectIds = map Api.asSubjectId as
                          subjToAsg  = M.fromList [ (Api.asSubjectId a, a) | a <- as ]
                      subjects <- applyStudyMaterials userSynonyms
                                    <$> Api.getSubjectsByIds t subjectIds
                      allSubjMap <- fetchSubjectContext t userSynonyms subjects
                      let asgToInfo  = M.fromList
                            [ (Api.asId asg, (subj, asg))
                            | subj <- subjects
                            , Just asg <- [M.lookup (Api.subjId subj) subjToAsg]
                            ]
                      let audioPlayer = Config.cfgAudioPlayer cfg
                      let refreshSummary = do
                            now' <- getCurrentTime
                            summary' <- Api.getSummary t
                            pure (now', summary')
                          hooks = Tui.SyncHooks
                            { Tui.shEnqueue = \sub -> do
                                answeredAt <- getCurrentTime
                                SubmitWorker.enqueue worker [toEntry answeredAt sub]
                            , Tui.shRetryNow = SubmitWorker.retryNow worker
                            , Tui.shPoll     = pollSync worker asgToInfo
                            }
                      history <- History.loadHistory
                      let priorWrong = History.historyCounts history
                      (wantsMore, sessionCounts) <-
                        Tui.runStudyTui
                          Tui.StudyConfig
                            { Tui.scRequeueAfter  = rqAfter
                            , Tui.scAudioPlayer   = audioPlayer
                            , Tui.scAudioAutoplay = audioAutoplay
                            , Tui.scPracticeOnly  = False
                            , Tui.scSubmitAsYouGo = asYouGo
                            }
                          user summary now tz allSubjMap subjToAsg priorWrong subjects
                          refreshSummary (submitBatch asgToInfo) (submitSynonymWith t) hooks
                      now3 <- getCurrentTime
                      -- 'Nothing' means no review of the batch was handed
                      -- over; don't record its misses in the leech history.
                      case sessionCounts of
                        Nothing -> pure ()
                        Just cs -> History.saveHistory (History.mergeSession now3 cs history)
                      if wantsMore then runBatch else pure ()

                -- Runs in a thread the TUI forked, with no other safety net,
                -- so nothing may escape it: an exception here would
                -- otherwise end the submission without a word on screen.
                -- The reviews themselves are past harm by then -- 'enqueue'
                -- has them on disk before anything else happens.
                submitBatch asgToInfo report subs = do
                  r <- try (submitBatchCore asgToInfo report subs)
                  case r of
                    Right result -> pure result
                    Left (e :: SomeException) ->
                      pure Tui.SubmitResult
                        { Tui.srMessage = "Submit failed unexpectedly: " <> shortErr e
                        , Tui.srHasMore = False
                        , Tui.srDetails = []
                        , Tui.srPending = 0
                        }

                -- Hand every review of the batch to the worker and wait for
                -- what becomes of them. With submit_as_you_go most are long
                -- delivered by now and 'enqueue' skips them; without it this
                -- is where they are first handed over. Either way it is the
                -- same path, and the same guarantees.
                submitBatchCore asgToInfo report subs = do
                  ts <- getCurrentTime
                  SubmitWorker.enqueue worker (map (toEntry ts) subs)
                  outcomes <- SubmitWorker.awaitSettled worker
                                (map reviewKey subs)
                                (report Tui.ReviewPosted)
                  let outcomeOf s = M.lookup (reviewKey s) outcomes
                      details     = [ (Tui.subAssignmentId s, fmtSub asgToInfo s (outcomeOf s)) | s <- subs ]
                      tally       = submitTally (map outcomeOf subs)
                      submitMsg   = submitSummary tally
                  if stPending tally > 0
                    -- The link is down; asking for the review count now
                    -- would only wait out the same failure. The TUI asks for
                    -- this result again once the rest is through.
                    then pure Tui.SubmitResult
                           { Tui.srMessage = submitMsg
                           , Tui.srHasMore = False
                           , Tui.srDetails = details
                           , Tui.srPending = stPending tally
                           }
                    else do
                      now2 <- getCurrentTime
                      -- The reviews above are already posted; don't let a
                      -- network blip on this trailing status check throw
                      -- away those per-item results.
                      statusResult <- try (do
                        inOutbox <- SubmitWorker.outboxIds worker Outbox.ReviewKind
                        summary2 <- Api.getSummary t
                        as2      <- Api.getAvailableAssignments t now2 n
                        pure (summary2, filter (\a -> not (Api.asId a `Set.member` inOutbox)) as2))
                      let (msg, hasMore) = case statusResult of
                            Right (summary2, as2) ->
                              ( submitMsg <> ". Reviews available now: "
                                  <> show (Api.reviewsAvailableNow now2 summary2)
                              , not (null as2)
                              )
                            Left (e :: SomeException) ->
                              ( submitMsg <> ". (could not refresh review count: " <> shortErr e <> ")"
                              , False
                              )
                      pure Tui.SubmitResult
                        { Tui.srMessage = msg
                        , Tui.srHasMore = hasMore
                        , Tui.srDetails = details
                        , Tui.srPending = 0
                        }

            -- Also on the way out of a failure (say, the next batch could
            -- not be fetched): that is exactly when someone needs telling
            -- that their unsent reviews are safe.
            runBatch `finally` farewell worker

  case Cli.optCommand opts of
    Cli.Init -> Config.initConfig

    Cli.WhoAmI -> do
      t <- requireToken
      user <- Api.getUser t
      putStrLn ("Username: " <> T.unpack (Api.userUsername user))
      putStrLn ("Level:    " <> show (Api.userLevel user))
      putStrLn ("Profile:  " <> T.unpack (Api.userProfileUrl user))

    Cli.Reviews -> do
      t <- requireToken
      now <- getCurrentTime
      tz  <- getCurrentTimeZone
      summary <- Api.getSummary t

      putStrLn "Hour (local)           New  Open"
      putStrLn "---------------------------------"

      let rows = Api.reviewsPerHourNext24 now summary
          fmtHour utc =
            let lt = utcToLocalTime tz utc
            in formatTime defaultTimeLocale "%F %H:00" lt

      mapM_
        (\(hStart, newN, openN) ->
          putStrLn
            ( strPadRight 20 (fmtHour hStart) <> "  "
           <> strPadLeft 3 (show newN) <> "  "
           <> strPadLeft 4 (show openN)
            )
        )
        rows

    Cli.Leeches leechOpts -> do
      t <- requireToken
      history <- History.loadHistory
      if M.null (History.activeLeeches history)
        then putStrLn "No leeches tracked yet."
        else if Cli.leechesStudy leechOpts
          then runLeechStudy t history
          else runLeechList t history

    Cli.Forecast forecastOpts -> do
      t <- requireToken
      runForecast t forecastOpts

    Cli.Study studyOpts -> runStudy studyOpts

--------------------------------------------------------------------------------
-- forecast
--------------------------------------------------------------------------------

-- | Project the daily review load a lesson pace settles at, from what the
-- account has actually cost so far.
--
-- The load is a consequence of two things the user controls: how many items
-- they start per day, and how often they answer wrong -- a miss is not just
-- a repeat, it drops the item down the ladder, so its remaining intervals
-- are paid over again. Both directions are reported, since "how many
-- lessons can I afford" and "how accurate do I need to be" are one question
-- asked from either end.
runForecast :: String -> Cli.ForecastOpts -> IO ()
runForecast t opts = do
  let fingerprint = ForecastCache.tokenFingerprint t
  cached <-
    if Cli.forecastRefresh opts
      then pure (ForecastCache.emptyCache fingerprint)
      else ForecastCache.forToken t <$> ForecastCache.loadCache fingerprint

  fetched <- trySync (fetchForecastData t cached)
  case fetched of
    Left e -> die (forecastFetchError e)
    Right (Nothing, _) ->
      die "WaniKani reported no spaced repetition system, so there is nothing to project against."
    Right (Just sys, cache) -> do
      ForecastCache.saveCache cache
      now <- getCurrentTime
      reportForecast opts sys now
        (ForecastCache.cacheProgress cache) (ForecastCache.cacheStats cache)

-- | Bring the cached collections up to date and return them.
--
-- Both fetches carry the watermark from the previous run, so a repeat costs
-- a request or two instead of a full sweep -- see "ForecastCache" for why
-- that matters rather than merely being tidy.
fetchForecastData
  :: String -> ForecastCache.Cache -> IO (Maybe Api.SrsSystem, ForecastCache.Cache)
fetchForecastData t cached = do
  mSys <- Api.getSrsSystem t

  (freshStats, statsAt) <-
    Api.getReviewStatistics t (ForecastCache.cacheStatsAt cached)
      (fetchProgress (isJust (ForecastCache.cacheStatsAt cached)) "answer record")
  hPutStrLn stderr ""

  (freshProg, progAt) <-
    Api.getProgress t (ForecastCache.cacheProgAt cached)
      (fetchProgress (isJust (ForecastCache.cacheProgAt cached)) "item progress")
  hPutStrLn stderr ""

  pure
    ( mSys
    , cached
        { ForecastCache.cacheStats =
            ForecastCache.mergeById Api.rsSubjectId (ForecastCache.cacheStats cached) freshStats
        , ForecastCache.cacheStatsAt = statsAt
        , ForecastCache.cacheProgress =
            ForecastCache.mergeById Api.pgSubjectId (ForecastCache.cacheProgress cached) freshProg
        , ForecastCache.cacheProgAt = progAt
        }
    )
  where
    fetchProgress incremental what n = do
      hPutStr stderr $
        "\r" <> (if incremental then "Checking your " else "Reading your ")
        <> what <> "… " <> groupDigits n
        <> (if incremental then " changed" else " records") <> "   "
      hFlush stderr

-- | A 429 here is not a passing blip: WaniKani's budget is 60 requests per
-- minute per account, and the limiter in "Api" is per process, so it cannot
-- see what an earlier run already spent. Say so, and say that the next run
-- will be cheap, rather than printing a bare HTTP error.
forecastFetchError :: SomeException -> String
forecastFetchError e
  | isRateLimit e =
      "WaniKani rate limit reached (60 requests per minute, per account).\n\
      \Wait a minute and run this again -- whatever was fetched is cached, so\n\
      \the next run asks only for what has changed since."
  | otherwise = "Could not read your history from WaniKani: " <> shortErr e

reportForecast
  :: Cli.ForecastOpts -> Api.SrsSystem -> UTCTime
  -> [Api.Progress] -> [Api.ReviewStat] -> IO ()
reportForecast opts sys now prog stats = do
  let burned  = Srs.burnedCohort prog stats
      studied = Srs.cohortBy (isJust . Api.pgStartedAt) prog stats
      lo      = Api.srsStartingStage sys
      hi      = Api.srsBurningStage sys - 1
      passing = Api.srsPassingStage sys
      passLbl = Api.srsStageNumLabel passing

  -- Two ways to pin the failure rate, in order of preference. What the
  -- burned items really cost is the stronger evidence -- it is the outcome
  -- itself rather than a proxy for it -- but nothing has burned on a young
  -- account, and then the answer counts are all there is.
  let fitted   = Srs.cohortMeanReviews burned >>= Srs.fitUniformFailure sys
      bracketed = fmap (\(a, b) -> (a + b) / 2) (Srs.itemFailureBracket studied)

  case fitted <|> bracketed of
    Nothing -> putStrLn "Nothing to measure yet -- do some reviews and try again."
    Just rate -> do
      let model = Srs.uniformModel sys rate
          pj    = Srs.project sys model

          windowDays = max 1 (Cli.forecastDays opts)
          cutoff     = addUTCTime (negate (fromIntegral windowDays * 86400)) now
          startedIn  = length [ () | p <- prog, Just s <- [Api.pgStartedAt p], s >= cutoff ]
          pace       = fromIntegral startedIn / fromIntegral windowDays :: Double
          lessons    = case Cli.forecastLessons opts of
                         Just n            -> fromIntegral (max 1 n)
                         Nothing | pace > 0 -> pace
                         Nothing            -> 10
          paceNote = case Cli.forecastLessons opts of
            Just _             -> ""
            Nothing | pace > 0 -> " (your own pace over the last " <> show windowDays <> " days)"
            Nothing            -> " (assumed -- you started no lessons in the last "
                                    <> show windowDays <> " days)"

          circulating = length [ () | p <- prog, inRange (Api.pgSrsStage p) ]
          belowPass   = length [ () | p <- prog, inRange (Api.pgSrsStage p)
                                    , Api.pgSrsStage p < passing ]
          inRange st  = st >= lo && st <= hi

          burnDays = median (sort
            [ realToFrac (diffUTCTime b st) / 86400
            | p <- prog, Just b <- [Api.pgBurnedAt p], Just st <- [Api.pgStartedAt p] ])

      putStrLn $
        "Measured from your own record: " <> groupDigits (Srs.cohItems studied)
        <> " items studied, " <> groupDigits (Srs.cohItems burned) <> " of them burned."
      putStrLn ""

      putStrLn "Answer accuracy"
      putStrLn $ accuracyRow "  everything you have studied" studied
      putStrLn $ accuracyRow "  just the items that burned " burned
      putStrLn $
        "\n  Burned items were learned at earlier levels, so they are the easier\n\
        \  half of your history. Where the two rows differ, the projection below\n\
        \  is the optimistic one."

      putStrLn ""
      putStrLn "What an item has cost you, lesson to burned"
      case Srs.cohortMeanReviews burned of
        Nothing -> putStrLn "  nothing has burned yet -- the figures below come from your answer counts instead"
        Just mean -> do
          putStrLn $ "  reviews per item          " <> strPadLeft 7 (fmt1 mean)
            <> maybe "" (\m -> "   (median " <> fmt0 m <> "; the gap is the leech tail)")
                     (Srs.cohortMedianReviews burned)
          case burnDays of
            Nothing -> pure ()
            Just d  -> putStrLn $ "  days per item             " <> strPadLeft 7 (fmt0 d) <> "   (median)"
      putStrLn $ "  miss rate per review      " <> strPadLeft 7 (pct rate)
        <> maybe ""
             (\(a, b) -> "   (answer counts bracket it at " <> pct a <> "-" <> pct b <> ")")
             (Srs.itemFailureBracket burned)

      putStrLn ""
      putStrLn $ "At " <> fmtPace lessons <> " lessons/day" <> paceNote <> ", that settles at"
      putStrLn ""
      putStrLn $ "  reviews per day           " <> strPadLeft 7 (fmt0 (lessons * Srs.pjReviewsPerItem pj))
      putStrLn $ "  days from lesson to burn  " <> strPadLeft 7 (fmt0 (Srs.pjDaysToBurn pj))
      putStrLn $ "  items in circulation      " <> strPadLeft 7 (fmt0 (lessons * Srs.pjDaysToBurn pj))
        <> "   (" <> fmt0 (lessons * apprenticeDays sys pj) <> " of them below " <> passLbl <> ")"
      putStrLn ""
      putStrLn $
        "  Your account holds " <> groupDigits circulating <> " items right now, "
        <> groupDigits belowPass <> " below " <> passLbl <> ", so at this\n  pace the load is still "
        <> (if fromIntegral circulating > lessons * Srs.pjDaysToBurn pj then "drifting down" else "climbing")
        <> " towards the figures above."

      putStrLn ""
      putStrLn "If your miss rate moved, at the same lesson pace"
      putStrLn ""
      putStrLn "  miss rate   reviews/day   lesson to burn"
      mapM_ (putStrLn . fmtScenario sys model lessons) [0.5, 0.75, 1.0, 1.25, 1.5]

      case Cli.forecastReviewsPerDay opts of
        Nothing -> pure ()
        Just budget -> do
          putStrLn ""
          putStrLn ("To hold " <> show budget <> " reviews/day instead, either")
          putStrLn ""
          putStrLn $
            "  · " <> fmt1 (fromIntegral budget / Srs.pjReviewsPerItem pj)
            <> " lessons/day at today's miss rate, or"
          putStrLn $
            "  · " <> case Srs.failureScaleFor sys model (fromIntegral budget / lessons) of
              Just k ->
                let scaled = Srs.scaleFailure k model
                in "a miss rate of " <> pct (Srs.overallFailure (Srs.project sys scaled) scaled)
                   <> " (from " <> pct rate <> "), keeping " <> fmtPace lessons <> " lessons/day"
              Nothing ->
                "no miss rate reaches it at " <> fmtPace lessons
                <> " lessons/day -- even a flawless run costs "
                <> fmt0 (lessons * fromIntegral (hi - lo + 1)) <> " reviews/day"

-- | Expected days an item spends below the passing stage -- the Apprentice
-- churn. Those stages come back within hours, so they dominate what a day
-- actually feels like, far beyond their share of the items.
apprenticeDays :: Api.SrsSystem -> Srs.Projection -> Double
apprenticeDays sys pj =
  sum [ d | (s, d) <- Srs.pjDays pj, s < Api.srsPassingStage sys ]

accuracyRow :: String -> Srs.Cohort -> String
accuracyRow label c =
  label <> "  " <> strPadLeft 9 (groupDigits (Srs.cohReviews c)) <> " reviews"
  <> "   meaning " <> strPadLeft 6 (share (Srs.cohMeaningWrong c) (Srs.cohReviews c))
  <> "   reading " <> strPadLeft 6 (share (Srs.cohReadingWrong c) (Srs.cohReadingReviews c))
  <> " missed"
  where
    share _ 0 = "--"
    share x n = pct (fromIntegral x / fromIntegral n)

-- | One row of the sensitivity table: the fitted miss rate multiplied by a
-- factor, so the user can see what a given change of accuracy is worth
-- before deciding whether it is worth chasing.
fmtScenario :: Api.SrsSystem -> (Int -> Srs.StageModel) -> Double -> Double -> String
fmtScenario sys model lessons k =
  "  " <> strPadLeft 9 (pct (Srs.overallFailure pj scaled))
  <> strPadLeft 14 (fmt0 (lessons * Srs.pjReviewsPerItem pj))
  <> strPadLeft 17 (fmt0 (Srs.pjDaysToBurn pj) <> " days")
  <> (if k == 1.0 then "   <- now" else "")
  where
    scaled = Srs.scaleFailure k model
    pj     = Srs.project sys scaled

pct :: Double -> String
pct x = showFFloat (Just 1) (100 * x) "" <> "%"

fmt0 :: Double -> String
fmt0 x = groupDigits (round x)

fmt1 :: Double -> String
fmt1 x = showFFloat (Just 1) x ""

-- | A lesson pace: measured, so usually fractional, but "10 lessons/day"
-- reads better than "10.0" when the user asked for exactly that.
fmtPace :: Double -> String
fmtPace x
  | x == fromIntegral (round x :: Int) = show (round x :: Int)
  | otherwise                          = fmt1 x

-- | Attach the user's own WaniKani study-material data (meaning synonyms and
-- the record id) to each subject, so 'Tui.acceptedMeanings' treats the
-- synonyms as correct answers -- the user added them precisely so WaniKani
-- would accept them -- and 'Api.putMeaningSynonyms' can update the right
-- record when a new synonym is added.
applyStudyMaterials :: M.Map Api.SubjectId Api.StudyMaterial -> [Api.Subject] -> [Api.Subject]
applyStudyMaterials sms = map patch
  where
    patch s = case M.lookup (Api.subjId s) sms of
      Just sm -> s { Api.subjUserSynonyms    = Api.smMeaningSynonyms sm
                   , Api.subjStudyMaterialId = Just (Api.smId sm)
                   }
      Nothing -> s

-- | The synonym-submission callback threaded into 'Tui.runStudyTui': add a
-- meaning synonym to WaniKani for a subject (create or update as needed).
submitSynonymWith :: String -> Api.SubjectId -> Maybe Api.StudyMaterialId -> [T.Text] -> IO Api.StudyMaterial
submitSynonymWith t sid mSmId synonyms = Api.putMeaningSynonyms t mSmId sid synonyms

-- | Fetch the extra subjects referenced by a batch of subjects being
-- studied -- component kanji/radicals, the radicals of those component
-- kanji, vocabulary that uses a kanji, and visually-similar kanji -- and
-- build a lookup map covering both the batch
-- itself and everything referenced from it. Used to render the Ctrl-a
-- overlay and wrong-answer hints; shared by a normal study batch and a
-- leech practice round, which need identical reference data.
fetchSubjectContext :: String -> M.Map Api.SubjectId Api.StudyMaterial -> [Api.Subject] -> IO (M.Map Api.SubjectId Api.Subject)
fetchSubjectContext t sms subjects = do
  let compIds = nub [ cid | s <- subjects, cid <- Api.subjComponentIds s ]
  compSubjects <- applyStudyMaterials sms <$> Api.getSubjectsByIds t compIds
  -- One level deeper: the radicals each component kanji is itself built
  -- from, so the Ctrl-a overlay can show a vocabulary's component kanji
  -- together with their radical composition. Ids already covered by the
  -- batch or the fetch above are dropped, so this is a small extra request
  -- (radicals repeat heavily across kanji).
  let known = Set.fromList (map Api.subjId (subjects ++ compSubjects))
      subCompIds = nub
        [ rid
        | c <- compSubjects
        , Api.subjType c == Api.Kanji
        , rid <- Api.subjComponentIds c
        , not (rid `Set.member` known)
        ]
  subCompSubjects <- applyStudyMaterials sms <$> Api.getSubjectsByIds t subCompIds
  let amalgIds = nub
        [ aid
        | s <- subjects
        , Api.subjType s == Api.Kanji
        , aid <- Api.subjAmalgamationIds s
        ]
  amalgSubjects <- applyStudyMaterials sms <$> Api.getSubjectsByIds t amalgIds
  let simIds = nub
        [ vid
        | s <- subjects
        , Api.subjType s == Api.Kanji
        , vid <- Api.subjVisuallySimilarIds s
        ]
  simSubjects <- applyStudyMaterials sms <$> Api.getSubjectsByIds t simIds
  pure $ M.fromList
    [ (Api.subjId s, s)
    | s <- subjects ++ compSubjects ++ subCompSubjects ++ amalgSubjects ++ simSubjects
    ]

-- | A review as the outbox stores it. The time is when it was handed over,
-- which a later retry passes on as @created_at@ ('Outbox.retryStamp'); a
-- first attempt made right away names no time at all.
toEntry :: UTCTime -> Tui.Submission -> Outbox.Entry
toEntry ts s =
  Outbox.reviewEntry ts (Tui.subAssignmentId s) (Tui.subWrongMeaning s) (Tui.subWrongReading s)

reviewKey :: Tui.Submission -> Outbox.Key
reviewKey s = (Outbox.ReviewKind, Tui.subAssignmentId s)

-- | What the TUI shows of the delivery: the worker's state, and the
-- Done-screen line of each review of this batch that has an outcome. One
-- that does not belong to the batch on screen (left over from an earlier
-- run) only shows up in the counts.
pollSync
  :: SubmitWorker.Worker
  -> M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> IO (SubmitWorker.Snapshot, M.Map Api.AssignmentId String)
pollSync worker asgToInfo = do
  snap     <- SubmitWorker.snapshot worker
  outcomes <- SubmitWorker.outcomes worker
  pure ( snap
       , M.fromList
           [ (aid, fmtSub asgToInfo (Tui.Submission aid wrongMeaning wrongReading) (Just outcome))
           | ((Outbox.ReviewKind, aid), (e, outcome)) <- M.toList outcomes
           , aid `M.member` asgToInfo
           , Outbox.Review wrongMeaning wrongReading <- [Outbox.eWhat e]
           ]
       )

-- | Say so when the outbox was not found the way it was left: reviews still
-- to be sent, entries from a newer version, or a file that had to be moved
-- out of the way.
reportOutboxLoad :: Outbox.Loaded -> IO ()
reportOutboxLoad loaded = do
  let entries = Outbox.ldEntries loaded
  when (not (null entries)) $
    putStrLn $ "Sending " <> show (length entries)
            <> " review(s) an earlier session could not get to WaniKani."
  when (not (null (Outbox.ldForeign loaded))) $
    hPutStrLn stderr $ "Note: the outbox holds " <> show (length (Outbox.ldForeign loaded))
                    <> " entry(ies) this version of minaosou does not understand. They are left in place."
  forM_ (Outbox.ldSetAside loaded) $ \aside ->
    hPutStrLn stderr $ "Warning: the outbox file could not be read and has been moved to " <> aside
                    <> ". Reviews it held have not been sent."

-- | Before the program exits: give reviews that are on their way a moment
-- to arrive, then say what is left. Anything left is in the outbox file and
-- goes out at the start of the next run.
farewell :: SubmitWorker.Worker -> IO ()
farewell worker = do
  before <- SubmitWorker.snapshot worker
  when (SubmitWorker.snQueued before > 0 && SubmitWorker.snLink before == SubmitWorker.Online) $ do
    putStrLn ("Sending " <> show (SubmitWorker.snQueued before) <> " remaining review(s)…")
    hFlush stdout
  after <- SubmitWorker.drain worker farewellSeconds
  path  <- Outbox.outboxPath
  when (SubmitWorker.snQueued after > 0) $
    putStrLn $ show (SubmitWorker.snQueued after)
            <> " review(s) could not be sent to WaniKani yet. They are saved in " <> path
            <> " and will be sent the next time you run minaosou study."
  when (SubmitWorker.snRefused after > 0) $
    putStrLn $ show (SubmitWorker.snRefused after)
            <> " review(s) were refused by WaniKani. They are kept in " <> path
            <> " for another try next run."
  when (SubmitWorker.snDropped after > 0) $
    putStrLn $ show (SubmitWorker.snDropped after)
            <> " review(s) were refused by WaniKani a second time and have been dropped."
            <> " Their items will come up for review again."
  forM_ (SubmitWorker.snDiskError after) $ \err ->
    hPutStrLn stderr ("Warning: could not write " <> path <> ": " <> err)

-- | How long 'farewell' waits. Long enough for requests already in flight,
-- short enough that quitting still feels like quitting.
farewellSeconds :: Double
farewellSeconds = 15

-- | How a batch's reviews fared, for the one-line summary.
data SubmitTally = SubmitTally
  { stDelivered :: Int
  , stAlready   :: Int  -- ^ WaniKani had them from an earlier attempt
  , stRefused   :: Int
  , stDropped   :: Int  -- ^ refused once too often; the item will be asked again
  , stPending   :: Int  -- ^ no outcome yet: saved, still being retried
  } deriving (Show, Eq)

submitTally :: [Maybe SubmitWorker.Outcome] -> SubmitTally
submitTally os = SubmitTally
  { stDelivered = length [ () | Just (SubmitWorker.Delivered _) <- os ]
  , stAlready   = length [ () | Just SubmitWorker.AlreadyRecorded <- os ]
  , stRefused   = length [ () | Just (SubmitWorker.Refused _) <- os ]
  , stDropped   = length [ () | Just (SubmitWorker.Dropped _) <- os ]
  , stPending   = length [ () | Nothing <- os ]
  }

-- | e.g. @Submitted 18 (2 not sent yet -- saved, retrying)@.
submitSummary :: SubmitTally -> String
submitSummary tally =
  "Submitted " <> show (stDelivered tally)
  <> (if null notes then "" else " (" <> intercalate ", " notes <> ")")
  where
    notes =
         [ show (stAlready tally) <> " already recorded on WaniKani" | stAlready tally > 0 ]
      ++ [ show (stRefused tally) <> " refused, kept for next run"   | stRefused tally > 0 ]
      ++ [ show (stDropped tally) <> " refused again and dropped"    | stDropped tally > 0 ]
      ++ [ show (stPending tally) <> " not sent yet -- saved, retrying" | stPending tally > 0 ]

-- | "name  status" for a submission, e.g. "字 (word)  incorrect (m:1 r:0)".
-- Shared base for 'fmtSub' (appends the resulting WaniKani SRS stage) and
-- 'fmtLeechPractice' (a practice round has no WaniKani submission, so
-- nothing to append).
fmtSubBase :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment) -> Tui.Submission -> String
fmtSubBase asgToInfo s =
  let wrongTotal = Tui.subWrongMeaning s + Tui.subWrongReading s
      name =
        case M.lookup (Tui.subAssignmentId s) asgToInfo of
          Just (subj, _) -> subjLabel subj
          Nothing        -> "assignment #" <> show (Tui.subAssignmentId s)
      status
        | wrongTotal == 0 = "correct"
        | otherwise       = "incorrect"
                         <> " (m:" <> show (Tui.subWrongMeaning s)
                         <> " r:" <> show (Tui.subWrongReading s) <> ")"
  in name <> "  " <> status

fmtSub
  :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> Tui.Submission
  -> Maybe SubmitWorker.Outcome
  -> String
fmtSub asgToInfo s outcome =
  fmtSubBase asgToInfo s <> suffix
  where
    suffix = case outcome of
      Just (SubmitWorker.Delivered (SubmitWorker.Reviewed rr)) ->
        " → " <> Api.srsStageLabel (Api.rrEndingSrsStage rr)
      Just SubmitWorker.AlreadyRecorded -> " (already recorded on WaniKani)"
      Just (SubmitWorker.Refused e)     -> " (refused: " <> e <> ")"
      Just (SubmitWorker.Dropped e)     -> " (refused again and dropped, will be asked again: " <> e <> ")"
      Nothing                           -> " (not sent yet)"

-- | Like 'fmtSub', for a leech-only practice round: no WaniKani submission
-- happened, so there is no ending SRS stage to report.
fmtLeechPractice
  :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> Tui.Submission
  -> String
fmtLeechPractice = fmtSubBase

leechTotal :: History.LeechEntry -> Int
leechTotal = History.leechWeight

fmtLeechRow :: TimeZone -> M.Map Api.SubjectId Api.Subject -> History.LeechEntry -> String
fmtLeechRow tz subjMap e =
  let sid   = History.leSubjectId e
      label = case M.lookup sid subjMap of
                Just s  -> subjLabel s
                Nothing -> "subject #" <> show sid
      lvl   = case M.lookup sid subjMap of
                Just s  -> show (Api.subjLevel s)
                Nothing -> "?"
      lastSeen = formatTime defaultTimeLocale "%F %H:%M"
                   (utcToLocalTime tz (History.leLastSeen e))
  in strPadRight 26 label <> "  "
  <> strPadLeft 3 lvl <> "  "
  <> strPadLeft 7 (show (History.leWrongMeaning e)) <> "  "
  <> strPadLeft 7 (show (History.leWrongReading e)) <> "  "
  <> lastSeen

subjLabel :: Api.Subject -> String
subjLabel subj =
  let chars = case Api.subjChars subj of
                Just c | not (T.null (T.strip c)) -> T.unpack c
                _ -> ""
      meaning = case Api.subjMeanings subj of
                  (m:_) -> T.unpack m
                  []    -> "?"
  in if null chars then meaning else chars <> " (" <> meaning <> ")"
