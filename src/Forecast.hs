{-# LANGUAGE ScopedTypeVariables #-}

-- | @minaosou forecast@: the daily review load a lesson pace settles at, from
-- what the account has actually cost so far.
--
-- Computing the report and printing it are kept apart: 'forecastReport' is
-- a pure function from the measurements to the lines of text, which the
-- command prints and the TUI's Forecast screen shows (re-running it as the
-- lesson pace is changed).
module Forecast
  ( ForecastParams(..)
  , defaultParams
  , loadForecast
  , forecastReport
  , measuredPace
  , paceInEffect
  , assumedPace
  , progressText
  ) where

import qualified Api
import qualified ForecastCache
import qualified Srs
import Util (groupDigits, isRateLimit, median, shortErr, strPadLeft, trySync)

import Control.Applicative ((<|>))
import Control.Exception (SomeException)
import Control.Monad.Trans.Writer.Strict (Writer, execWriter, tell)
import Data.List (sort)
import Data.Maybe (isJust)
import Data.Time (UTCTime, addUTCTime, diffUTCTime)
import Numeric (showFFloat)

-- | What the report is asked: a lesson pace ('Nothing' = the measured one),
-- the window the pace is measured over, and optionally a daily review
-- budget to solve for.
data ForecastParams = ForecastParams
  { fpLessons :: Maybe Int
  , fpDays    :: Int
  , fpBudget  :: Maybe Int
  } deriving (Show, Eq)

defaultParams :: ForecastParams
defaultParams = ForecastParams Nothing 30 Nothing

-- | Bring the cached collections up to date and return them with the SRS
-- system, or say in words why that could not be done. @onProgress@ hears
-- what is being read and how many records so far.
--
-- Both fetches carry the watermark from the previous run, so a repeat costs
-- a request or two instead of a full sweep -- see "ForecastCache" for why
-- that matters rather than merely being tidy. The cache is saved only once
-- both are complete.
loadForecast
  :: String -> Bool -> (Bool -> String -> Int -> IO ())
  -> IO (Either String (Api.SrsSystem, ForecastCache.Cache))
loadForecast t refresh onProgress = do
  let fingerprint = ForecastCache.tokenFingerprint t
  cached <-
    if refresh
      then pure (ForecastCache.emptyCache fingerprint)
      else ForecastCache.forToken t <$> ForecastCache.loadCache fingerprint
  fetched <- trySync (fetch cached)
  case fetched of
    Left e -> pure (Left (fetchError e))
    Right (Nothing, _) ->
      pure (Left "WaniKani reported no spaced repetition system, so there is nothing to project against.")
    Right (Just sys, cache) -> do
      ForecastCache.saveCache cache
      pure (Right (sys, cache))
  where
    fetch cached = do
      mSys <- Api.getSrsSystem t
      (freshStats, statsAt) <-
        Api.getReviewStatistics t (ForecastCache.cacheStatsAt cached)
          (onProgress (isJust (ForecastCache.cacheStatsAt cached)) "answer record")
      (freshProg, progAt) <-
        Api.getProgress t (ForecastCache.cacheProgAt cached)
          (onProgress (isJust (ForecastCache.cacheProgAt cached)) "item progress")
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

-- | A 429 here is not a passing blip: WaniKani's budget is 60 requests per
-- minute per account, and the limiter in "Api" is per process, so it cannot
-- see what an earlier run already spent. Say so, and say that the next run
-- will be cheap, rather than printing a bare HTTP error.
fetchError :: SomeException -> String
fetchError e
  | isRateLimit e =
      "WaniKani rate limit reached (60 requests per minute, per account).\n\
      \Wait a minute and run this again. Once a run has completed its result\n\
      \is cached, and later runs ask only for what has changed since."
  | otherwise = "Could not read your history from WaniKani: " <> shortErr e

-- | Lessons started per day over the window, from the account's record.
measuredPace :: ForecastParams -> UTCTime -> [Api.Progress] -> Double
measuredPace opts now prog = fromIntegral startedIn / fromIntegral windowDays
  where
    windowDays = max 1 (fpDays opts)
    cutoff     = addUTCTime (negate (fromIntegral windowDays * 86400)) now
    startedIn  = length [ () | p <- prog, Just s <- [Api.pgStartedAt p], s >= cutoff ]

-- | The pace taken when none was asked for and none can be measured.
assumedPace :: Double
assumedPace = 10

-- | The lesson pace the report is worked out for: the one asked for, or
-- else the measured one, or else 'assumedPace'. The Forecast screen steps
-- from this same figure, so its arrows start from what the report shows.
paceInEffect :: ForecastParams -> UTCTime -> [Api.Progress] -> Double
paceInEffect opts now prog = case fpLessons opts of
  Just n -> fromIntegral (max 1 n)
  Nothing
    | pace > 0  -> pace
    | otherwise -> assumedPace
  where pace = measuredPace opts now prog

-- | What 'loadForecast' is reading and how far it has got, in words.
progressText :: Bool -> String -> Int -> String
progressText incremental what n =
  (if incremental then "Checking your " else "Reading your ") <> what <> "… "
  <> groupDigits n <> (if incremental then " changed" else " records")

-- | One or more lines of the report. A string with line breaks in it is
-- several lines.
say :: String -> Writer [String] ()
say = tell . lines'
  where lines' "" = [""]
        lines' x  = lines x

forecastReport
  :: ForecastParams -> Api.SrsSystem -> UTCTime
  -> [Api.Progress] -> [Api.ReviewStat] -> [String]
forecastReport opts sys now prog stats = execWriter $ do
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
    Nothing -> say "Nothing to measure yet -- do some reviews and try again."
    Just rate -> do
      let model = Srs.uniformModel sys rate
          pj    = Srs.project sys model

          windowDays = max 1 (fpDays opts)
          pace       = measuredPace opts now prog
          lessons    = paceInEffect opts now prog
          paceNote = case fpLessons opts of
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

      say $
        "Measured from your own record: " <> groupDigits (Srs.cohItems studied)
        <> " items studied, " <> groupDigits (Srs.cohItems burned) <> " of them burned."
      say ""

      say "Answer accuracy"
      say $ accuracyRow "  everything you have studied" studied
      say $ accuracyRow "  just the items that burned " burned
      say $
        "\n  Burned items were learned at earlier levels, so they are the easier\n\
        \  half of your history. Where the two rows differ, the projection below\n\
        \  is the optimistic one."

      say ""
      say "What an item has cost you, lesson to burned"
      case Srs.cohortMeanReviews burned of
        Nothing -> say "  nothing has burned yet -- the figures below come from your answer counts instead"
        Just mean -> do
          say $ "  reviews per item          " <> strPadLeft 7 (fmt1 mean)
            <> maybe "" (\m -> "   (median " <> fmt0 m <> "; the gap is the leech tail)")
                     (Srs.cohortMedianReviews burned)
          case burnDays of
            Nothing -> pure ()
            Just d  -> say $ "  days per item             " <> strPadLeft 7 (fmt0 d) <> "   (median)"
      say $ "  miss rate per review      " <> strPadLeft 7 (pct rate)
        <> maybe ""
             (\(a, b) -> "   (answer counts bracket it at " <> pct a <> "-" <> pct b <> ")")
             (Srs.itemFailureBracket burned)

      say ""
      say $ "At " <> fmtPace lessons <> " lessons/day" <> paceNote <> ", that settles at"
      say ""
      say $ "  reviews per day           " <> strPadLeft 7 (fmt0 (lessons * Srs.pjReviewsPerItem pj))
      say $ "  days from lesson to burn  " <> strPadLeft 7 (fmt0 (Srs.pjDaysToBurn pj))
      say $ "  items in circulation      " <> strPadLeft 7 (fmt0 (lessons * Srs.pjDaysToBurn pj))
        <> "   (" <> fmt0 (lessons * apprenticeDays sys pj) <> " of them below " <> passLbl <> ")"
      say ""
      say $
        "  Your account holds " <> groupDigits circulating <> " items right now, "
        <> groupDigits belowPass <> " below " <> passLbl <> ", so at this\n  pace the load is still "
        <> (if fromIntegral circulating > lessons * Srs.pjDaysToBurn pj then "drifting down" else "climbing")
        <> " towards the figures above."

      say ""
      say "If your miss rate moved, at the same lesson pace"
      say ""
      say "  miss rate   reviews/day   lesson to burn"
      mapM_ (say . fmtScenario sys model lessons) [0.5, 0.75, 1.0, 1.25, 1.5]

      case fpBudget opts of
        Nothing -> pure ()
        Just budget -> do
          say ""
          say ("To hold " <> show budget <> " reviews/day instead, either")
          say ""
          say $
            "  · " <> fmt1 (fromIntegral budget / Srs.pjReviewsPerItem pj)
            <> " lessons/day at today's miss rate, or"
          say $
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

