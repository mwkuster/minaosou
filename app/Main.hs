module Main (main) where

import qualified Cli
import qualified Api
import qualified App
import qualified Config
import qualified Forecast
import qualified ForecastCache
import qualified History
import qualified Study
import Util (groupDigits, padRightWidth, strPadLeft, strPadRight)

import Control.Applicative ((<|>))
import System.Environment (lookupEnv)
import System.Exit (die)

import Data.Time (getCurrentTime, getCurrentTimeZone, utcToLocalTime, TimeZone)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.List (sortOn)
import System.IO (hFlush, hPutStr, hPutStrLn, stderr)
import Data.Map.Strict qualified as M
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
          then do
            env <- Study.newEnv t (Study.practiceSettings cfg)
            App.runApp env (App.StartActivity Study.PracticeActivity)
          else listLeeches t history

    Cli.Forecast forecastOpts -> do
      t <- requireToken
      runForecast t forecastOpts

    Cli.Home -> do
      t <- requireToken
      env <- Study.newEnv t (Study.reviewSettings cfg (Cli.StudyOpts Nothing Nothing False))
      App.runApp env App.StartHome

    Cli.Study studyOpts -> do
      t <- requireToken
      env <- Study.newEnv t (Study.reviewSettings cfg studyOpts)
      App.runApp env (App.StartActivity Study.ReviewsActivity)

    Cli.Lessons lessonsOpts -> do
      t <- requireToken
      env <- Study.newEnv t (Study.lessonSettings cfg lessonsOpts)
      App.runApp env (App.StartActivity Study.LessonsActivity)

-- | @minaosou leeches@: the tracked leeches, worst first.
listLeeches :: String -> M.Map Api.SubjectId History.LeechEntry -> IO ()
listLeeches t history = do
  tz <- getCurrentTimeZone
  let entries = sortOn (negate . History.leechWeight) (M.elems (History.activeLeeches history))
  subjects <- Api.getSubjectsByIds t (map History.leSubjectId entries)
  let subjMap = M.fromList [ (Api.subjId s, s) | s <- subjects ]

  putStrLn "Item                        Lvl  Meaning  Reading  Last seen"
  putStrLn "--------------------------------------------------------------"
  mapM_ (putStrLn . fmtLeechRow tz subjMap) entries

--------------------------------------------------------------------------------
-- forecast
--------------------------------------------------------------------------------

-- | Project the daily review load a lesson pace settles at, from what the
-- account has actually cost so far.
runForecast :: String -> Cli.ForecastOpts -> IO ()
runForecast t opts = do
  loaded <- Forecast.loadForecast t (Cli.forecastRefresh opts) progress
  -- End the progress line, which was drawn with carriage returns.
  hPutStrLn stderr ""
  case loaded of
    Left err -> die err
    Right (sys, cache) -> do
      now <- getCurrentTime
      mapM_ putStrLn $
        Forecast.forecastReport params sys now
          (ForecastCache.cacheProgress cache) (ForecastCache.cacheStats cache)
  where
    params = Forecast.ForecastParams
      { Forecast.fpLessons = Cli.forecastLessons opts
      , Forecast.fpDays    = Cli.forecastDays opts
      , Forecast.fpBudget  = Cli.forecastReviewsPerDay opts
      }
    progress incremental what n = do
      hPutStr stderr $
        "\r" <> (if incremental then "Checking your " else "Reading your ")
        <> what <> "… " <> groupDigits n
        <> (if incremental then " changed" else " records") <> "   "
      hFlush stderr

fmtLeechRow :: TimeZone -> M.Map Api.SubjectId Api.Subject -> History.LeechEntry -> String
fmtLeechRow tz subjMap e =
  let sid   = History.leSubjectId e
      label = case M.lookup sid subjMap of
                Just s  -> Study.subjLabel s
                Nothing -> "subject #" <> show sid
      lvl   = case M.lookup sid subjMap of
                Just s  -> show (Api.subjLevel s)
                Nothing -> "?"
      lastSeen = formatTime defaultTimeLocale "%F %H:%M"
                   (utcToLocalTime tz (History.leLastSeen e))
  in padRightWidth 26 label <> "  "
  <> strPadLeft 3 lvl <> "  "
  <> strPadLeft 7 (show (History.leWrongMeaning e)) <> "  "
  <> strPadLeft 7 (show (History.leWrongReading e)) <> "  "
  <> lastSeen
