module Cli
  ( Options(..)
  , Command(..)
  , StudyOpts(..)
  , noStudyOpts
  , LeechesOpts(..)
  , LessonsOpts(..)
  , ForecastOpts(..)
  , parseCli
  ) where

import Options.Applicative
import Data.Version (showVersion)
import Paths_minaosou (version)

data StudyOpts = StudyOpts
  { studyBatchSize    :: Maybe Int
  , studyRequeueAfter :: Maybe Int
  , studySubmitAsYouGo :: Bool
  } deriving (Show, Eq)

-- | Nothing asked for on the command line: the config file decides.
noStudyOpts :: StudyOpts
noStudyOpts = StudyOpts Nothing Nothing False

newtype LessonsOpts = LessonsOpts
  { lessonsCount :: Maybe Int
  } deriving (Show, Eq)

newtype LeechesOpts = LeechesOpts
  { leechesStudy :: Bool
  } deriving (Show, Eq)

data ForecastOpts = ForecastOpts
  { forecastLessons       :: Maybe Int
  , forecastDays          :: Int
  , forecastReviewsPerDay :: Maybe Int
  , forecastRefresh       :: Bool
  } deriving (Show, Eq)

data Command
  = Home
  | WhoAmI
  | Reviews
  | Study StudyOpts
  | Lessons LessonsOpts
  | Leeches LeechesOpts
  | Forecast ForecastOpts
  | Init
  deriving (Show, Eq)

data Options = Options
  { optToken   :: Maybe String
  , optCommand :: Command
  } deriving (Show, Eq)

parseCli :: IO Options
parseCli = customExecParser cliPrefs parserInfo

-- | @helpShowGlobals@ makes @minaosou <command> --help@ also list the global
-- options (e.g. @--token@), so every option a command accepts is shown.
cliPrefs :: ParserPrefs
cliPrefs = prefs helpShowGlobals

parserInfo :: ParserInfo Options
parserInfo =
  info
    (optionsParser <**> helper <**> versioner)
    ( fullDesc
   <> progDesc "minaosou: tiny WaniKani CLI"
   <> header "minaosou" )

-- | @--version@, reporting the version cabal built this binary from
-- ('Paths_minaosou'), so a release binary can be told from a local build
-- without guessing.
versioner :: Parser (a -> a)
versioner = simpleVersioner ("minaosou " <> showVersion version)

optionsParser :: Parser Options
optionsParser =
  Options
    <$> optional tokenOption
    <*> commandParser

tokenOption :: Parser String
tokenOption =
  strOption
    ( long "token"
   <> metavar "TOKEN"
   <> help "WaniKani API token (overrides WANIKANI_API_TOKEN env var and config file)" )

batchSizeOption :: Parser Int
batchSizeOption =
  option auto
    ( long "batch-size"
   <> metavar "N"
   <> help "Max reviews per batch (0 = all available; overrides config batch_size)" )

requeueAfterOption :: Parser Int
requeueAfterOption =
  option auto
    ( long "requeue-after"
   <> metavar "K"
   <> help "Requeue a missed question K positions later (overrides config requeue_after)" )

-- | @hsubparser@ attaches a @--help@ option to every command, so each
-- command's options are listed by @minaosou <command> --help@.
commandParser :: Parser Command
commandParser =
  hsubparser
    (  command "whoami"
         (info (pure WhoAmI) (progDesc "Show current WaniKani user"))
    <> command "reviews"
         (info (pure Reviews) (progDesc "Show review schedule for the next 24 hours"))
    <> command "study"
         (info studyParser   (progDesc "Start a review batch (max N items)"))
    <> command "lessons"
         (info lessonsParser (progDesc "Learn the next items WaniKani has waiting for you"))
    <> command "leeches"
         (info leechesParser (progDesc "List subjects tracked as leeches (repeated wrong answers across sessions)"))
    <> command "forecast"
         (info forecastParser (progDesc "Project the daily review load your lesson pace and accuracy lead to"))
    <> command "init"
         (info (pure Init)   (progDesc "Create or overwrite ~/.config/minaosou/config interactively"))
    )
  <|> pure Home

studyParser :: Parser Command
studyParser =
  fmap Study $
    StudyOpts
      <$> optional batchSizeOption
      <*> optional requeueAfterOption
      <*> switch
            ( long "submit-as-you-go"
           <> help "Send each review to WaniKani as soon as its item is completed, \
                   \instead of all of them at the end of the batch \
                   \(same as submit_as_you_go=true in the config)" )

lessonsParser :: Parser Command
lessonsParser =
  fmap (Lessons . LessonsOpts) $
    optional $
      option auto
        ( long "count"
       <> metavar "N"
       <> help "Lessons per batch (overrides config lesson_batch_size, which overrides your WaniKani setting)" )

forecastParser :: Parser Command
forecastParser =
  fmap Forecast $
    ForecastOpts
      <$> optional
            ( option auto
                ( long "lessons"
               <> metavar "N"
               <> help "Lessons per day to project for (default: your own measured pace)" ) )
      <*> option auto
            ( long "days"
           <> metavar "N"
           <> value 30
           <> showDefault
           <> help "Window over which to measure your recent lesson pace" )
      <*> optional
            ( option auto
                ( long "reviews-per-day"
               <> metavar "N"
               <> help "A daily review budget to solve for: report the lesson pace and the accuracy that would keep the load at N" ) )
      <*> switch
            ( long "refresh"
           <> help "Re-read your whole history from WaniKani instead of updating the local copy" )

leechesParser :: Parser Command
leechesParser =
  fmap Leeches $
    LeechesOpts
      <$> switch
            ( long "study"
           <> help "Interactively practice all tracked leeches; never submitted to WaniKani, only updates the local leech tracker" )
