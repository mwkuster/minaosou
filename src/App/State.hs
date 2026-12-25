{-# LANGUAGE OverloadedStrings #-}

-- | The application around the study sessions, as data: the screens and
-- what each one shows. Pure, so the decisions -- what Home lists and opens,
-- what a round's batch size is, how a setting is edited -- are tested
-- without a terminal. "App" runs it, and moves the stack.
module App.State
  ( -- * Screens
    Screen(..)
  , Loadable(..)

    -- * Home
  , HomeCounts(..)
  , HomeEntry(..)
  , homeEntries
  , entryKey
  , entryTarget
  , entryActivity
  , entryName
  , moveEntry
  , homeCounts

    -- * Activities
  , activityName
  , nothingToDo

    -- * Batch sizes on Home
  , BatchSizes(..)
  , batchSizes
  , batchOf
  , batchShown
  , typeBatchDigit
  , eraseBatchDigit
  , stepBatch
  , stopTyping
  , applyBatch

    -- * Forecast
  , stepPace

    -- * Settings
  , FieldType(..)
  , Field(..)
  , SettingsForm(..)
  , settingsForm
  , fieldShown
  , selectField
  , beginEdit
  , typeChar
  , backspace
  , confirmEdit
  , cancelEdit
  , toggleField
  , resetField

    -- * Keys
  , keysFor
  ) where

import qualified Api
import qualified Config
import qualified Study
import Util (Loadable(..))

import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

--------------------------------------------------------------------------------
-- Screens
--------------------------------------------------------------------------------

-- | One screen of the stack. A study session is not among these: it carries
-- a running session's state and actions, which "App" keeps beside the
-- stack.
data Screen
  = HomeScreen
  | LoadingScreen Int Study.Activity
    -- ^ Waiting for a batch of this activity, under the id of the request
    -- that went out for it: an answer to any other request is not for this
    -- screen.
  | ScheduleScreen
  | ForecastScreen
  | SettingsScreen
  | NoticeScreen Text
  deriving (Show, Eq)

--------------------------------------------------------------------------------
-- Home
--------------------------------------------------------------------------------

-- | What Home shows next to its entries. Fetched when Home is shown, and
-- again each time the person comes back to it -- not on a timer.
data HomeCounts = HomeCounts
  { hcReviewsNow  :: Int
  , hcNextReviews :: Maybe (UTCTime, Int)  -- ^ the next hour with new reviews, and how many
  , hcLessons     :: Int
  , hcLeeches     :: Int
  } deriving (Show, Eq)

-- | Reviews first, as decided for 2.0.
data HomeEntry = EReviews | ELessons | EPractice | ESchedule | EForecast | ESettings
  deriving (Show, Eq, Enum, Bounded)

homeEntries :: [HomeEntry]
homeEntries = [minBound .. maxBound]

-- | The key that opens an entry.
entryKey :: HomeEntry -> Char
entryKey e = case e of
  EReviews  -> 'r'
  ELessons  -> 'l'
  EPractice -> 'p'
  ESchedule -> 's'
  EForecast -> 'f'
  ESettings -> 'c'

-- | What an entry opens: a round of an activity, or a screen.
entryTarget :: HomeEntry -> Either Study.Activity Screen
entryTarget e = case e of
  EReviews  -> Left Study.ReviewsActivity
  ELessons  -> Left Study.LessonsActivity
  EPractice -> Left Study.PracticeActivity
  ESchedule -> Right ScheduleScreen
  EForecast -> Right ForecastScreen
  ESettings -> Right SettingsScreen

-- | The activity an entry starts, for those that start one. These are the
-- entries with a batch size.
entryActivity :: HomeEntry -> Maybe Study.Activity
entryActivity = either Just (const Nothing) . entryTarget

entryName :: HomeEntry -> Text
entryName e = case entryTarget e of
  Left act             -> activityName act
  Right ScheduleScreen -> "Schedule"
  Right ForecastScreen -> "Forecast"
  Right _              -> "Settings"

-- | The entry this many places further down (or up), stopping at the ends.
moveEntry :: Int -> HomeEntry -> HomeEntry
moveEntry delta e =
  toEnum (max (fromEnum (minBound :: HomeEntry))
            (min (fromEnum (maxBound :: HomeEntry)) (fromEnum e + delta)))

-- | What an activity is called, wherever it is named.
activityName :: Study.Activity -> Text
activityName a = case a of
  Study.ReviewsActivity  -> "Reviews"
  Study.LessonsActivity  -> "Lessons"
  Study.PracticeActivity -> "Leech practice"

-- | What to say when there is no batch of an activity to be had.
nothingToDo :: Study.Activity -> Text
nothingToDo a = case a of
  Study.ReviewsActivity  -> "No reviews available right now."
  Study.LessonsActivity  -> "No lessons available right now."
  Study.PracticeActivity -> "No leeches to practise."

-- | Home's counts, from a summary and the leech count.
homeCounts :: UTCTime -> Api.Summary -> Int -> HomeCounts
homeCounts now summary leeches = HomeCounts
  { hcReviewsNow  = Api.reviewsAvailableNow now summary
  -- The exact time of the next reviews, as WaniKani has it; the hourly
  -- schedule would round it to its slot.
  , hcNextReviews = case sortOn fst [ (Api.rbAvailableAt b, length (Api.rbSubjectIds b))
                                    | b <- Api.summaryReviews summary
                                    , Api.rbAvailableAt b > now
                                    , not (null (Api.rbSubjectIds b)) ] of
      (x : _) -> Just x
      []      -> Nothing
  , hcLessons     = length (Api.summaryLessons summary)
  , hcLeeches     = leeches
  }

--------------------------------------------------------------------------------
-- Batch sizes on Home
--
-- How many items the next round of reviews, lessons or leech practice
-- takes. Filled in from the settings, and changed on Home for the run --
-- the config file is not touched; that is what Settings is for.
--------------------------------------------------------------------------------

data BatchSizes = BatchSizes
  { bsReviews  :: Int        -- ^ 0 = all that are due
  , bsLessons  :: Int
  , bsPractice :: Int        -- ^ 0 = all tracked leeches
  , bsTyping   :: Maybe Study.Activity
    -- ^ The activity whose number is being typed. The first digit replaces
    -- what was there; the following ones are appended.
  } deriving (Show, Eq)

-- | The sizes the settings give. @lessons@ is the one the run would use
-- (the config's, or else the one set on WaniKani).
batchSizes :: Study.Settings -> Int -> BatchSizes
batchSizes settings lessons = BatchSizes
  { bsReviews  = Study.batchWritten (Study.sBatchSize settings)
  , bsLessons  = lessons
  , bsPractice = Study.batchWritten (Study.sBatchSize settings)
  , bsTyping   = Nothing
  }

-- | The size of an activity's next round.
batchOf :: Study.Activity -> BatchSizes -> Int
batchOf act bs = case act of
  Study.ReviewsActivity  -> bsReviews bs
  Study.LessonsActivity  -> bsLessons bs
  Study.PracticeActivity -> bsPractice bs

-- | As Home shows it: 0 is "all" where it means that.
batchShown :: Study.Activity -> Int -> Text
batchShown act n
  | n == 0, minBatch act == 0 = "all"
  | otherwise                 = T.pack (show n)

-- | The smallest size a round takes: a lesson batch of nothing is not a
-- lesson, while 0 reviews or practice items means all of them.
minBatch :: Study.Activity -> Int
minBatch Study.LessonsActivity = 1
minBatch _                     = 0

maxBatch :: Int
maxBatch = 999

setBatch :: Study.Activity -> Int -> BatchSizes -> BatchSizes
setBatch act n bs = case act of
  Study.ReviewsActivity  -> bs { bsReviews = n }
  Study.LessonsActivity  -> bs { bsLessons = n }
  Study.PracticeActivity -> bs { bsPractice = n }

-- | A digit typed on Home for the selected entry's activity.
typeBatchDigit :: Study.Activity -> Char -> BatchSizes -> BatchSizes
typeBatchDigit act c bs
  | c < '0' || c > '9' = bs
  | otherwise =
      let d   = fromEnum c - fromEnum '0'
          new = if bsTyping bs == Just act then min maxBatch (batchOf act bs * 10 + d) else d
      in (setBatch act new bs) { bsTyping = Just act }

eraseBatchDigit :: Study.Activity -> BatchSizes -> BatchSizes
eraseBatchDigit act bs = (setBatch act (batchOf act bs `div` 10) bs) { bsTyping = Just act }

-- | One more or one fewer.
stepBatch :: Int -> Study.Activity -> BatchSizes -> BatchSizes
stepBatch delta act bs =
  (setBatch act (min maxBatch (max (minBatch act) (batchOf act bs + delta))) bs) { bsTyping = Nothing }

-- | Typing is over (the selection moved, or the round is being started); a
-- lesson size typed down to nothing becomes one.
stopTyping :: BatchSizes -> BatchSizes
stopTyping bs = bs
  { bsTyping  = Nothing
  , bsLessons = max (minBatch Study.LessonsActivity) (bsLessons bs)
  }

-- | The settings for a round of this activity, with Home's size for it.
applyBatch :: Study.Activity -> BatchSizes -> Study.Settings -> Study.Settings
applyBatch act bs settings = case act of
  Study.LessonsActivity -> settings { Study.sLessonBatch = Just size }
  _                     -> settings { Study.sBatchSize = Study.batchLimit size }
  where size = max (minBatch act) (batchOf act bs)

--------------------------------------------------------------------------------
-- Forecast
--------------------------------------------------------------------------------

-- | One step up or down from the pace shown, never below one. @shown@ is
-- the pace the report is worked out for while none has been chosen
-- ('Forecast.paceInEffect'); it may be fractional, and the first step from
-- it lands on a whole number.
stepPace :: Int -> Double -> Maybe Int -> Maybe Int
stepPace delta shown chosen =
  Just (max 1 (current + delta))
  where
    current = fromMaybe (max 1 (round shown)) chosen

--------------------------------------------------------------------------------
-- Settings
--------------------------------------------------------------------------------

-- | What kind of value a setting takes, and with it what applies when the
-- config file does not set it. For a number or a text that is only ever
-- shown, so it is a description; for a yes/no it is the value itself,
-- because switching an unset one has to start from it.
data FieldType
  = IntField Text
  | BoolField Bool
  | TextField Text
  deriving (Show, Eq)

-- | One line of the Settings screen: a config key, what it is called, and
-- its value as the config file has it ('Nothing' = not set, so the default
-- applies).
data Field = Field
  { fKey   :: String
  , fLabel :: Text
  , fType  :: FieldType
  , fValue :: Maybe String
  } deriving (Show, Eq)

data SettingsForm = SettingsForm
  { sfFields  :: [Field]
  , sfSel     :: Int
  , sfEdit    :: Maybe Text      -- ^ the text being typed for the selected field
  , sfMessage :: Maybe Text      -- ^ what came of the last change, or why it was refused
  } deriving (Show, Eq)

-- | The settings as the config file has them. The token is not among them:
-- it is a secret, and @minaosou init@ is where it is set.
settingsForm :: Config.MinaosouConfig -> SettingsForm
settingsForm cfg = SettingsForm
  { sfFields =
      [ Field "batch_size" "Reviews per batch"
          (IntField (T.pack (show Config.defaultBatchSize) <> " (0 = all)"))
          (show <$> Config.cfgBatchSize cfg)
      , Field "lesson_batch_size" "Lessons per batch"
          (IntField "your WaniKani setting")
          (show <$> Config.cfgLessonBatchSize cfg)
      , Field "requeue_after" "Requeue a missed question after"
          (IntField (T.pack (show Config.defaultRequeueAfter)))
          (show <$> Config.cfgRequeueAfter cfg)
      , Field "submit_as_you_go" "Send each review as it is completed"
          (BoolField Config.defaultSubmitAsYouGo)
          (boolText <$> Config.cfgSubmitAsYouGo cfg)
      , Field "audio_player" "Audio player command"
          (TextField "none")
          (Config.cfgAudioPlayer cfg)
      , Field "audio_autoplay" "Play reading audio automatically"
          (BoolField Config.defaultAudioAutoplay)
          (boolText <$> Config.cfgAudioAutoplay cfg)
      , Field "tts_command" "Read sentences aloud with"
          (TextField "nothing")
          (Config.cfgTtsCommand cfg)
      ]
  , sfSel     = 0
  , sfEdit    = Nothing
  , sfMessage = Nothing
  }

-- | A yes/no as the config file spells it.
boolText :: Bool -> String
boolText b = if b then "true" else "false"

yesNo :: Bool -> Text
yesNo b = if b then "yes" else "no"

-- | A field's value as shown: what the file says, or the default.
fieldShown :: Field -> Text
fieldShown f = case (fValue f, fType f) of
  (Nothing, IntField d)  -> d <> " (default)"
  (Nothing, TextField d) -> d <> " (default)"
  (Nothing, BoolField d) -> yesNo d <> " (default)"
  (Just v, BoolField _)  -> yesNo (v == boolText True)
  (Just v, _)            -> T.pack v

selectField :: Int -> SettingsForm -> SettingsForm
selectField delta sf
  | sfEdit sf /= Nothing = sf
  | otherwise = sf { sfSel = max 0 (min (length (sfFields sf) - 1) (sfSel sf + delta)) }

selected :: SettingsForm -> Field
selected sf = sfFields sf !! sfSel sf

-- | Start typing a new value for the selected field. A yes/no field is
-- toggled instead ('toggleField').
beginEdit :: SettingsForm -> SettingsForm
beginEdit sf = case fType (selected sf) of
  BoolField _ -> sf
  _           -> sf { sfEdit = Just (maybe "" T.pack (fValue (selected sf))), sfMessage = Nothing }

typeChar :: Char -> SettingsForm -> SettingsForm
typeChar c sf = case sfEdit sf of
  Just buf -> sf { sfEdit = Just (T.snoc buf c) }
  Nothing  -> sf

backspace :: SettingsForm -> SettingsForm
backspace sf = case sfEdit sf of
  Just buf | not (T.null buf) -> sf { sfEdit = Just (T.init buf) }
  _                           -> sf

cancelEdit :: SettingsForm -> SettingsForm
cancelEdit sf = sf { sfEdit = Nothing }

-- | Finish typing: the change to write to the config file, or why the value
-- is not acceptable (the field stays in editing then). An empty value
-- removes the key, so the default applies again.
confirmEdit :: SettingsForm -> Either Text (SettingsForm, (String, Maybe String))
confirmEdit sf = case sfEdit sf of
  Nothing -> Left "nothing is being edited"
  Just buf ->
    let v     = T.unpack (T.strip buf)
        field = selected sf
        ok    = Right (setValue (if null v then Nothing else Just v) sf, (fKey field, if null v then Nothing else Just v))
    in case fType field of
         IntField _
           | null v || all isDigit v -> ok
           | otherwise               -> Left (fLabel field <> " has to be a whole number")
         _ -> ok

-- | Flip a yes/no field. 'Nothing' for any other kind.
toggleField :: SettingsForm -> Maybe (SettingsForm, (String, Maybe String))
toggleField sf = case fType field of
  BoolField byDefault ->
    let isOn = maybe byDefault (== boolText True) (fValue field)
        v    = boolText (not isOn)
    in Just (setValue (Just v) sf, (fKey field, Just v))
  _ -> Nothing
  where field = selected sf

-- | Back to the default: remove the key from the config file.
resetField :: SettingsForm -> (SettingsForm, (String, Maybe String))
resetField sf = (setValue Nothing sf, (fKey (selected sf), Nothing))

setValue :: Maybe String -> SettingsForm -> SettingsForm
setValue v sf = sf
  { sfFields = [ if i == sfSel sf then f { fValue = v } else f | (i, f) <- zip [0 ..] (sfFields sf) ]
  , sfEdit   = Nothing
  }

--------------------------------------------------------------------------------
-- Keys
--------------------------------------------------------------------------------

-- | The keys of a screen, as shown by @?@. One table per screen, so the
-- help says what the handler does.
keysFor :: Screen -> [(Text, Text)]
keysFor screen = case screen of
  HomeScreen ->
    [ ("r", "reviews"), ("l", "lessons"), ("p", "leech practice")
    , ("s", "review schedule"), ("f", "forecast"), ("c", "settings")
    , ("↑↓ / j k, Enter", "choose an entry")
    , ("0-9, Backspace", "type the batch size of the chosen entry, for this run")
    , ("← →", "batch size one less / one more")
    , ("q / Esc", "quit") ]
  LoadingScreen{} -> [ ("Esc", "back") ]
  NoticeScreen{}  -> [ ("Enter / Esc", "back") ]
  ScheduleScreen  -> [ ("r", "refresh"), ("↑↓ / j k", "scroll"), ("Esc / q", "back") ]
  ForecastScreen ->
    [ ("→ / +", "one more lesson a day"), ("← / -", "one fewer")
    , ("0", "back to your measured pace"), ("r", "read your history again")
    , ("↑↓ / j k", "scroll"), ("Esc / q", "back") ]
  SettingsScreen ->
    [ ("↑↓ / j k", "choose a setting"), ("Enter", "change it (yes/no: switch it)")
    , ("d", "back to the default"), ("Esc", "back (changes are already saved)") ]
