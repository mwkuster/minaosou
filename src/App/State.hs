{-# LANGUAGE OverloadedStrings #-}

-- | The application around the study sessions, as data: a stack of screens
-- and what each one shows. Pure, so the decisions -- what Home lists, how
-- the stack moves, how a setting is edited -- are tested without a
-- terminal. "App" runs it.
module App.State
  ( -- * Screens
    Screen(..)
  , screenKind
  , ScreenKind(..)
  , Loadable(..)

    -- * Home
  , HomeCounts(..)
  , HomeEntry(..)
  , homeEntries
  , entryKey
  , homeCounts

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

import Data.Char (isDigit)
import Data.List (sortOn)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

--------------------------------------------------------------------------------
-- Screens
--------------------------------------------------------------------------------

-- | Something that is fetched in the background.
data Loadable a = NotLoaded | Loading | Loaded a | LoadFailed Text
  deriving (Show, Eq)

-- | One screen of the stack. A study session is not among these: it carries
-- a running session's state and actions, which "App" keeps beside the
-- stack ('ScreenKind' names it for the pure parts).
data Screen
  = HomeScreen
  | LoadingScreen Study.Activity
  | ScheduleScreen
  | ForecastScreen
  | SettingsScreen
  | NoticeScreen Text
  deriving (Show, Eq)

data ScreenKind = KHome | KLoading | KSession | KSchedule | KForecast | KSettings | KNotice
  deriving (Show, Eq)

screenKind :: Screen -> ScreenKind
screenKind s = case s of
  HomeScreen      -> KHome
  LoadingScreen _ -> KLoading
  ScheduleScreen  -> KSchedule
  ForecastScreen  -> KForecast
  SettingsScreen  -> KSettings
  NoticeScreen _  -> KNotice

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
  , bsTyping   :: Maybe HomeEntry
    -- ^ The entry whose number is being typed. The first digit replaces
    -- what was there; the following ones are appended.
  } deriving (Show, Eq)

-- | The sizes the settings give. @lessons@ is the one the run would use
-- (the config's, or else the one set on WaniKani).
batchSizes :: Study.Settings -> Int -> BatchSizes
batchSizes settings lessons = BatchSizes
  { bsReviews  = fromAll (Study.sBatchSize settings)
  , bsLessons  = lessons
  , bsPractice = fromAll (Study.sBatchSize settings)
  , bsTyping   = Nothing
  }
  where fromAll n = if n == maxBound then 0 else n

-- | The size an entry has, if it has one.
batchOf :: HomeEntry -> BatchSizes -> Maybe Int
batchOf e bs = case e of
  EReviews  -> Just (bsReviews bs)
  ELessons  -> Just (bsLessons bs)
  EPractice -> Just (bsPractice bs)
  _         -> Nothing

-- | As Home shows it: 0 is "all" where it means that.
batchShown :: HomeEntry -> Int -> Text
batchShown e n
  | n == 0, e /= ELessons = "all"
  | otherwise             = T.pack (show n)

-- | The smallest size an entry takes: a lesson batch of nothing is not a
-- lesson, while 0 reviews or practice items means all of them.
minBatch :: HomeEntry -> Int
minBatch ELessons = 1
minBatch _        = 0

setBatch :: HomeEntry -> Int -> BatchSizes -> BatchSizes
setBatch e n bs = case e of
  EReviews  -> bs { bsReviews = n }
  ELessons  -> bs { bsLessons = n }
  EPractice -> bs { bsPractice = n }
  _         -> bs

-- | A digit typed on Home for the selected entry.
typeBatchDigit :: HomeEntry -> Char -> BatchSizes -> BatchSizes
typeBatchDigit e c bs = case batchOf e bs of
  Nothing -> bs
  Just old
    | c < '0' || c > '9' -> bs
    | otherwise ->
        let d   = fromEnum c - fromEnum '0'
            new = if bsTyping bs == Just e then min 999 (old * 10 + d) else d
        in (setBatch e new bs) { bsTyping = Just e }

eraseBatchDigit :: HomeEntry -> BatchSizes -> BatchSizes
eraseBatchDigit e bs = case batchOf e bs of
  Nothing  -> bs
  Just old -> (setBatch e (old `div` 10) bs) { bsTyping = Just e }

-- | One more or one fewer.
stepBatch :: Int -> HomeEntry -> BatchSizes -> BatchSizes
stepBatch delta e bs = case batchOf e bs of
  Nothing  -> bs
  Just old -> (setBatch e (min 999 (max (minBatch e) (old + delta))) bs) { bsTyping = Nothing }

-- | Typing is over (the selection moved, or the round is being started); a
-- lesson size typed down to nothing becomes one.
stopTyping :: BatchSizes -> BatchSizes
stopTyping bs = bs { bsTyping = Nothing, bsLessons = max 1 (bsLessons bs) }

-- | The settings for a round of this activity, with Home's size for it.
applyBatch :: Study.Activity -> BatchSizes -> Study.Settings -> Study.Settings
applyBatch act bs settings = case act of
  Study.ReviewsActivity  -> settings { Study.sBatchSize = toAll (bsReviews bs) }
  Study.LessonsActivity  -> settings { Study.sLessonBatch = Just (max 1 (bsLessons bs)) }
  Study.PracticeActivity -> settings { Study.sBatchSize = toAll (bsPractice bs) }
  where toAll n = if n <= 0 then maxBound else n

--------------------------------------------------------------------------------
-- Forecast
--------------------------------------------------------------------------------

-- | One step up or down from the pace shown, never below one. From the
-- measured pace (which may be fractional) the first step lands on a whole
-- number.
stepPace :: Int -> Double -> Maybe Int -> Maybe Int
stepPace delta measured chosen =
  Just (max 1 (current + delta))
  where
    current = fromMaybe (max 1 (round measured)) chosen

--------------------------------------------------------------------------------
-- Settings
--------------------------------------------------------------------------------

data FieldType = IntField | BoolField | TextField
  deriving (Show, Eq)

-- | One line of the Settings screen: a config key, what it is called, and
-- its value as the config file has it ('Nothing' = not set, so the default
-- applies).
data Field = Field
  { fKey     :: String
  , fLabel   :: Text
  , fType    :: FieldType
  , fValue   :: Maybe String
  , fDefault :: Text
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
      [ Field "batch_size" "Reviews per batch" IntField
          (show <$> Config.cfgBatchSize cfg) (T.pack (show Config.defaultBatchSize) <> " (0 = all)")
      , Field "lesson_batch_size" "Lessons per batch" IntField
          (show <$> Config.cfgLessonBatchSize cfg) "your WaniKani setting"
      , Field "requeue_after" "Requeue a missed question after" IntField
          (show <$> Config.cfgRequeueAfter cfg) (T.pack (show Config.defaultRequeueAfter))
      , Field "submit_as_you_go" "Send each review as it is completed" BoolField
          (boolText <$> Config.cfgSubmitAsYouGo cfg) "yes"
      , Field "audio_player" "Audio player command" TextField
          (Config.cfgAudioPlayer cfg) "none"
      , Field "audio_autoplay" "Play reading audio automatically" BoolField
          (boolText <$> Config.cfgAudioAutoplay cfg) "no"
      , Field "tts_command" "Read sentences aloud with" TextField
          (Config.cfgTtsCommand cfg) "nothing"
      ]
  , sfSel     = 0
  , sfEdit    = Nothing
  , sfMessage = Nothing
  }
  where boolText b = if b then "true" else "false"

-- | A field's value as shown: what the file says, or the default.
fieldShown :: Field -> Text
fieldShown f = case fValue f of
  Nothing -> fDefault f <> " (default)"
  Just v  -> case fType f of
    BoolField -> if v == "true" then "yes" else "no"
    _         -> T.pack v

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
  BoolField -> sf
  _         -> sf { sfEdit = Just (maybe "" T.pack (fValue (selected sf))), sfMessage = Nothing }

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
         IntField
           | null v || all isDigit v -> ok
           | otherwise               -> Left (fLabel field <> " has to be a whole number")
         _ -> ok

-- | Flip a yes/no field. 'Nothing' for any other kind.
toggleField :: SettingsForm -> Maybe (SettingsForm, (String, Maybe String))
toggleField sf = case fType field of
  BoolField ->
    let isOn = maybe (fDefault field == "yes") (== "true") (fValue field)
        v    = if isOn then "false" else "true"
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
keysFor :: ScreenKind -> [(Text, Text)]
keysFor k = case k of
  KHome ->
    [ ("r", "reviews"), ("l", "lessons"), ("p", "leech practice")
    , ("s", "review schedule"), ("f", "forecast"), ("c", "settings")
    , ("↑↓ / j k, Enter", "choose an entry")
    , ("0-9, Backspace", "type the batch size of the chosen entry, for this run")
    , ("← →", "batch size one less / one more")
    , ("q / Esc", "quit") ]
  KLoading  -> [ ("Esc", "back") ]
  KNotice   -> [ ("Enter / Esc", "back") ]
  KSchedule -> [ ("r", "refresh"), ("↑↓ / j k", "scroll"), ("Esc / q", "back") ]
  KForecast ->
    [ ("→ / +", "one more lesson a day"), ("← / -", "one fewer")
    , ("0", "back to your measured pace"), ("r", "read your history again")
    , ("↑↓ / j k", "scroll"), ("Esc / q", "back") ]
  KSettings ->
    [ ("↑↓ / j k", "choose a setting"), ("Enter", "change it (yes/no: switch it)")
    , ("d", "back to the default"), ("Esc", "back (changes are already saved)") ]
  KSession -> []
