{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The application: one long-lived terminal UI with a stack of screens.
--
-- Home lists what there is to do; each entry opens a screen; Esc goes back
-- one level. A study session is one of those screens: its own state and
-- handlers live in "Tui", and this module hands it events, draws it, and
-- acts on how it was left -- back to Home, straight on to the next batch,
-- or out of the program. One delivery worker serves every session of the
-- run, so reviews and lesson starts keep going out while the person moves
-- between screens.
--
-- Anything that waits on the network runs in a background thread and comes
-- back as an event. The events of a session carry its id, and the result
-- of preparing a batch the id of the request, so that a late answer never
-- lands on a screen it no longer belongs to.
module App
  ( Start(..)
  , runApp
  ) where

import qualified Api
import qualified App.State as S
import App.State (Screen(..), Loadable(..))
import qualified Cli
import qualified Config
import qualified Forecast
import qualified ForecastCache
import qualified History
import qualified Study
import qualified SubmitWorker as SW
import qualified Tui
import Util (shortErr, trySync, groupDigits)

import Brick
import Brick.BChan (BChan, newBChan, writeBChan)
import qualified Brick.Widgets.Border as B
import qualified Brick.Widgets.Center as C
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCP

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_, forever, void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, getCurrentTime, utcToLocalTime)
import Data.Time.Format (defaultTimeLocale, formatTime)

-- | Where the program begins: on Home, or straight in a session (the
-- @study@, @lessons@ and @leeches --study@ shortcuts). Without Home, leaving
-- the session ends the program.
data Start = StartHome | StartActivity Study.Activity

--------------------------------------------------------------------------------
-- State
--------------------------------------------------------------------------------

-- | A running study session.
data Run = Run
  { rId       :: Int
  , rActivity :: Study.Activity
  , rState    :: Tui.AppState
  , rIO       :: Tui.SessionIO
  , rFinish   :: Tui.SessionOutcome -> IO ()
  }

data Event
  = Ticked UTCTime
  | ForSession Int Tui.AppEvent
  | BatchReady Int Study.Activity (Either Text (Maybe Study.Prepared))
  | HomeLoaded (Either Text S.HomeCounts)
  | ScheduleLoaded (Either Text (UTCTime, Api.Summary))
  | ForecastLoaded (Either Text (Api.SrsSystem, ForecastCache.Cache))
  | ForecastProgress Text

data Top = Top
  { tEnv       :: Study.Env
  , tWorker    :: SW.Worker
  , tChan      :: BChan Event
  , tStack     :: [Screen]      -- ^ the screens below the session, if one runs
  , tSession   :: Maybe Run     -- ^ on top of the stack when there is one
  , tNextId    :: Int
  , tPending   :: Int           -- ^ the batch request the loading screen waits for
  , tHome      :: Loadable S.HomeCounts
  , tHomeSel   :: Int
  , tBatch     :: S.BatchSizes  -- ^ batch sizes on Home, for this run
  , tSchedule  :: Loadable (UTCTime, Api.Summary)
  , tForecast  :: Loadable (Api.SrsSystem, ForecastCache.Cache)
  , tForecastProgress :: Text
  , tPace      :: Maybe Int     -- ^ lessons/day chosen on the Forecast screen
  , tSettings  :: S.SettingsForm
  , tClock     :: UTCTime
  , tSync      :: SW.Snapshot
  , tHelp      :: Bool
  , tFarewell  :: Maybe Text    -- ^ printed after the program leaves the terminal
  }

-- | The screen on top, not counting a session.
topScreen :: Top -> Maybe Screen
topScreen t = case tStack t of
  (s : _) -> Just s
  []      -> Nothing

--------------------------------------------------------------------------------
-- Running
--------------------------------------------------------------------------------

runApp :: Study.Env -> Start -> IO ()
runApp env start =
  Study.withDelivery env $ \worker -> do
    chan <- newBChan 64
    now  <- getCurrentTime
    cfg  <- Config.loadConfig
    let t0 = Top
          { tEnv = env, tWorker = worker, tChan = chan, tStack = [], tSession = Nothing
          , tNextId = 1, tPending = 0, tHome = NotLoaded, tHomeSel = 0
          , tBatch = S.batchSizes (Study.envSettings env) (Study.lessonBatchSize env)
          , tSchedule = NotLoaded, tForecast = NotLoaded, tForecastProgress = ""
          , tPace = Nothing, tSettings = S.settingsForm cfg
          , tClock = now, tSync = SW.emptySnapshot, tHelp = False, tFarewell = Nothing }
        buildVty = VCP.mkVty V.defaultConfig
        app = App
          { appDraw         = drawTop
          , appChooseCursor = neverShowCursor
          , appHandleEvent  = handleTop
          , appStartEvent   = case start of
              StartHome         -> openHome
              StartActivity act -> startActivity act
          , appAttrMap      = const Tui.theMap
          }
    vty <- buildVty
    final <- withTicker chan (customMain vty buildVty (Just chan) app t0)
    forM_ (tFarewell final) (putStrLn . T.unpack)

-- | A background thread posting the time once a second: the session timer,
-- countdowns, and the moment to look at the delivery.
withTicker :: BChan Event -> IO a -> IO a
withTicker chan =
  bracket (forkIO tick) killThread . const
  where
    tick = forever $ do
      threadDelay 1000000
      writeBChan chan . Ticked =<< getCurrentTime

-- | Run an action off the event thread and post what came of it.
background :: Top -> IO Event -> EventM Tui.Name Top ()
background t act = void . liftIO . forkIO $ act >>= writeBChan (tChan t)

-- | Run an action off the event thread, turning a failure into words.
fetching :: Top -> (Either Text a -> Event) -> IO a -> EventM Tui.Name Top ()
fetching t report act =
  background t (report . either (Left . T.pack . shortErr) Right <$> trySync act)

--------------------------------------------------------------------------------
-- Moving between screens
--------------------------------------------------------------------------------

push :: Screen -> EventM Tui.Name Top ()
push s = modify (\t -> t { tStack = s : tStack t, tHelp = False })
  >> vScrollToBeginning (viewportScroll Tui.ScreenViewport)

-- | Back one level. Coming back to Home refreshes its counts; with nothing
-- left underneath, the program ends.
back :: EventM Tui.Name Top ()
back = do
  modify (\t -> t { tStack = drop 1 (tStack t), tHelp = False })
  t <- get
  case topScreen t of
    Nothing         -> halt
    Just HomeScreen -> loadHome
    Just _          -> pure ()

openHome :: EventM Tui.Name Top ()
openHome = push HomeScreen >> loadHome

loadHome :: EventM Tui.Name Top ()
loadHome = do
  t <- get
  put t { tHome = case tHome t of { Loaded c -> Loaded c; _ -> Loading } }
  fetching t HomeLoaded $ do
    now     <- getCurrentTime
    summary <- Api.getSummary (Study.envToken (tEnv t))
    leeches <- M.size . History.activeLeeches <$> History.loadHistory
    pure (S.homeCounts now summary leeches)

-- | Fetch a batch of this activity and open a session on it.
startActivity :: Study.Activity -> EventM Tui.Name Top ()
startActivity act = do
  t <- get
  let req = tNextId t
      batch = S.stopTyping (tBatch t)
      -- Home's batch size for this activity, for this round only.
      env = Study.withSettings (S.applyBatch act batch (Study.envSettings (tEnv t))) (tEnv t)
  put t { tNextId = req + 1, tPending = req, tBatch = batch }
  push (LoadingScreen act)
  t' <- get
  background t' $
    BatchReady req act . either (Left . T.pack . shortErr) Right
      <$> trySync (Study.prepare env (tWorker t') act)

-- | The batch is ready: start its session on top of the loading screen's
-- place.
openSession :: Study.Activity -> Study.Prepared -> EventM Tui.Name Top ()
openSession act p = do
  st0 <- liftIO (Tui.startSession (Study.pConfig p) (Study.pData p))
  sync <- liftIO (Tui.shPoll (Tui.sioSync (Study.pIO p)))
  t <- get
  let run = Run { rId = tNextId t, rActivity = act, rState = Tui.applySync sync st0
                , rIO = Study.pIO p, rFinish = Study.pFinish p }
  put t { tNextId = tNextId t + 1, tStack = drop 1 (tStack t), tSession = Just run }
  inSession Tui.autoplayIfNeeded
  vScrollToBeginning (viewportScroll Tui.MainViewport)

-- | Run a session handler on the running session, then act on how it was
-- left, if it was.
inSession :: EventM Tui.Name Tui.AppState () -> EventM Tui.Name Top ()
inSession handler = do
  t <- get
  forM_ (tSession t) $ \run -> do
    (st', ()) <- nestEventM (rState run) handler
    modify (\t' -> t' { tSession = Just run { rState = st' } })
    forM_ (Tui.stLeave st') $ \how -> do
      liftIO (rFinish run (Tui.sessionOutcome st'))
      modify (\t' -> t' { tSession = Nothing })
      case how of
        Tui.Back      -> afterSession
        Tui.NextBatch -> startActivity (rActivity run)
        Tui.QuitApp   -> halt

-- | A session was left: whatever is underneath comes back, refreshed if it
-- is Home; with nothing underneath, the program ends.
afterSession :: EventM Tui.Name Top ()
afterSession = do
  t <- get
  case topScreen t of
    Nothing         -> halt
    Just HomeScreen -> loadHome
    Just _          -> pure ()

sessionEnv :: Top -> Run -> Tui.SessionEnv
sessionEnv t run = Tui.SessionEnv
  { Tui.envIO   = rIO run
  , Tui.envPost = writeBChan (tChan t) . ForSession (rId run)
  }

--------------------------------------------------------------------------------
-- Events
--------------------------------------------------------------------------------

handleTop :: BrickEvent Tui.Name Event -> EventM Tui.Name Top ()
handleTop (AppEvent ev) = case ev of
  Ticked now -> do
    t <- get
    snap <- liftIO (SW.snapshot (tWorker t))
    put t { tClock = now, tSync = snap }
    forM_ (tSession t) $ \run -> inSession (Tui.handleEvent (sessionEnv t run) (AppEvent (Tui.Tick now)))

  ForSession i sev -> do
    t <- get
    forM_ (tSession t) $ \run ->
      when (rId run == i) $ inSession (Tui.handleEvent (sessionEnv t run) (AppEvent sev))

  BatchReady req act result -> do
    t <- get
    when (tPending t == req && topScreen t == Just (LoadingScreen act)) $
      case result of
        Right (Just p) -> openSession act p
        Right Nothing  -> nothingToDo act
        Left err       -> notice ("Could not fetch from WaniKani: " <> err)

  HomeLoaded r     -> modify $ \t -> t { tHome = either LoadFailed Loaded r }
  ScheduleLoaded r -> modify $ \t -> t { tSchedule = either LoadFailed Loaded r }
  ForecastLoaded r -> modify $ \t -> t { tForecast = either LoadFailed Loaded r, tForecastProgress = "" }
  ForecastProgress p -> modify $ \t -> t { tForecastProgress = p }

handleTop (VtyEvent ev) = do
  t <- get
  case tSession t of
    Just run -> inSession (Tui.handleEvent (sessionEnv t run) (VtyEvent ev))
    Nothing
      | tHelp t   -> modify (\t' -> t' { tHelp = False })
      | otherwise -> forM_ (topScreen t) (handleScreen (S.sfEdit (tSettings t) /= Nothing) ev)
handleTop _ = pure ()

-- | Nothing to do for this activity. On a screen of its own when there is
-- somewhere to go back to; otherwise the program ends and says so.
nothingToDo :: Study.Activity -> EventM Tui.Name Top ()
nothingToDo act = notice $ case act of
  Study.ReviewsActivity  -> "No reviews available right now."
  Study.LessonsActivity  -> "No lessons available right now."
  Study.PracticeActivity -> "No leeches to practise."

notice :: Text -> EventM Tui.Name Top ()
notice msg = do
  modify (\t -> t { tStack = drop 1 (tStack t) })
  t <- get
  if null (tStack t)
    then put t { tFarewell = Just msg } >> halt
    else push (NoticeScreen msg)

handleScreen :: Bool -> V.Event -> Screen -> EventM Tui.Name Top ()
handleScreen typing ev screen
  | V.EvKey (V.KChar 'q') [V.MCtrl] <- ev = halt
  | V.EvKey (V.KChar '?') [] <- ev, not editing = modify (\t -> t { tHelp = True })
  | otherwise = case screen of
      HomeScreen      -> handleHome ev
      LoadingScreen _ -> when (isBack ev) back
      NoticeScreen _  -> when (isBack ev || ev == V.EvKey V.KEnter []) back
      ScheduleScreen  -> handleSchedule ev
      ForecastScreen  -> handleForecast ev
      SettingsScreen  -> handleSettings ev
  where
    -- A question mark typed into a setting is part of the value.
    editing = screen == SettingsScreen && typing

isBack :: V.Event -> Bool
isBack ev = ev == V.EvKey V.KEsc [] || ev == V.EvKey (V.KChar 'q') []

scroll :: Int -> EventM Tui.Name Top ()
scroll = vScrollBy (viewportScroll Tui.ScreenViewport)

handleHome :: V.Event -> EventM Tui.Name Top ()
handleHome ev = case ev of
  V.EvKey (V.KChar c) [] | Just e <- lookup c [ (S.entryKey e, e) | e <- S.homeEntries ] -> open e
  V.EvKey V.KEnter [] -> do
    t <- get
    open (S.homeEntries !! tHomeSel t)
  V.EvKey V.KUp []         -> move (-1)
  V.EvKey (V.KChar 'k') [] -> move (-1)
  V.EvKey V.KDown []       -> move 1
  V.EvKey (V.KChar 'j') [] -> move 1
  V.EvKey (V.KChar c) [] | c >= '0', c <= '9' -> batch (\e -> S.typeBatchDigit e c)
  V.EvKey V.KBS []         -> batch S.eraseBatchDigit
  V.EvKey V.KLeft []       -> batch (S.stepBatch (-1))
  V.EvKey V.KRight []      -> batch (S.stepBatch 1)
  _ | isBack ev            -> halt
  _                        -> pure ()
  where
    move d = modify $ \t -> t { tHomeSel = max 0 (min (length S.homeEntries - 1) (tHomeSel t + d))
                              , tBatch = S.stopTyping (tBatch t) }
    batch f = do
      t <- get
      put t { tBatch = f (S.homeEntries !! tHomeSel t) (tBatch t) }
    open e = do
      modify $ \t -> t { tHomeSel = fromEnum e }
      case e of
        S.EReviews  -> startActivity Study.ReviewsActivity
        S.ELessons  -> startActivity Study.LessonsActivity
        S.EPractice -> startActivity Study.PracticeActivity
        S.ESchedule -> push ScheduleScreen >> loadSchedule
        S.EForecast -> do
          push ForecastScreen
          t <- get
          case tForecast t of
            Loaded _ -> pure ()
            Loading  -> pure ()
            _        -> loadForecast False
        S.ESettings -> do
          cfg <- liftIO Config.loadConfig
          modify $ \t -> t { tSettings = S.settingsForm cfg }
          push SettingsScreen

loadSchedule :: EventM Tui.Name Top ()
loadSchedule = do
  t <- get
  put t { tSchedule = Loading }
  fetching t ScheduleLoaded $ (,) <$> getCurrentTime <*> Api.getSummary (Study.envToken (tEnv t))

handleSchedule :: V.Event -> EventM Tui.Name Top ()
handleSchedule ev = case ev of
  V.EvKey (V.KChar 'r') [] -> loadSchedule
  V.EvKey V.KUp []         -> scroll (-1)
  V.EvKey (V.KChar 'k') [] -> scroll (-1)
  V.EvKey V.KDown []       -> scroll 1
  V.EvKey (V.KChar 'j') [] -> scroll 1
  _ | isBack ev            -> back
  _                        -> pure ()

loadForecast :: Bool -> EventM Tui.Name Top ()
loadForecast refresh = do
  t <- get
  put t { tForecast = Loading, tForecastProgress = "" }
  let progress incremental what n =
        writeBChan (tChan t) . ForecastProgress . T.pack $
          (if incremental then "Checking your " else "Reading your ") <> what <> "… "
          <> groupDigits n <> (if incremental then " changed" else " records")
  background t $
    ForecastLoaded . either (Left . T.pack) Right
      <$> Forecast.loadForecast (Study.envToken (tEnv t)) refresh progress

handleForecast :: V.Event -> EventM Tui.Name Top ()
handleForecast ev = case ev of
  V.EvKey V.KRight []      -> step 1
  V.EvKey (V.KChar '+') [] -> step 1
  V.EvKey V.KLeft []       -> step (-1)
  V.EvKey (V.KChar '-') [] -> step (-1)
  V.EvKey (V.KChar '0') [] -> modify $ \t -> t { tPace = Nothing }
  V.EvKey (V.KChar 'r') [] -> loadForecast False
  V.EvKey V.KUp []         -> scroll (-1)
  V.EvKey (V.KChar 'k') [] -> scroll (-1)
  V.EvKey V.KDown []       -> scroll 1
  V.EvKey (V.KChar 'j') [] -> scroll 1
  _ | isBack ev            -> back
  _                        -> pure ()
  where
    step d = do
      t <- get
      case tForecast t of
        Loaded (_, cache) ->
          put t { tPace = S.stepPace d
                    (Forecast.measuredPace Forecast.defaultParams (tClock t) (ForecastCache.cacheProgress cache))
                    (tPace t) }
        _ -> pure ()

handleSettings :: V.Event -> EventM Tui.Name Top ()
handleSettings ev = do
  t <- get
  let sf = tSettings t
  case S.sfEdit sf of
    Just _ -> case ev of
      V.EvKey V.KEnter [] -> case S.confirmEdit sf of
        Left why        -> setForm sf { S.sfMessage = Just why }
        Right (sf', ch) -> save sf' ch
      V.EvKey V.KEsc []        -> setForm (S.cancelEdit sf)
      V.EvKey V.KBS []         -> setForm (S.backspace sf)
      V.EvKey (V.KChar c) []   -> setForm (S.typeChar c sf)
      _                        -> pure ()
    Nothing -> case ev of
      V.EvKey V.KUp []         -> setForm (S.selectField (-1) sf)
      V.EvKey (V.KChar 'k') [] -> setForm (S.selectField (-1) sf)
      V.EvKey V.KDown []       -> setForm (S.selectField 1 sf)
      V.EvKey (V.KChar 'j') [] -> setForm (S.selectField 1 sf)
      V.EvKey V.KEnter []      -> maybe (setForm (S.beginEdit sf)) (uncurry save) (S.toggleField sf)
      V.EvKey (V.KChar ' ') [] -> maybe (pure ()) (uncurry save) (S.toggleField sf)
      V.EvKey (V.KChar 'd') [] -> uncurry save (S.resetField sf)
      _ | isBack ev            -> back
      _                        -> pure ()
  where
    setForm sf = modify $ \t -> t { tSettings = sf }
    -- Every change is written at once, and the run takes it on: there is
    -- no "save" step to forget.
    save sf (key, value) = do
      r <- liftIO (Config.saveConfigValues [(key, value)])
      case r of
        Left err -> setForm sf { S.sfMessage = Just ("could not save: " <> T.pack err) }
        Right () -> do
          cfg <- liftIO Config.loadConfig
          modify $ \t ->
            let env' = Study.withSettings
                         (Study.reviewSettings cfg (Cli.StudyOpts Nothing Nothing False))
                         (tEnv t)
            in t { tSettings = sf { S.sfMessage = Just "saved" }
                 , tEnv = env'
                 -- Home's sizes start again from the new settings.
                 , tBatch = S.batchSizes (Study.envSettings env') (Study.lessonBatchSize env')
                 }

--------------------------------------------------------------------------------
-- Drawing
--------------------------------------------------------------------------------

drawTop :: Top -> [Widget Tui.Name]
drawTop t = case tSession t of
  Just run -> Tui.drawUi (rState run)
  Nothing  ->
    [ C.center $ hLimit 100 $ vBox
        [ statusRow t
        , B.borderWithLabel (str (" " <> title <> " ")) $
            vLimit 30 $ viewport Tui.ScreenViewport Vertical $ padAll 1 body
        , padTop (Pad 1) $ Tui.hintBox hints
        ]
    ]
  where
    screen = fromMaybe HomeScreen (topScreen t)
    kind   = S.screenKind screen
    title  = screenTitle screen
    body
      | tHelp t   = drawHelp kind
      | otherwise = drawScreen t screen
    hints
      | tHelp t   = ["any key=close help"]
      | otherwise = take 4 [ k <> "=" <> d | (k, d) <- S.keysFor kind ] ++ ["?=all keys"]

screenTitle :: Screen -> String
screenTitle s = case s of
  HomeScreen      -> "minaosou"
  LoadingScreen a -> activityName a
  ScheduleScreen  -> "Review schedule"
  ForecastScreen  -> "Forecast"
  SettingsScreen  -> "Settings"
  NoticeScreen _  -> "minaosou"

activityName :: Study.Activity -> String
activityName a = case a of
  Study.ReviewsActivity  -> "Reviews"
  Study.LessonsActivity  -> "Lessons"
  Study.PracticeActivity -> "Leech practice"

-- | The delivery status, on every screen: it is where a run that has lost
-- its connection says so.
statusRow :: Top -> Widget Tui.Name
statusRow t =
  case Tui.syncStatusText (tClock t) (tSync t) of
    Nothing   -> str " "
    Just line -> withAttr (attrName (if Tui.syncNeedsAttention (tSync t) then "warn" else "timer")) (txt line)

drawHelp :: S.ScreenKind -> Widget Tui.Name
drawHelp kind = vBox $
  withAttr (attrName "header") (str "Keys") : str " " :
  [ hBox [ withAttr (attrName "ok") (txt (T.justifyLeft 22 ' ' k)), txt d ] | (k, d) <- S.keysFor kind ]
  ++ [ str " ", withAttr (attrName "hint") (str "Ctrl-q quits from anywhere.") ]

drawScreen :: Top -> Screen -> Widget Tui.Name
drawScreen t screen = case screen of
  HomeScreen      -> drawHome t
  LoadingScreen a -> str ("Fetching " <> map toLowerAscii (activityName a) <> " from WaniKani…")
  NoticeScreen m  -> Tui.wideTxtWrap m
  ScheduleScreen  -> drawSchedule t
  ForecastScreen  -> drawForecast t
  SettingsScreen  -> drawSettings (tSettings t)
  where toLowerAscii c = if c >= 'A' && c <= 'Z' then toEnum (fromEnum c + 32) else c

drawHome :: Top -> Widget Tui.Name
drawHome t = vBox $
  [ hBox [ withAttr (attrName "header") (txt (Api.userUsername user))
         , txt (" · level " <> T.pack (show (Api.userLevel user))) ]
  , str " "
  ] ++ zipWith entry [0 ..] S.homeEntries
    ++ [ str " " ] ++ status
  where
    user = Study.envUser (tEnv t)
    counts = case tHome t of { Loaded c -> Just c; _ -> Nothing }
    status = case tHome t of
      Loading      -> [ withAttr (attrName "hint") (str "checking WaniKani…") ]
      LoadFailed e -> [ withAttr (attrName "bad") (Tui.wideTxtWrap ("Could not reach WaniKani: " <> e)) ]
      _            -> []
    entry :: Int -> S.HomeEntry -> Widget Tui.Name
    entry i e =
      let selected = i == tHomeSel t
          marker   = if selected then "▸ " else "  "
          label    = T.justifyLeft 16 ' ' (entryName e)
          line     = hBox
            [ str marker
            , withAttr (attrName "ok") (str [S.entryKey e])
            , txt ("  " <> label)
            , batchField e
            , withAttr (attrName "hint") (txt (entryDetail e))
            ]
      in if selected then withAttr (attrName "header") line else line
    entryName e = case e of
      S.EReviews  -> "Reviews"
      S.ELessons  -> "Lessons"
      S.EPractice -> "Leech practice"
      S.ESchedule -> "Schedule"
      S.EForecast -> "Forecast"
      S.ESettings -> "Settings"
    entryDetail e = case (e, counts) of
      (S.EReviews, Just c)  -> T.pack (show (S.hcReviewsNow c)) <> " due now"
                               <> maybe "" (\(at, n) -> "   next: " <> T.pack (show n) <> " at " <> hhmm at) (S.hcNextReviews c)
      (S.ELessons, Just c)  -> T.pack (show (S.hcLessons c)) <> " waiting"
      (S.EPractice, Just c) -> T.pack (show (S.hcLeeches c)) <> " leeches"
      (S.ESchedule, _)      -> "the next 24 hours"
      (S.EForecast, _)      -> "your daily load at a lesson pace"
      (S.ESettings, _)      -> "batch sizes, audio, sending"
      _                     -> ""
    hhmm at = T.pack (formatTime defaultTimeLocale "%H:%M" (utcToLocalTime (Study.envTZ (tEnv t)) at))
    -- The batch size, in a box: what the next round of this entry takes.
    batchField e = case S.batchOf e (tBatch t) of
      Nothing -> txt (T.replicate 8 " ")
      Just n  ->
        let typing = S.bsTyping (tBatch t) == Just e
            shown  = T.justifyRight 3 ' ' (S.batchShown e n) <> (if typing then "▏" else " ")
        in hBox [ str "[", withAttr (attrName (if typing then "input" else "header")) (txt shown), str "]  " ]

drawSchedule :: Top -> Widget Tui.Name
drawSchedule t = case tSchedule t of
  Loaded (at, summary) ->
    let rows = Api.reviewsPerHourNext24 at summary
        fmtHour u = formatTime defaultTimeLocale "%a %H:00" (utcToLocalTime (Study.envTZ (tEnv t)) u)
    in vBox $
         [ withAttr (attrName "header") (str ("Available now: " <> show (Api.reviewsAvailableNow at summary)))
         , str " "
         , withAttr (attrName "hint") (str "Hour        New   Open")
         ] ++
         [ str (fmtHour h <> "   " <> pad 3 (show n) <> "   " <> pad 4 (show o)) | (h, n, o) <- rows ]
  Loading      -> str "Fetching the schedule…"
  LoadFailed e -> withAttr (attrName "bad") (Tui.wideTxtWrap ("Could not fetch the schedule: " <> e))
  NotLoaded    -> str " "
  where pad n s = replicate (n - length s) ' ' <> s

drawForecast :: Top -> Widget Tui.Name
drawForecast t = case tForecast t of
  Loaded (sys, cache) ->
    let params = Forecast.defaultParams { Forecast.fpLessons = tPace t }
        report = Forecast.forecastReport params sys (tClock t)
                   (ForecastCache.cacheProgress cache) (ForecastCache.cacheStats cache)
    in vBox $
         [ withAttr (attrName "header") $ str $
             maybe "At your measured lesson pace" (\n -> "At " <> show n <> " lessons a day") (tPace t)
             <> "   (←/→ to change, 0 for your own)"
         , str " " ]
         ++ map (\l -> str (if null l then " " else l)) report
  Loading      -> vBox [ str "Reading your history from WaniKani…"
                       , withAttr (attrName "hint") (txt (tForecastProgress t)) ]
  LoadFailed e -> withAttr (attrName "bad") (Tui.wideTxtWrap (T.pack "" <> e))
  NotLoaded    -> str " "

drawSettings :: S.SettingsForm -> Widget Tui.Name
drawSettings sf = vBox $
  zipWith field [0 ..] (S.sfFields sf)
  ++ [ str " " ]
  ++ [ withAttr (attrName (if m == "saved" then "ok" else "warn")) (txt m) | Just m <- [S.sfMessage sf] ]
  ++ [ withAttr (attrName "hint") (str "Changes are written to the config file at once. The API token is set with minaosou init.") ]
  where
    field :: Int -> S.Field -> Widget Tui.Name
    field i f =
      let selected = i == S.sfSel sf
          value = case (selected, S.sfEdit sf) of
            (True, Just buf) -> withAttr (attrName "input") (txt (buf <> "▏"))
            _ -> (if isNothing (S.fValue f) then withAttr (attrName "hint") else id) (txt (S.fieldShown f))
          line = hBox [ str (if selected then "▸ " else "  "), txt (T.justifyLeft 38 ' ' (S.fLabel f)), value ]
      in if selected then withAttr (attrName "header") line else line
