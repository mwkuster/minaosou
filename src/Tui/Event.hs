{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Tui.Event
  ( SessionEnv(..)
  , handleEvent
  , shuffle
  , autoplayIfNeeded
  , verticalStep
  ) where

import qualified Api
import qualified Speech
import Tui.State
import Util (shortErr)

import Brick
import qualified Graphics.Vty as V

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, try)
import Control.Monad (unless, void, when)
import Data.Char (digitToInt)
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.Time (getCurrentTime)
import qualified Data.Set as S
import qualified Data.Text as T
import System.Random (randomRIO)

-- | What the handlers need besides the state: the session's actions, and
-- how a background action reports back. One value passed to all of them,
-- where there used to be four callbacks in a fixed order and the channel
-- kept in the state.
data SessionEnv = SessionEnv
  { envIO   :: SessionIO
  , envPost :: AppEvent -> IO ()
    -- ^ Deliver an event to this session. Whoever runs the session decides
    -- how; an event for a session that has since been left goes nowhere.
  }

envSync :: SessionEnv -> SyncHooks
envSync = sioSync . envIO

handleEvent :: SessionEnv -> BrickEvent Name AppEvent -> EventM Name AppState ()
handleEvent env (AppEvent (SubmitDone result)) = do
  modify (applySubmitDone (first describe result))
  pollSync env
  resubmitOnceThrough env
-- A synonym that was accepted counts the question correct, which can
-- complete its item just as an answer can.
handleEvent env (AppEvent (SynonymDone result)) = do
  modify (applySynonymDone (first describe result))
  resetMainScroll
  handOverCompleted env
handleEvent _ (AppEvent (SpeechDone result)) =
  modify $ \st -> case result of
    Right () -> st { stNotice = Nothing }
    Left e   -> st { stNotice = Nothing, stError = Just ("read-aloud failed: " <> describe e) }
handleEvent _ (AppEvent (ScheduleDone result)) =
  modify (applyScheduleDone (first describe result))
handleEvent _ (AppEvent (SubmitStepped step)) =
  modify (applySubmitProgress step)
-- The clock tick doubles as the moment to look at how the background
-- delivery is doing: often enough for a status line, and it keeps the worker
-- from ever having to reach into the UI.
handleEvent env (AppEvent (Tick now)) = do
  modify $ \st -> st { stClock = now }
  pollSync env
  resubmitOnceThrough env
handleEvent env (VtyEvent ev) = do
  st <- get
  -- Whatever was on screen while the user was thinking gets charged the time
  -- this event ends, so it has to be read before the handler runs.
  let onScreen = Api.subjId <$> onScreenSubject st
  case stOverlay st of
    LeaveConfirm   -> handleLeaveConfirm ev
    AllInfo        -> handleOverlay env ev
    UserInfo       -> handleOverlay env ev
    ReviewSchedule -> handleOverlay env ev
    NoOverlay      -> do
      if | Just t <- stTeach st -> handleTeaching env t ev
         | quizDone (stQuiz st) ->
          case stSubmit st of
            Confirming -> handleConfirm env ev
            InFlight{} -> handleSubmitting ev
            _          -> handleDone env ev
         | otherwise ->
          case qzPhase (stQuiz st) of
            WrongAnswer _ _     -> handleWrongAnswer env ev
            SynonymEntry _ _    -> handleSynonymEntry env ev
            SynonymSubmitting p -> handleSynonymWait p ev
            _                   -> handleNormal env ev
      autoplayIfNeeded
  accountTime onScreen
  handOverCompleted env
handleEvent _ _ = pure ()

describe :: SomeException -> T.Text
describe = T.pack . shortErr

resetMainScroll :: EventM Name AppState ()
resetMainScroll = vScrollToBeginning (viewportScroll MainViewport)

-- | Run an action off the event thread and post what came of it.
background :: SessionEnv -> (Either SomeException a -> AppEvent) -> IO a -> EventM Name AppState ()
background env report act =
  void . liftIO . forkIO $ try act >>= envPost env . report

-- | The ways out of a session, in one place. They only say how the person
-- left; the program around the session acts on it.
leave :: SessionExit -> EventM Name AppState ()
leave how = modify (\st -> st { stLeave = Just how })

quitApp, leaveForNextBatch :: EventM Name AppState ()
quitApp           = leave QuitApp
leaveForNextBatch = leave NextBatch

-- | Esc where it means "out of this session": asks first where leaving
-- would drop something, leaves at once where it would not ('requestLeave').
askToLeave :: EventM Name AppState ()
askToLeave = modify requestLeave

-- | "Leave?" is on screen. Only @y@ leaves. Enter does not, although it
-- confirms a submission: it is the key pressed all through a session, and a
-- stray Esc followed by the Enter meant for an answer must not be a way
-- out. Neither does a second Esc, which takes the question away again.
handleLeaveConfirm :: V.Event -> EventM Name AppState ()
handleLeaveConfirm ev =
  case ev of
    V.EvKey (V.KChar c) [] | c `elem` ("yY" :: String) -> modify (answerLeave True)
                           | c `elem` ("nN" :: String) -> modify (answerLeave False)
    V.EvKey V.KEsc []               -> modify (answerLeave False)
    V.EvKey (V.KChar 'q') [V.MCtrl] -> quitApp
    _                               -> pure ()

-- | Read the background delivery's current state into the session.
pollSync :: SessionEnv -> EventM Name AppState ()
pollSync env = liftIO (shPoll (envSync env)) >>= modify . applySync

-- | Ask for the submit result again once the reviews it listed as waiting
-- are through; see 'shouldResubmit'.
--
-- Checked on every look at the delivery state and when a result arrives,
-- because the last review can get through on either side of the result that
-- still lists it as waiting.
resubmitOnceThrough :: SessionEnv -> EventM Name AppState ()
resubmitOnceThrough env = do
  st <- get
  when (shouldResubmit st) (startSubmit env)

-- | @submit_as_you_go@: hand every item that has just been completed to the
-- background delivery, and once the last one is in, submit the batch
-- ('shouldAutoSubmit').
--
-- Runs after every event that can advance the queue rather than inside the
-- handlers that do, so a new way of completing an item cannot forget it.
handOverCompleted :: SessionEnv -> EventM Name AppState ()
handOverCompleted env = do
  st <- get
  when (deliversAsCompleted (stKind st)) $ do
    let ready = completedUnsent st
    unless (null ready) $ do
      liftIO (mapM_ (shEnqueue (envSync env) . snd) ready)
      put st { stEnqueued = foldr (S.insert . fst) (stEnqueued st) ready }
      pollSync env
  st' <- get
  when (shouldAutoSubmit st') (startSubmit env)

-- | Kick off the batch submission in the background and show its progress.
startSubmit :: SessionEnv -> EventM Name AppState ()
startSubmit env = do
  st <- get
  let (st', subs) = beginSubmit st
  put st'
  background env SubmitDone $
    sioSubmitBatch (envIO env) (envPost env . SubmitStepped) subs

-- | While a submission is in flight the only thing to do is leave. That is
-- safe at any point: every review is in the outbox file before it is sent,
-- so whatever has not gone out yet is sent by the next run.
handleSubmitting :: V.Event -> EventM Name AppState ()
handleSubmitting ev =
  case ev of
    V.EvKey (V.KChar 'q') [V.MCtrl] -> quitApp
    V.EvKey V.KEsc []               -> askToLeave
    _                               -> pure ()

-- | Close out the interval that just ended: charge it to the item that was on
-- screen for it, and stop the session timer if that event emptied the queue.
-- Driven by key events rather than by 'Tick' so the stop time is the moment
-- of the last answer, not up to a second later.
accountTime :: Maybe Api.SubjectId -> EventM Name AppState ()
accountTime onScreen = do
  now <- liftIO getCurrentTime
  modify (freezeClock now . chargeTime onScreen now)

-- | Auto-play the current question's audio on its first appearance this
-- session (config-gated). Called after every key event regardless of which
-- handler ran, so it can't be missed when a new handler advances the queue.
autoplayIfNeeded :: EventM Name AppState ()
autoplayIfNeeded = do
  st <- get
  case currentQuestion st of
    Just q | stTeach st == Nothing, shouldAutoplay st q -> do
      put (markAutoplayed q st)
      liftIO $ playAudio (stAudioPlayer st) (qSubject q)
    _ -> pure ()

-- | Open the review schedule's overlay and fetch the schedule for it, off
-- the event thread like everything else that waits on the network: this
-- used to block the whole screen for as long as the request and its retries
-- took. The overlay shows what comes back ('applyScheduleDone').
openReviewSchedule :: SessionEnv -> EventM Name AppState ()
openReviewSchedule env = do
  (st, fetch) <- openSchedule <$> get
  put st
  when fetch $ background env ScheduleDone (sioRefreshSummary (envIO env))

-- | ↑/k and ↓/j as a step of one line or one entry, up or down. For screens
-- where nothing is typed; where text is, only the arrows are free.
verticalStep :: V.Event -> Maybe Int
verticalStep ev = case ev of
  V.EvKey V.KUp []         -> Just (-1)
  V.EvKey (V.KChar 'k') [] -> Just (-1)
  V.EvKey V.KDown []       -> Just 1
  V.EvKey (V.KChar 'j') [] -> Just 1
  _                        -> Nothing

-- | The digits 1 to 9, which read the example sentence of that number aloud
-- wherever sentences are shown and nothing is typed.
sentenceKey :: V.Event -> Maybe Int
sentenceKey (V.EvKey (V.KChar c) []) | c >= '1', c <= '9' = Just (digitToInt c)
sentenceKey _ = Nothing

handleOverlay :: SessionEnv -> V.Event -> EventM Name AppState ()
handleOverlay env ev =
  case ev of
    V.EvKey (V.KChar 'a') [V.MCtrl] -> close
    V.EvKey (V.KChar 'u') [V.MCtrl] -> close
    V.EvKey (V.KChar 'v') [V.MCtrl] -> close
    V.EvKey V.KEsc []                -> close
    V.EvKey V.KEnter []              -> closeIfAllInfo
    _ | Just d <- verticalStep ev    -> scroll d
      -- No text is typed in an overlay, so the digits read the all-info
      -- overlay's example sentences aloud.
      | Just n <- sentenceKey ev     -> readSentence env n
      | otherwise                    -> pure ()
  where
    close = modify $ \st -> st { stOverlay = NoOverlay, stNotice = Nothing }
    closeIfAllInfo = do
      st <- get
      case stOverlay st of
        AllInfo -> close
        _       -> pure ()
    -- Total on purpose. This used to 'error' in the NoOverlay case, which
    -- was unreachable only by the caller's guard -- and an exception thrown
    -- here escapes 'customMain' entirely, skipping the end-of-session
    -- 'History.saveHistory' with no trace of why.
    scroll n = do
      st <- get
      case overlayViewport (stOverlay st) of
        Nothing -> pure ()
        Just vp -> vScrollBy (viewportScroll vp) n

-- | A lesson card is on screen. Nothing is typed here, so the keys are
-- plain ones: forward and back through the sections and items, audio, the
-- info overlays, and leaving. Past the last section of the last item the
-- quiz begins.
handleTeaching :: SessionEnv -> Teach -> V.Event -> EventM Name AppState ()
handleTeaching env t ev =
  case ev of
    V.EvKey V.KRight []      -> forward
    V.EvKey (V.KChar 'l') [] -> forward
    V.EvKey V.KEnter []      -> forward
    V.EvKey (V.KChar ' ') [] -> forward
    V.EvKey V.KLeft []       -> back
    V.EvKey (V.KChar 'h') [] -> back
    V.EvKey (V.KChar 'n') [] -> maybe startQuiz setTeach (teachNextItem t) >> resetMainScroll
    V.EvKey (V.KChar 'b') [] -> setTeach (teachPrevItem t) >> resetMainScroll
    V.EvKey (V.KChar 'p') [] -> playTaught
    V.EvKey (V.KChar 'p') [V.MCtrl] -> playTaught
    V.EvKey (V.KChar 'u') []        -> modify $ \st -> st { stOverlay = UserInfo }
    V.EvKey (V.KChar 'q') [] -> askToLeave
    V.EvKey (V.KChar 'q') [V.MCtrl] -> quitApp
    V.EvKey V.KEsc []        -> askToLeave
    _ | Just n <- sentenceKey ev  -> readSentence env n
      | Just d <- verticalStep ev -> vScrollBy (viewportScroll MainViewport) d
      | otherwise                 -> pure ()
  where
    setTeach t' = modify $ \st -> st { stTeach = Just t' }
    forward = maybe startQuiz setTeach (teachForward t) >> resetMainScroll
    back    = setTeach (teachBack t) >> resetMainScroll
    startQuiz = modify finishTeaching >> autoplayIfNeeded
    playTaught = do
      st <- get
      liftIO $ playAudio (stAudioPlayer st) (teachSubject t)


-- | Read the n-th example sentence on screen aloud, if there is one and a
-- @tts_command@ to read it with. The first time, the engine may take a
-- while: say so, and do it off the event thread. After that the recording
-- comes from the cache.
readSentence :: SessionEnv -> Int -> EventM Name AppState ()
readSentence env n = do
  st <- get
  case (sentenceToRead n st, stTtsCommand st, stAudioPlayer st) of
    (Just sentence, Just command, Just player) -> do
      put st { stNotice = Just "reading aloud…", stError = Nothing }
      background env SpeechDone (Speech.speak player command sentence)
    _ -> pure ()

-- | Settle the question on screen in the given way.
resolveCurrent :: Resolution -> EventM Name AppState ()
resolveCurrent how = do
  st <- get
  case currentQuestion st of
    Nothing -> pure ()
    Just q  -> put (onQuiz (resolve how q) st) >> resetMainScroll

-- | Ctrl-key actions shared between asking a question and showing a wrong
-- answer: override/requeue the current question, play audio, open an overlay
-- or the review schedule, and scroll the current-question viewport.
-- 'Nothing' means the event isn't one of these, so the caller falls through
-- to its own handling (answer submission vs. requeue-as-wrong, etc).
handleSharedCtrlKeys :: SessionEnv -> V.Event -> Maybe (EventM Name AppState ())
handleSharedCtrlKeys env ev = case ev of
  -- Unsent reviews are retried on a timer; this is for not waiting for it.
  V.EvKey (V.KChar 's') [V.MCtrl] -> Just (retryDelivery env)

  V.EvKey (V.KChar 'o') [V.MCtrl] -> Just (resolveCurrent Overridden)
  V.EvKey (V.KChar 'r') [V.MCtrl] -> Just (resolveCurrent Deferred)

  V.EvKey (V.KChar 'p') [V.MCtrl] -> Just $ do
    st <- get
    case currentQuestion st of
      Just q | hasAudio q st -> liftIO $ playAudio (stAudioPlayer st) (qSubject q)
      _ -> pure ()

  V.EvKey (V.KChar 'a') [V.MCtrl] -> Just $
    modify $ \st -> st { stOverlay = AllInfo }
  V.EvKey (V.KChar 'u') [V.MCtrl] -> Just $
    modify $ \st -> st { stOverlay = UserInfo }
  V.EvKey (V.KChar 'v') [V.MCtrl] -> Just (openReviewSchedule env)

  V.EvKey V.KUp []   -> Just $ vScrollBy (viewportScroll MainViewport) (-1)
  V.EvKey V.KDown [] -> Just $ vScrollBy (viewportScroll MainViewport) 1

  _ -> Nothing

retryDelivery :: SessionEnv -> EventM Name AppState ()
retryDelivery env = liftIO (shRetryNow (envSync env)) >> pollSync env

handleWrongAnswer :: SessionEnv -> V.Event -> EventM Name AppState ()
handleWrongAnswer env ev =
  case handleSharedCtrlKeys env ev of
    Just action -> action
    Nothing -> case ev of
      -- Add a meaning synonym to WaniKani (meaning questions only -- WaniKani
      -- has no reading synonyms). Opens an editable field pre-filled with the
      -- answer just given; the submit itself happens in handleSynonymEntry.
      V.EvKey (V.KChar 'y') [V.MCtrl] -> do
        st <- get
        case (qzPhase (stQuiz st), currentQuestion st) of
          (WrongAnswer inp acc, Just q)
            | qKind q == QMeaning ->
                put (setPhase (SynonymEntry inp (inp, acc)) st)
                  { stError = Nothing, stNotice = Nothing }
          _ -> pure ()

      V.EvKey V.KEnter [] -> resolveCurrent Missed

      -- Out of the session, as from the question. This used to go back to
      -- the question as though it had never been answered, with no miss
      -- recorded -- and with the leave window in front of it, saying "stay"
      -- did the same. The wrong answer is left standing: staying comes back
      -- to this screen, where the miss is still to be accepted (Enter),
      -- overridden or put off.
      V.EvKey V.KEsc [] -> askToLeave

      _ -> pure ()

setPhase :: QuizPhase -> AppState -> AppState
setPhase phase = onQuiz (\qz -> qz { qzPhase = phase })

-- | Editing a meaning synonym (see the Ctrl-y case above). Enter validates
-- and, if valid, fires the async add; Esc cancels back to the wrong-answer
-- screen. A validation failure (empty, too long, duplicate, over the cap)
-- is shown without any network call.
handleSynonymEntry :: SessionEnv -> V.Event -> EventM Name AppState ()
handleSynonymEntry env ev = do
  st <- get
  case qzPhase (stQuiz st) of
    SynonymEntry buf payload@(inp, acc) -> case ev of
      V.EvKey V.KEsc [] ->
        put (setPhase (WrongAnswer inp acc) st) { stError = Nothing }

      V.EvKey V.KEnter [] ->
        case currentQuestion st of
          Nothing -> pure ()
          Just q  ->
            let subj     = qSubject q
                existing = Api.subjUserSynonyms subj
                accepted = acceptedMeanings subj
            in case mergeSynonym existing accepted buf of
                 Left reason   -> put st { stError = Just reason }
                 Right newList -> do
                   put (setPhase (SynonymSubmitting payload) st)
                     { stError = Nothing, stNotice = Nothing }
                   background env SynonymDone $
                     sioAddSynonym (envIO env)
                       (Api.subjId subj) (Api.subjStudyMaterialId subj) newList

      V.EvKey k [] | k `elem` [V.KBS, V.KDel] ->
        put (setPhase (SynonymEntry (if T.null buf then buf else T.init buf) payload) st)
          { stError = Nothing }

      V.EvKey (V.KChar c) [] ->
        put (setPhase (SynonymEntry (buf <> T.singleton c) payload) st) { stError = Nothing }

      _ -> pure ()
    _ -> pure ()

-- | "Adding synonym…" is on screen. The request can take as long as the
-- network makes it, and this used to ignore every key until it was back --
-- Esc and Ctrl-q included. Esc now goes back to the wrong answer without
-- waiting (the synonym is still recorded when it lands; see
-- 'applySynonymDone'), and Ctrl-q leaves.
handleSynonymWait :: (T.Text, [String]) -> V.Event -> EventM Name AppState ()
handleSynonymWait (inp, acc) ev =
  case ev of
    V.EvKey V.KEsc []               -> modify (setPhase (WrongAnswer inp acc))
    V.EvKey (V.KChar 'q') [V.MCtrl] -> quitApp
    _                               -> pure ()

handleConfirm :: SessionEnv -> V.Event -> EventM Name AppState ()
handleConfirm env ev =
  case ev of
    V.EvKey (V.KChar 'y') [] -> startSubmit env
    V.EvKey V.KEnter []      -> startSubmit env
    V.EvKey (V.KChar 'n') [] -> cancel
    V.EvKey V.KEsc []        -> cancel
    _                        -> pure ()
  where
    cancel = modify $ \st -> st { stSubmit = NotSubmitted }

-- | The Done screen, when no submission is being confirmed or is in flight.
handleDone :: SessionEnv -> V.Event -> EventM Name AppState ()
handleDone env ev =
  case ev of
    V.EvKey (V.KChar 'q') [V.MCtrl] -> quitApp
    V.EvKey V.KEsc []               -> askToLeave
    V.EvKey (V.KChar 'u') [V.MCtrl] ->
      modify $ \st -> st { stOverlay = UserInfo }
    V.EvKey (V.KChar 'v') [V.MCtrl] -> openReviewSchedule env
    V.EvKey (V.KChar 's') [V.MCtrl] -> do
      st <- get
      case doneCtrlS st of
        RetryDelivery -> retryDelivery env
        SubmitNow     -> startSubmit env
        AskConfirm    -> put st { stSubmit = Confirming }
    V.EvKey (V.KChar 'n') [V.MCtrl] -> do
      st <- get
      when (hasNextBatch st) leaveForNextBatch
    _ | Just d <- verticalStep ev -> vScrollBy (viewportScroll DoneViewport) d
      | otherwise                 -> pure ()

handleNormal :: SessionEnv -> V.Event -> EventM Name AppState ()
handleNormal env ev =
  case handleSharedCtrlKeys env ev of
    Just action -> action
    Nothing -> case ev of
      V.EvKey (V.KChar 'q') [V.MCtrl] -> quitApp
      V.EvKey V.KEsc []               -> askToLeave

      V.EvKey V.KEnter [] -> do
        st <- get
        case currentQuestion st of
          Nothing -> pure ()
          Just q  ->
            let ans = T.strip (qzInput (stQuiz st))
            in unless (T.null ans) $
                 put (onQuiz (answer q ans) st) >> resetMainScroll

      V.EvKey k [] | k `elem` [V.KBS, V.KDel] ->
        modify . onQuiz $ \qz -> qz
          { qzInput = if T.null (qzInput qz) then T.empty else T.init (qzInput qz)
          , qzPhase = Asking
          }

      V.EvKey (V.KChar c) [] ->
        modify $ \st ->
          (onQuiz (\qz -> qz { qzInput = qzInput qz <> T.singleton c, qzPhase = Asking }) st)
            { stError = Nothing, stNotice = Nothing }

      _ -> pure ()

-- | Fire-and-forget audio playback via configured external player.
playAudio :: Maybe String -> Api.Subject -> IO ()
playAudio Nothing _ = pure ()
playAudio (Just cmd) subj =
  case Api.subjAudioUrls subj of
    [] -> pure ()
    urls -> do
      i <- randomRIO (0, length urls - 1)
      Speech.playWith cmd (T.unpack (urls !! i))

shuffle :: [a] -> IO [a]
shuffle xs = go xs []
  where
    go [] acc = pure acc
    go ys acc = do
      i <- randomRIO (0, length ys - 1)
      case splitAt i ys of
        (front, a:back) -> go (front ++ back) (a : acc)
        _               -> pure acc
