{-# LANGUAGE OverloadedStrings #-}

module Tui.State
  ( -- Types
    Name(..)
  , Overlay(..)
  , QKind(..)
  , Q(..)
  , Progress(..)
  , Submission(..)
  , SubmitResult(..)
  , SubmitStep(..)
  , SubmitProgress(..)
  , SubmitPhase(..)
  , AppEvent(..)
  , AppState(..)
  , StudyConfig(..)
  , SessionKind(..)
  , Delivery(..)
  , isPractice
  , isLessons
  , deliversAsCompleted
  , detailsHeading
  , SyncHooks(..)
  , noSync
  , SessionIO(..)
  , SessionData(..)
  , SessionOutcome(..)
  , SessionExit(..)
  , initSession
  , sessionOutcome

    -- Teaching
  , Section(..)
  , sections
  , Teach(..)
  , newTeach
  , teachSubject
  , teachSection
  , teachForward
  , teachBack
  , teachNextItem
  , teachPrevItem
  , finishTeaching
  , ReadAloud(..)
  , readAloud
  , sentenceToRead
  , onScreenSubject

    -- The quiz
  , Quiz(..)
  , QuizPhase(..)
  , Resolution(..)
  , newQuiz
  , quizDone
  , quizCurrent
  , resolve
  , answer
  , requeueAfterK

    -- Session logic
  , onQuiz
  , currentQuestion
  , infoQuestion
  , overlayViewport
  , leavingLoses
  , requestLeave
  , answerLeave
  , leaveWarning
  , openSchedule
  , applyScheduleDone
  , submitResult
  , wasSubmitted
  , hasNextBatch
  , submitBanner
  , beginSubmit
  , applySubmitDone
  , applySubmitProgress
  , shouldResubmit
  , shouldAutoSubmit
  , DoneAction(..)
  , doneCtrlS
  , applySynonymDone

    -- Progress / submissions
  , startSubmitProgress
  , applySubmitStep
  , submitProgressText
  , markOk
  , incWrong
  , mkSubmissions
  , itemComplete
  , completedUnsent
  , shownDetails
  , applySync
  , syncStatusText
  , syncNeedsAttention
  , sessionWrongCounts
  , recordableWrongCounts
  , initProgress

    -- Setup
  , mkQuestions
  , spaceOutSameSubject
  , acceptedReadings

    -- Synonyms
  , mergeSynonym
  , maxSynonyms
  , maxSynonymLength
  , applyAddedSynonyms

    -- Answer checking / display
  , checkAnswer
  , acceptedMeanings
  , normMeaning
  , normReading
  , britishToAmerican
  , displayItem
  , displayCore
  , displayTag
  , kindLabel
  , displayInput
  , hasAudio
  , shouldAutoplay
  , markAutoplayed
  , missedBeforeLabel

    -- Session stats
  , missedItem
  , sessionItemTally
  , accuracyShare
  , formatAccuracy
  , AccuracyBand(..)
  , accuracyBand

    -- Session timer
  , formatElapsed
  , formatAvgPerItem
  , elapsedLabel
  , sessionElapsed
  , chargeTime
  , freezeClock
  , subjectTime
  ) where

import qualified Api
import qualified Romaji
import qualified SubmitWorker as SW
import Util (Loadable(..), isLoading)

import Control.Exception (SomeException)
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, nominalDiffTimeToSeconds)
import Data.Time.LocalTime (TimeZone)
import Numeric (showFFloat)

--------------------------------------------------------------------------------
-- Questions
--------------------------------------------------------------------------------

data QKind = QMeaning | QReading
  deriving (Show, Eq, Ord)

data Q = Q
  { qSubject :: Api.Subject
  , qKind    :: QKind
  } deriving (Show, Eq)

data Progress = Progress
  { pMeaningOk     :: Bool
  , pReadingNeeded :: Bool
  , pReadingOk     :: Bool
  , pMeaningWrong  :: Int
  , pReadingWrong  :: Int
  } deriving (Show, Eq)

--------------------------------------------------------------------------------
-- The quiz
--
-- Asking a queue of questions until every one has been answered correctly:
-- the part of a session that knows nothing about batches, submitting or
-- WaniKani. A review session runs one; so will a lesson.
--------------------------------------------------------------------------------

-- | Where the question on screen stands.
data QuizPhase
  = Asking
  | WrongAnswer Text [String]  -- ^ what was typed, and what would have been accepted
  | Feedback Text              -- ^ the previous question's outcome, shown until typing starts
  | SynonymEntry Text (Text, [String])
    -- ^ Editing a meaning synonym to add to WaniKani. First field is the
    -- editable buffer (pre-filled with the answer the user just gave); the
    -- pair is the 'WrongAnswer' payload to restore on cancel.
  | SynonymSubmitting (Text, [String])
    -- ^ The synonym add is in flight. Carries the 'WrongAnswer' payload to
    -- go back to if it fails or is not waited for.
  deriving (Show, Eq)

data Quiz = Quiz
  { qzQueue         :: [Q]       -- ^ still to be answered; the head is on screen
  , qzInput         :: Text
  , qzProgress      :: M.Map Api.SubjectId Progress
  , qzPhase         :: QuizPhase
  , qzLastCompleted :: Maybe Q   -- ^ last question to leave the queue head
  , qzRequeueAfter  :: Int
  , qzCorrect       :: Int       -- ^ answers counted correct, overrides included
  , qzWrong         :: Int
  , qzOverridden    :: Int
  } deriving (Show, Eq)

-- | A quiz about these subjects, asking these questions in this order.
newQuiz :: Int -> [Api.Subject] -> [Q] -> Quiz
newQuiz requeueAfter subjects queue = Quiz
  { qzQueue         = queue
  , qzInput         = T.empty
  , qzProgress      = M.fromList [ (Api.subjId s, initProgress s) | s <- subjects ]
  , qzPhase         = Asking
  , qzLastCompleted = Nothing
  , qzRequeueAfter  = requeueAfter
  , qzCorrect       = 0
  , qzWrong         = 0
  , qzOverridden    = 0
  }

-- | Every question has been answered. This is the one definition of "the
-- quiz is over": it is not also kept as a phase that could disagree.
quizDone :: Quiz -> Bool
quizDone = null . qzQueue

quizCurrent :: Quiz -> Maybe Q
quizCurrent qz = case qzQueue qz of
  []      -> Nothing
  (q : _) -> Just q

-- | What becomes of the question on screen.
data Resolution
  = Correct     -- ^ answered correctly
  | Overridden  -- ^ answered wrongly, and the person says it should count
  | Missed      -- ^ answered wrongly; comes back later, and counts as a miss
  | Deferred    -- ^ put off; comes back later, and counts as nothing
  deriving (Show, Eq)

-- | Take the question off the head of the queue and account for it.
resolve :: Resolution -> Q -> Quiz -> Quiz
resolve how q qz = qz
  { qzQueue         = queue'
  , qzProgress      = progress'
  , qzCorrect       = qzCorrect qz + count answered
  , qzWrong         = qzWrong qz + count (how == Missed)
  , qzOverridden    = qzOverridden qz + count (how == Overridden)
  , qzInput         = T.empty
  , qzPhase         = if null queue' then Asking else Feedback said
  , qzLastCompleted = Just q
  }
  where
    answered  = how == Correct || how == Overridden
    rest      = drop 1 (qzQueue qz)
    queue'
      | answered  = rest
      | otherwise = requeueAfterK (qzRequeueAfter qz) q rest
    progress' = case how of
      Missed   -> incWrong (qSubject q) (qKind q) (qzProgress qz)
      Deferred -> qzProgress qz
      _        -> markOk (qSubject q) (qKind q) (qzProgress qz)
    said = case how of
      Correct    -> "✓"
      Overridden -> "override"
      _          -> "requeued"
    count c = if c then 1 else 0 :: Int

-- | Check a typed answer: a correct one resolves the question, a wrong one
-- is shown next to what would have been accepted. Nothing is counted for a
-- wrong answer yet -- that happens when the person accepts the miss
-- ('Missed') rather than overriding it or adding a synonym.
answer :: Q -> Text -> Quiz -> Quiz
answer q given qz =
  let (ok, expected) = checkAnswer q given
  in if ok
       then resolve Correct q qz
       else qz { qzInput = T.empty, qzPhase = WrongAnswer given expected }

-- | Question to display in the all-info overlay. While a wrong answer is on
-- screen the user is still acting on the current item, so always show that.
-- Otherwise, if no input has been typed yet for the next question, prefer
-- the last completed question so the user can review what they just
-- answered.
quizInfoQuestion :: Quiz -> Maybe Q
quizInfoQuestion qz =
  case qzPhase qz of
    WrongAnswer _ _ -> quizCurrent qz
    _ ->
      case qzLastCompleted qz of
        Just q | T.null (qzInput qz) -> Just q
        _                            -> quizCurrent qz

requeueAfterK :: Int -> Q -> [Q] -> [Q]
requeueAfterK k q qs =
  let k' = max 0 k
      (front, back) = splitAt k' qs
  in front ++ [q] ++ back

--------------------------------------------------------------------------------
-- Teaching (lessons)
--
-- Before a lesson batch is quizzed, each item is shown on a card the person
-- pages through: what it is made of, what it means, how it is read, and
-- examples. Nothing is typed, so the keys are plain ones.
--------------------------------------------------------------------------------

data Section = Composition | Meaning | Reading | Examples
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The sections an item's card has. A radical has only a meaning; the
-- rest show what they have something to show for.
sections :: Api.Subject -> [Section]
sections s = case Api.subjType s of
  Api.Radical -> [Meaning]
  ty ->
       [ Composition | not (null (Api.subjComponentIds s)) ]
    ++ [ Meaning ]
    ++ [ Reading | not (null (acceptedReadings s)) ]
    ++ [ Examples | hasExamples ty ]
  where
    hasExamples Api.Kanji = not (null (Api.subjAmalgamationIds s))
    hasExamples _         = not (null (Api.subjContextSentences s))

data Teach = Teach
  { tItems   :: [Api.Subject]  -- ^ in the order they are taught
  , tItem    :: Int
  , tSection :: Int            -- ^ index into the current item's 'sections'
  } deriving (Show, Eq)

newTeach :: [Api.Subject] -> Maybe Teach
newTeach []    = Nothing
newTeach items = Just (Teach items 0 0)

teachSubject :: Teach -> Api.Subject
teachSubject t = tItems t !! tItem t

teachSection :: Teach -> Section
teachSection t = case drop (tSection t) (sections (teachSubject t)) of
  (sec : _) -> sec
  []        -> Meaning

-- | On to the next section, or the next item's first. 'Nothing' past the
-- last section of the last item: teaching is over and the quiz begins.
teachForward :: Teach -> Maybe Teach
teachForward t
  | tSection t + 1 < length (sections (teachSubject t)) = Just t { tSection = tSection t + 1 }
  | tItem t + 1 < length (tItems t)                      = Just t { tItem = tItem t + 1, tSection = 0 }
  | otherwise                                            = Nothing

-- | Back to the previous section, or the previous item's last. Stays put on
-- the very first.
teachBack :: Teach -> Teach
teachBack t
  | tSection t > 0 = t { tSection = tSection t - 1 }
  | tItem t > 0    = let i = tItem t - 1
                     in t { tItem = i, tSection = length (sections (tItems t !! i)) - 1 }
  | otherwise      = t

-- | Straight to the start of the next item ('Nothing' after the last), or
-- back to the start of this one, or the one before if already there.
teachNextItem :: Teach -> Maybe Teach
teachNextItem t
  | tItem t + 1 < length (tItems t) = Just t { tItem = tItem t + 1, tSection = 0 }
  | otherwise                       = Nothing

teachPrevItem :: Teach -> Teach
teachPrevItem t
  | tSection t > 0 = t { tSection = 0 }
  | tItem t > 0    = t { tItem = tItem t - 1, tSection = 0 }
  | otherwise      = t

--------------------------------------------------------------------------------
-- Submitting
--------------------------------------------------------------------------------

data Submission = Submission
  { subAssignmentId :: Api.AssignmentId
  , subWrongMeaning :: Int
  , subWrongReading :: Int
  } deriving (Show, Eq)

data SubmitResult = SubmitResult
  { srMessage :: String
  , srHasMore :: Bool
  , srDetails :: [(Api.AssignmentId, String)]
    -- ^ One line per submission for the Done screen, keyed so a review that
    -- only gets through later can replace its "not sent yet" line.
  , srPending :: Int
    -- ^ Reviews handed over but not confirmed by WaniKani when this result
    -- was put together. They are saved and being retried; once they are
    -- through, the TUI asks for the result again.
  } deriving (Show, Eq)

-- | Something that happened in a submission running in the background,
-- reported as it happens so the TUI can show progress rather than a static
-- "Submitting…" for what can be over a minute: past
-- 'Api.requestBudgetPerMinute' reviews, the rest wait out WaniKani's rate
-- limit window.
data SubmitStep
  = ReviewPosted          -- ^ one review's POST finished, successfully or not
  | RateLimited UTCTime   -- ^ requests are being held back until this time
  deriving (Show, Eq)

data SubmitProgress = SubmitProgress
  { spDone     :: Int
  , spTotal    :: Int
  , spResumeAt :: Maybe UTCTime
    -- ^ The latest time the rate limiter has said it is holding requests
    -- until. Left in place after it passes and simply not shown then, so a
    -- review that was already in flight finishing during the wait can't
    -- hide the countdown.
  } deriving (Show, Eq)

-- | Where the batch stands once its quiz is over. One value, where there
-- used to be a mode, a banner whose presence meant "submitted", a progress
-- field, a result list and three flags to keep in step with each other.
data SubmitPhase
  = NotSubmitted
  | Confirming
    -- ^ Asked "submit N reviews?" and waiting for the answer.
  | InFlight SubmitProgress (Maybe SubmitResult)
    -- ^ A submission is running. The result it replaces, if this is a second
    -- go, stays on screen until the new one arrives.
  | Settled SubmitResult
  | Failed Text
    -- ^ The submission itself fell over. The reviews are no worse for it:
    -- they were in the outbox before anything else happened.
  deriving (Show, Eq)

-- | Session-wide settings, grouped into one record so
-- a new setting doesn't grow the function's positional-argument list
-- further and similarly-typed values can't be swapped by position at a call
-- site.
data StudyConfig = StudyConfig
  { scRequeueAfter  :: Int
  , scAudioPlayer   :: Maybe String
  , scTtsCommand    :: Maybe String
    -- ^ Reads example sentences aloud ("Speech"); 'Nothing' = not wanted.
  , scAudioAutoplay :: Bool
  , scKind          :: SessionKind
  } deriving (Show, Eq)

-- | What a session is for, which decides what its answers lead to.
data SessionKind
  = Reviews Delivery
    -- ^ Reviews that WaniKani asked for; each one is reported back.
  | LeechPractice
    -- ^ Extra practice on tracked leeches. Nothing goes to WaniKani; the
    -- round is only recorded locally.
  | Lessons
    -- ^ New items: each is taught on a card, then the batch is quizzed, and
    -- an item is started on WaniKani as soon as it has been answered right.
    -- Misses cost nothing and are not tracked.
  deriving (Show, Eq)

-- | When a review session's results are handed over for sending.
data Delivery
  = AtEnd        -- ^ all at once, when the batch is submitted
  | AsCompleted  -- ^ each as its item is completed (@submit_as_you_go@)
  deriving (Show, Eq)

isPractice :: SessionKind -> Bool
isPractice = (== LeechPractice)

-- | Whether each item is handed over the moment it is complete. Always for
-- lessons: there is nothing to confirm, and an item that was learned should
-- be started even if the rest of the batch is abandoned.
deliversAsCompleted :: SessionKind -> Bool
deliversAsCompleted k = k == Reviews AsCompleted || k == Lessons

isLessons :: SessionKind -> Bool
isLessons = (== Lessons)

-- | The line above the Done screen's per-item results: what became of the
-- batch, in this kind of session's words.
detailsHeading :: SessionKind -> String
detailsHeading k = case k of
  LeechPractice -> "--- practice recorded ---"
  Lessons       -> "--- started on WaniKani ---"
  Reviews _     -> "--- submitted ---"

-- | The TUI's connection to the background review delivery ('SubmitWorker'),
-- as plain functions so the TUI does not need to know there is a worker.
data SyncHooks = SyncHooks
  { shEnqueue  :: Submission -> IO ()
    -- ^ An item was just completed (@submit_as_you_go@ only).
  , shRetryNow :: IO ()
    -- ^ The user asked for unsent reviews to be tried again now.
  , shPoll     :: IO (SW.Snapshot, M.Map Api.AssignmentId String)
    -- ^ How delivery stands right now, and the Done-screen line of each of
    -- this batch's reviews that WaniKani has confirmed. Asked once a second
    -- and after anything the TUI itself hands over.
  }

-- | For a session nothing is delivered from (leech practice).
noSync :: SyncHooks
noSync = SyncHooks (const (pure ())) (pure ()) (pure (SW.emptySnapshot, M.empty))

-- | Everything a session does to the outside world, as one record of
-- actions. What the session is /about/ is 'SessionData'; this is what it
-- can /do/.
data SessionIO = SessionIO
  { sioSync           :: SyncHooks
  , sioRefreshSummary :: IO (UTCTime, Api.Summary)
    -- ^ Fetch the review schedule afresh, for its overlay.
  , sioSubmitBatch    :: (SubmitStep -> IO ()) -> [Submission] -> IO SubmitResult
    -- ^ Submit the batch: given somewhere to report progress and the
    -- reviews, come back with what to show on the Done screen.
  , sioAddSynonym     :: Api.SubjectId -> Maybe Api.StudyMaterialId -> [Text] -> IO Api.StudyMaterial
    -- ^ Store a subject's /complete/ new list of meaning synonyms.
  }

-- | What a session is about.
data SessionData = SessionData
  { sdUser        :: Api.User
  , sdTZ          :: TimeZone
  , sdSubjects    :: [Api.Subject]
    -- ^ The items to be asked.
  , sdAllSubjects :: M.Map Api.SubjectId Api.Subject
    -- ^ Those and everything shown around them: components, the vocabulary
    -- a kanji appears in, look-alikes.
  , sdSubjToAsg   :: M.Map Api.SubjectId Api.Assignment
  , sdPriorWrong  :: M.Map Api.SubjectId (Int, Int)
    -- ^ Wrong counts from earlier sessions, for "missed before".
  }

-- | How the person left a session.
data SessionExit
  = Back       -- ^ Esc: back to wherever the session was opened from
  | NextBatch  -- ^ Ctrl-n: straight on to the next batch
  | QuitApp    -- ^ Ctrl-q: out of the program altogether
  deriving (Show, Eq)

-- | What a session leaves behind to be recorded. How it was left is not
-- part of this: whoever runs the session reads that from 'stLeave'.
newtype SessionOutcome = SessionOutcome
  { soWrongCounts :: Maybe [(Api.SubjectId, Int, Int)]
    -- ^ See 'recordableWrongCounts'.
  } deriving (Show, Eq)

--------------------------------------------------------------------------------
-- TUI state
--------------------------------------------------------------------------------

data Name = QueueList | InfoViewport | UserViewport | ReviewViewport | DoneViewport | MainViewport
  | ScreenViewport  -- ^ the scrolling body of an application screen (Home, Forecast, …)
  deriving (Ord, Eq, Show)

data Overlay
  = NoOverlay
  | AllInfo
  | UserInfo
  | ReviewSchedule
  | LeaveConfirm
    -- ^ "Leave?", asked where leaving would drop something ('requestLeave').
  deriving (Show, Eq)

-- | Custom Brick event injected from background threads.
data AppEvent
  = SubmitDone  (Either SomeException SubmitResult)
  | SynonymDone (Either SomeException Api.StudyMaterial)
  | Tick UTCTime                 -- ^ one-second clock tick for the session timer
  | SpeechDone (Either SomeException ())  -- ^ a sentence was read aloud, or could not be
  | ScheduleDone (Either SomeException (UTCTime, Api.Summary))
    -- ^ the review schedule asked for with Ctrl-v, or why there is none
  | SubmitStepped SubmitStep     -- ^ progress of the submission in flight

data AppState = AppState
  { stTeach         :: Maybe Teach
    -- ^ A lesson batch's cards, while they are being shown; 'Nothing' once
    -- the quiz has begun, and always for reviews.
  , stQuiz          :: Quiz
  , stKind          :: SessionKind
  , stSubmit        :: SubmitPhase
  , stSubjToAsg     :: M.Map Api.SubjectId Api.Assignment
  , stAllSubjects   :: M.Map Api.SubjectId Api.Subject -- full subject map incl. components
  , stPriorWrong    :: M.Map Api.SubjectId (Int, Int)  -- cross-session wrong counts, read-only this session
  , stError         :: Maybe Text                      -- transient error message (network etc.)
  , stNotice        :: Maybe Text                      -- transient positive notice (e.g. "synonym added")
  , stLeave         :: Maybe SessionExit
    -- ^ Set when the person leaves; whoever runs the session takes it from
    -- there. A session never ends the program itself.
  , stAudioPlayer   :: Maybe String                    -- command to play audio (e.g. "mpv --really-quiet")
  , stTtsCommand    :: Maybe String                    -- command to read sentences aloud, if any
  , stAudioAutoplay :: Bool                            -- auto-play reading audio on first appearance (config)
  , stAutoplayed    :: S.Set Api.SubjectId             -- subjects already auto-played this session
  , stOverlay       :: Overlay                         -- active info overlay
  , stUser          :: Api.User
  , stTZ            :: TimeZone
  , stSchedule      :: Loadable (UTCTime, Api.Summary)
    -- ^ The review schedule and when it was fetched. Fetched when its
    -- overlay is opened, not before, and in the background: the overlay
    -- says that it is waiting, and why if nothing came.
  , stSessionStart  :: UTCTime                         -- when this study session began
  , stClock         :: UTCTime                         -- wall clock, advanced by 'Tick'
  , stSessionEnd    :: Maybe UTCTime
    -- ^ Set when the last item leaves the queue, which stops the timer: the
    -- figure the user is meant to read is how long the reviews took, not how
    -- long the Done screen has been open.
  , stLastSample    :: UTCTime                         -- last instant charged to an item
  , stSubjTime      :: M.Map Api.SubjectId NominalDiffTime
    -- ^ Wall time charged to each subject: every stretch between two key
    -- events goes to whichever item was on screen, so a subject's total
    -- covers both its questions, any wrong-answer screens and overlays, and
    -- each requeued retry.
  , stEnqueued      :: S.Set Api.SubjectId
    -- ^ Subjects whose review has been handed over for delivery. From then
    -- on it is as good as recorded -- it is on disk and will be sent, this
    -- run or the next -- whatever happens to the rest of the session.
  , stSync          :: SW.Snapshot                     -- latest state of the background delivery
  , stSyncLines     :: M.Map Api.AssignmentId String
    -- ^ Done-screen lines of reviews WaniKani has confirmed. Kept apart from
    -- the submit result's own lines because a review can get through after
    -- the result that lists it as still waiting.
  }

-- | The state a session starts in. Pure, so that the tests start from the
-- very state the program does rather than from a copy of it kept by hand.
initSession :: StudyConfig -> SessionData -> UTCTime -> [Q] -> AppState
initSession cfg sd start queue = AppState
  { stTeach         = if scKind cfg == Lessons then newTeach (sdSubjects sd) else Nothing
  , stQuiz          = newQuiz (scRequeueAfter cfg) (sdSubjects sd) queue
  , stKind          = scKind cfg
  , stSubmit        = NotSubmitted
  , stSubjToAsg     = sdSubjToAsg sd
  , stAllSubjects   = sdAllSubjects sd
  , stPriorWrong    = sdPriorWrong sd
  , stError         = Nothing
  , stNotice        = Nothing
  , stLeave         = Nothing
  , stAudioPlayer   = scAudioPlayer cfg
  , stTtsCommand    = scTtsCommand cfg
  , stAudioAutoplay = scAudioAutoplay cfg
  , stAutoplayed    = S.empty
  , stOverlay       = NoOverlay
  , stUser          = sdUser sd
  , stTZ            = sdTZ sd
  , stSchedule      = NotLoaded
  , stSessionStart  = start
  , stClock         = start
  , stSessionEnd    = Nothing
  , stLastSample    = start
  , stSubjTime      = M.empty
  , stEnqueued      = S.empty
  , stSync          = SW.emptySnapshot
  , stSyncLines     = M.empty
  }

-- | What reading aloud can do on the screen as it is: the Examples section of
-- a lesson card, or the all-info overlay (Ctrl-a) during a quiz.
data ReadAloud
  = NoReadAloud          -- ^ no @tts_command@, or nothing on screen to read
  | NeedsPlayer          -- ^ a command, but no @audio_player@ to hear it with
  | CanRead [Text]       -- ^ these sentences, by number from 1
  deriving (Show, Eq)

readAloud :: AppState -> ReadAloud
readAloud st = case (stTtsCommand st, sentencesOnScreen st) of
  (Just _, sentences@(_ : _)) ->
    if isJust (stAudioPlayer st) then CanRead (take 9 sentences) else NeedsPlayer
  _ -> NoReadAloud

-- | The example sentences shown right now, if any.
sentencesOnScreen :: AppState -> [Text]
sentencesOnScreen st = map fst $ case (stOverlay st, stTeach st) of
  -- The overlay is about the question it shows ('infoQuestion').
  (AllInfo, _) -> maybe [] (Api.subjContextSentences . qSubject) (infoQuestion st)
  (NoOverlay, Just t)
    | teachSection t == Examples -> Api.subjContextSentences (teachSubject t)
  _ -> []

-- | The sentence a number key asks for, if there is one to read.
sentenceToRead :: Int -> AppState -> Maybe Text
sentenceToRead n st = case readAloud st of
  CanRead sentences | n >= 1, n <= length sentences -> Just (sentences !! (n - 1))
  _ -> Nothing

-- | Done with the cards: on to the quiz.
finishTeaching :: AppState -> AppState
finishTeaching st = st { stTeach = Nothing }

-- | The item the person is looking at: the card being taught, or the
-- question being asked. Time is charged to it, and its audio is what plays.
onScreenSubject :: AppState -> Maybe Api.Subject
onScreenSubject st = case stTeach st of
  Just t  -> Just (teachSubject t)
  Nothing -> qSubject <$> currentQuestion st

sessionOutcome :: AppState -> SessionOutcome
sessionOutcome = SessionOutcome . recordableWrongCounts

--------------------------------------------------------------------------------
-- Session logic
--------------------------------------------------------------------------------

onQuiz :: (Quiz -> Quiz) -> AppState -> AppState
onQuiz f st = st { stQuiz = f (stQuiz st) }

currentQuestion :: AppState -> Maybe Q
currentQuestion = quizCurrent . stQuiz

infoQuestion :: AppState -> Maybe Q
infoQuestion = quizInfoQuestion . stQuiz

-- | The result on screen: the settled one, or the one a resubmission in
-- flight is about to replace.
submitResult :: AppState -> Maybe SubmitResult
submitResult st = case stSubmit st of
  Settled r           -> Just r
  InFlight _ previous -> previous
  _                   -> Nothing

-- | A submission has run to its end, successfully or not. Even a wholesale
-- failure counts: the answers are in the outbox and will be sent, so their
-- misses belong in the leech history either way.
wasSubmitted :: AppState -> Bool
wasSubmitted st = case stSubmit st of
  Settled _           -> True
  Failed _            -> True
  InFlight _ (Just _) -> True
  _                   -> False

-- | Whether the submit result says another batch is waiting.
hasNextBatch :: AppState -> Bool
hasNextBatch st = case stSubmit st of
  Settled r -> srHasMore r
  _         -> False

-- | The line under the Done screen's figures: the progress of a submission
-- in flight, or what the last one reported.
submitBanner :: AppState -> Maybe Text
submitBanner st = case stSubmit st of
  InFlight p _ -> Just (submitProgressText (stClock st) p)
  Settled r    -> Just (T.pack (srMessage r))
  _            -> Nothing

-- | Start a submission: every review of the batch, and the state that shows
-- it going out.
beginSubmit :: AppState -> (AppState, [Submission])
beginSubmit st =
  ( st { stSubmit = InFlight (startSubmitProgress (length subs)) (submitResult st)
       , stError  = Nothing
       -- From here every review of the batch is handed over, so quitting
       -- while they are still going out leaves none of them unaccounted
       -- for.
       , stEnqueued = if isPractice (stKind st)
                        then stEnqueued st
                        else S.fromList (M.keys (qzProgress (stQuiz st)))
       }
  , subs )
  where subs = mkSubmissions st

applySubmitDone :: Either Text SubmitResult -> AppState -> AppState
applySubmitDone outcome st = case outcome of
  Right r  -> st { stSubmit = Settled r, stError = Nothing }
  Left err -> st { stSubmit = Failed ("submit failed: " <> err) }

applySubmitProgress :: SubmitStep -> AppState -> AppState
applySubmitProgress step st = case stSubmit st of
  InFlight p previous -> st { stSubmit = InFlight (applySubmitStep step p) previous }
  _                   -> st

-- | The result on screen was put together while reviews were still waiting
-- to get through, and they have got through since. Asking again now gives a
-- result that reports every review and says whether there is a next batch.
shouldResubmit :: AppState -> Bool
shouldResubmit st = case stSubmit st of
  Settled r -> srPending r > 0 && SW.snQueued (stSync st) == 0
  _         -> False

-- | @submit_as_you_go@: the last item is in, so submit the batch without
-- waiting to be asked -- there is nothing left to confirm, since the reviews
-- are already on their way. Once only: a submission that fell over waits
-- for Ctrl-s.
shouldAutoSubmit :: AppState -> Bool
shouldAutoSubmit st =
  deliversAsCompleted (stKind st) && quizDone (stQuiz st) && stSubmit st == NotSubmitted

-- | What Ctrl-s means on the Done screen.
data DoneAction
  = AskConfirm     -- ^ ask "submit N reviews?" first
  | SubmitNow      -- ^ nothing to confirm; the reviews went out as answered
  | RetryDelivery  -- ^ submitted already: try the unsent ones again now
  deriving (Show, Eq)

doneCtrlS :: AppState -> DoneAction
doneCtrlS st = case stSubmit st of
  Settled _ -> RetryDelivery
  _ | deliversAsCompleted (stKind st) -> SubmitNow
    | otherwise                       -> AskConfirm

-- | Take in the result of adding a synonym on WaniKani.
--
-- If the person is still waiting on it, the question it was added for now
-- counts as answered, as an override. If they did not wait (Esc) and have
-- moved on, the synonym is still recorded so the rest of the session accepts
-- it, but nothing on screen is resolved by an answer to an earlier question.
applySynonymDone :: Either Text Api.StudyMaterial -> AppState -> AppState
applySynonymDone (Right sm) st =
  resolved { stNotice = Just "✓ synonym added", stError = Nothing }
  where
    st' = applyAddedSynonyms (Api.smSubjectId sm) (Api.smMeaningSynonyms sm) (Just (Api.smId sm)) st
    resolved = case (qzPhase (stQuiz st'), currentQuestion st') of
      (SynonymSubmitting _, Just q)
        | Api.subjId (qSubject q) == Api.smSubjectId sm -> onQuiz (resolve Overridden q) st'
      (SynonymSubmitting _, Nothing) -> onQuiz (\qz -> qz { qzPhase = Asking }) st'
      _ -> st'
applySynonymDone (Left err) st =
  st { stQuiz  = case qzPhase (stQuiz st) of
         SynonymSubmitting (inp, acc) -> (stQuiz st) { qzPhase = WrongAnswer inp acc }
         _                            -> stQuiz st
     , stError = Just ("synonym add failed: " <> err)
     }

-- | Ctrl-v: the schedule overlay opens at once and says it is fetching.
-- The second value is whether a fetch has to be started -- not when one is
-- already under way (the overlay was closed and opened again meanwhile).
openSchedule :: AppState -> (AppState, Bool)
openSchedule st
  | isLoading (stSchedule st) = (st { stOverlay = ReviewSchedule }, False)
  | otherwise = (st { stOverlay = ReviewSchedule, stSchedule = Loading "" }, True)

-- | The schedule arrived, or did not. It is kept either way and shown by
-- the overlay if that is still open; a closed overlay stays closed.
applyScheduleDone :: Either Text (UTCTime, Api.Summary) -> AppState -> AppState
applyScheduleDone result st = st { stSchedule = either LoadFailed Loaded result }

-- | The scrollable viewport belonging to an overlay, if it has one.
-- 'NoOverlay' has none -- expressed as 'Nothing' rather than as an
-- unreachable 'error', so a future caller that forgets the guard scrolls
-- nothing instead of taking down the whole TUI.
overlayViewport :: Overlay -> Maybe Name
overlayViewport o =
  case o of
    AllInfo        -> Just InfoViewport
    UserInfo       -> Just UserViewport
    ReviewSchedule -> Just ReviewViewport
    LeaveConfirm   -> Nothing
    NoOverlay      -> Nothing

--------------------------------------------------------------------------------
-- Leaving
--------------------------------------------------------------------------------

-- | Whether leaving the session now would drop something: the quiz, or the
-- lesson cards before it, is not through; or it is, and its batch still
-- waits to be submitted or recorded. Once a submission has been started
-- there is nothing left to lose -- every review is in the outbox before it
-- is sent -- and a session that hands its items over as they are completed
-- has handed over all of them by the time its quiz is done.
leavingLoses :: AppState -> Bool
leavingLoses st
  | not (quizDone (stQuiz st))       = True
  | deliversAsCompleted (stKind st)  = False
  | otherwise                        = stSubmit st `elem` [NotSubmitted, Confirming]

-- | Esc, or @q@ on a lesson card, where it means leaving the session. Where
-- that would drop something it only asks ('LeaveConfirm') and the answer
-- decides ('answerLeave'); where nothing is lost the session is left at
-- once. Leaving used to be a single Esc everywhere, a key that is also the
-- way out of every overlay and of the wrong-answer screen.
requestLeave :: AppState -> AppState
requestLeave st
  | leavingLoses st = st { stOverlay = LeaveConfirm }
  | otherwise       = st { stLeave = Just Back }

-- | The answer to "Leave?". Yes leaves; no puts the session back as it was,
-- typed input and all.
answerLeave :: Bool -> AppState -> AppState
answerLeave yes st = st
  { stOverlay = NoOverlay
  , stLeave   = if yes then Just Back else stLeave st
  }

-- | What leaving now would cost, in the words of this kind of session.
-- Shown with the question.
leaveWarning :: AppState -> Text
leaveWarning st = case stKind st of
  LeechPractice ->
    "Nothing of this practice round has been recorded. Leaving now drops it, \
    \and the same items come up again in the next round."
  Lessons
    | isJust (stTeach st) ->
        "No lesson has been started yet. The same items will be offered again."
    | finished == 0 ->
        "No lesson of this batch is finished yet. " <> allOf "stays" "stay" <> " in your lessons."
    | otherwise ->
        done "lesson" <> " finished and handed over to WaniKani. "
        <> theRest "stays" "stay" <> " in your lessons."
  Reviews AsCompleted
    | finished == 0 ->
        "No item of this batch is finished yet. " <> allOf "stays" "stay"
        <> " due, and what you have answered so far is not kept."
    | otherwise ->
        done "item" <> " finished and handed over to WaniKani. " <> theRest "stays" "stay"
        <> " due, and what you have answered on " <> (if rest == 1 then "it" else "them")
        <> " so far is not kept."
  Reviews AtEnd
    | quizDone (stQuiz st) ->
        "This batch has not been submitted yet (Ctrl-s does that). Leaving now drops its \
        \answers, and " <> T.toLower (allOf "stays" "stay") <> " due."
    | otherwise ->
        "Nothing of this batch has been sent to WaniKani: with submit_as_you_go off, a batch \
        \goes out when it is finished. " <> allOf "stays" "stay"
        <> " due, and the answers given so far are not kept."
  where
    items    = M.elems (qzProgress (stQuiz st))
    total    = length items
    finished = length (filter itemComplete items)
    rest     = total - finished
    num      = T.pack . show
    -- "3 of 30 items are", "1 of 30 items is"
    done what = num finished <> " of " <> num total <> " " <> what <> (if total == 1 then "" else "s")
                <> (if finished == 1 then " is" else " are")
    -- "The other 27 stay", "The other one stays"
    theRest one many
      | rest == 1 = "The other one " <> one
      | otherwise = "The other " <> num rest <> " " <> many
    -- "All 30 stay", "Both stay", "It stays"
    allOf one many
      | total == 1 = "It " <> one
      | total == 2 = "Both " <> many
      | otherwise  = "All " <> num total <> " " <> many

--------------------------------------------------------------------------------
-- Progress / submissions
--------------------------------------------------------------------------------

markOk :: Api.Subject -> QKind -> M.Map Api.SubjectId Progress -> M.Map Api.SubjectId Progress
markOk subj kind mp =
  let sid = Api.subjId subj
  in M.adjust upd sid mp
  where
    upd p =
      case kind of
        QMeaning -> p { pMeaningOk = True }
        QReading -> p { pReadingOk = True }

incWrong :: Api.Subject -> QKind -> M.Map Api.SubjectId Progress -> M.Map Api.SubjectId Progress
incWrong subj kind mp =
  let sid = Api.subjId subj
  in M.adjust upd sid mp
  where
    upd p =
      case kind of
        QMeaning -> p { pMeaningWrong = pMeaningWrong p + 1 }
        QReading -> p { pReadingWrong = pReadingWrong p + 1 }

mkSubmissions :: AppState -> [Submission]
mkSubmissions st =
  [ Submission
      { subAssignmentId = asgId
      , subWrongMeaning = pMeaningWrong p
      , subWrongReading = pReadingWrong p
      }
  | (sid, p) <- M.toList (qzProgress (stQuiz st))
  , Just asg <- [M.lookup sid (stSubjToAsg st)]
  , let asgId = Api.asId asg
  ]

-- | Both of an item's questions (or its only one) have been answered
-- correctly. Nothing about it can change after this: an override or an added
-- synonym happens on the wrong-answer screen, before the item is complete.
itemComplete :: Progress -> Bool
itemComplete p = pMeaningOk p && (not (pReadingNeeded p) || pReadingOk p)

-- | The reviews that are ready to go and have not been handed over yet.
completedUnsent :: AppState -> [(Api.SubjectId, Submission)]
completedUnsent st =
  [ (sid, Submission (Api.asId asg) (pMeaningWrong p) (pReadingWrong p))
  | (sid, p) <- M.toList (qzProgress (stQuiz st))
  , itemComplete p
  , not (sid `S.member` stEnqueued st)
  , Just asg <- [M.lookup sid (stSubjToAsg st)]
  ]

-- | The per-review lines of the Done screen: the submit result's, each
-- replaced by WaniKani's confirmation once there is one.
shownDetails :: AppState -> [String]
shownDetails st =
  [ M.findWithDefault line aid (stSyncLines st)
  | (aid, line) <- maybe [] srDetails (submitResult st) ]

-- | Whether an item was missed at least once this session, on either of its
-- questions. An overridden answer is not a miss (that is what the override
-- means), so an overridden item still counts as clean -- which is also what
-- gets submitted to WaniKani for it.
missedItem :: Progress -> Bool
missedItem p = pMeaningWrong p > 0 || pReadingWrong p > 0

-- | This session's wrong-answer counts, one entry per subject that was
-- missed at least once (clean subjects are omitted).
sessionWrongCounts :: AppState -> [(Api.SubjectId, Int, Int)]
sessionWrongCounts st =
  [ (sid, pMeaningWrong p, pReadingWrong p)
  | (sid, p) <- M.toList (qzProgress (stQuiz st))
  , missedItem p
  ]

-- | The wrong-answer counts that may be written to the cross-session leech
-- history, or 'Nothing' if this session must not touch the history at all.
--
-- 'Nothing' means the session was abandoned before submitting: the reviews
-- were never recorded (on WaniKani, or as a completed practice round), so
-- the very same items come back next run. Persisting their misses anyway
-- counted one mistake once per abandoned attempt; worse, for a practice
-- session -- where 'History.applyPracticeSession' is driven by the whole
-- batch -- an empty count list would have retired every practised subject.
--
-- @Just cs@ means the session completed; @cs@ may still be empty (finished
-- with nothing missed), which is distinct from abandonment and must be
-- recorded as such (e.g. so a clean practice round graduates its subjects).
recordableWrongCounts :: AppState -> Maybe [(Api.SubjectId, Int, Int)]
recordableWrongCounts st
  -- A lesson quiz's misses are part of learning the item, not a sign that
  -- it will not stick; they do not go into the leech history.
  | isLessons (stKind st)    = Nothing
  | wasSubmitted st          = Just (sessionWrongCounts st)
  -- Abandoned part-way, but some reviews had already been handed over: those
  -- will be recorded, so those items do not come back, and their misses
  -- would otherwise be counted nowhere.
  | not (S.null handedOver)  = Just [ c | c@(sid, _, _) <- sessionWrongCounts st
                                        , sid `S.member` handedOver ]
  | otherwise                = Nothing
  where handedOver = stEnqueued st

--------------------------------------------------------------------------------
-- Setup helpers
--------------------------------------------------------------------------------

mkQuestions :: Api.Subject -> [Q]
mkQuestions s =
  let rs = acceptedReadings s
  in Q s QMeaning
     : [ Q s QReading
       | Api.subjType s /= Api.Radical
       , not (null rs)
       ]

-- | Rearrange so meaning/reading questions for the same subject never land
-- adjacent to each other (a flat shuffle can place them back-to-back by
-- chance, which defeats the within-session spacing effect).
spaceOutSameSubject :: [Q] -> [Q]
spaceOutSameSubject = go
  where
    go (x : y : rest)
      | sameSubject x y =
          case break (not . sameSubject x) rest of
            (same, z : zs) -> x : z : go (y : same ++ zs)
            (_,    [])     -> x : y : rest
      | otherwise = x : go (y : rest)
    go xs = xs

    sameSubject a b = Api.subjId (qSubject a) == Api.subjId (qSubject b)

initProgress :: Api.Subject -> Progress
initProgress s =
  let needsReading =
        Api.subjType s /= Api.Radical
        && not (null (acceptedReadings s))
  in Progress False needsReading False 0 0

acceptedReadings :: Api.Subject -> [Text]
acceptedReadings s =
  filter (not . T.null . T.strip) (Api.subjReadings s)

--------------------------------------------------------------------------------
-- Synonyms
--------------------------------------------------------------------------------

-- | WaniKani's caps on meaning synonyms. Enforced client-side so the common
-- mistakes are caught before any network call; WaniKani's own 422 (now
-- decoded by 'Util.shortErr') remains the backstop if these ever drift.
maxSynonyms :: Int
maxSynonyms = 8

maxSynonymLength :: Int
maxSynonymLength = 64

-- | Validate a candidate meaning synonym against a subject's existing
-- synonyms and its already-accepted answers, returning either a reason to
-- reject it or the /complete/ new synonym list to send to WaniKani (which
-- replaces the array wholesale, so the existing entries are carried along).
--
--   * @existing@ -- the subject's current 'Api.subjUserSynonyms'.
--   * @accepted@ -- everything already treated as correct (primary meanings,
--     whitelist, existing synonyms); adding one of these is a no-op.
mergeSynonym :: [Text] -> [Text] -> Text -> Either Text [Text]
mergeSynonym existing accepted candidate
  | T.null s                          = Left "Enter a synonym."
  | T.length s > maxSynonymLength      = Left ("Too long (max " <> T.pack (show maxSynonymLength) <> " characters).")
  | normMeaning s `elem` acceptedNorm  = Left "Already accepted for this item."
  | length existing >= maxSynonyms     = Left ("WaniKani allows at most " <> T.pack (show maxSynonyms) <> " synonyms.")
  | otherwise                          = Right (existing ++ [s])
  where
    s           = T.strip candidate
    acceptedNorm = map normMeaning (existing ++ accepted)

-- | Record synonyms WaniKani has just accepted for a subject, so the rest of
-- this session treats them as correct: overwrite that subject's
-- 'Api.subjUserSynonyms' (and 'Api.subjStudyMaterialId', which a freshly
-- created record now carries) everywhere it appears -- the full-subject map
-- and every copy sitting in the queue.
applyAddedSynonyms :: Api.SubjectId -> [Text] -> Maybe Api.StudyMaterialId -> AppState -> AppState
applyAddedSynonyms sid synonyms mSmId st =
  st { stAllSubjects = M.adjust patch sid (stAllSubjects st)
     , stQuiz        = (stQuiz st) { qzQueue = map patchQ (qzQueue (stQuiz st)) }
     }
  where
    patchQ q = q { qSubject = patch (qSubject q) }
    patch s
      | Api.subjId s == sid =
          s { Api.subjUserSynonyms = synonyms
            , Api.subjStudyMaterialId = mSmId
            }
      | otherwise = s

--------------------------------------------------------------------------------
-- Answer checking / display
--------------------------------------------------------------------------------

-- | Every answer that counts as a correct meaning, matching what WaniKani
-- itself accepts in a review: its primary meanings, its whitelisted
-- auxiliary meanings, and the user's own synonyms -- minus anything
-- WaniKani explicitly blacklists.
--
-- Checking against 'Api.subjMeanings' alone (as this used to) makes minaosou
-- stricter than WaniKani: roughly a third of subjects carry a whitelisted
-- alternative, so a legitimate answer was marked wrong, requeued, recorded
-- as a leech, /and/ submitted back to WaniKani as incorrect -- actively
-- lowering the SRS stage for an answer WaniKani would have accepted.
acceptedMeanings :: Api.Subject -> [Text]
acceptedMeanings subj =
  [ m
  | m <- Api.subjMeanings subj
      ++ Api.subjAuxWhitelist subj
      ++ Api.subjUserSynonyms subj
  , normMeaning m `notElem` blacklisted
  ]
  where blacklisted = map normMeaning (Api.subjAuxBlacklist subj)

checkAnswer :: Q -> Text -> (Bool, [String])
checkAnswer (Q subj kind) ans =
  case kind of
    QMeaning ->
      let acceptedNorm = map normMeaning (acceptedMeanings subj)
      in ( normMeaning ans `elem` acceptedNorm
         -- Show only the canonical meanings: the alternatives are accepted
         -- silently, but WaniKani teaches these.
         , map T.unpack (Api.subjMeanings subj)
         )
    QReading ->
      let rs = acceptedReadings subj
          acceptedNorm = map normReading rs
      in ( normReading ans `elem` acceptedNorm
         , map T.unpack rs
         )

displayItem :: Api.Subject -> String
displayItem s = displayCore s <> displayTag s

-- | Just the character(s) (or meaning fallback), with no type tag.
displayCore :: Api.Subject -> String
displayCore s =
  case Api.subjChars s of
    Just c | let cs = T.strip c, not (T.null cs) -> T.unpack cs
    _ ->
      let m = case Api.subjMeanings s of
                (x:_) -> T.unpack x
                []    -> "?"
      in m <> " (#" <> show (Api.subjId s) <> ")"

-- | The trailing " (Kanji)" / " (Radical)" / " (Vocab)" annotation.
displayTag :: Api.Subject -> String
displayTag s =
  case Api.subjType s of
    Api.Kanji          -> " (Kanji)"
    Api.Radical        -> " (Radical)"
    Api.Vocabulary     -> " (Vocab)"
    Api.KanaVocabulary -> " (Vocab)"

kindLabel :: QKind -> String
kindLabel QMeaning = "meaning"
kindLabel QReading = "reading"

displayInput :: QKind -> Text -> Text
displayInput QReading t = Romaji.romajiToHiraganaLive t
displayInput QMeaning t = t

hasAudio :: Q -> AppState -> Bool
hasAudio q st =
  not (null (Api.subjAudioUrls (qSubject q))) && isJust (stAudioPlayer st)

-- | Whether a question's audio should be auto-played on first appearance:
-- reading questions on vocab, with audio configured, not already played
-- this session, and the feature enabled.
shouldAutoplay :: AppState -> Q -> Bool
shouldAutoplay st q =
  stAudioAutoplay st
  && qKind q == QReading
  && Api.subjType (qSubject q) `elem` [Api.Vocabulary, Api.KanaVocabulary]
  && hasAudio q st
  && not (S.member (Api.subjId (qSubject q)) (stAutoplayed st))

markAutoplayed :: Q -> AppState -> AppState
markAutoplayed q st =
  st { stAutoplayed = S.insert (Api.subjId (qSubject q)) (stAutoplayed st) }

-- | "Missed before" label for the all-info overlay, from cross-session
-- wrong counts. Nothing when the subject has never been missed.
missedBeforeLabel :: (Int, Int) -> Maybe String
missedBeforeLabel (mw, rw)
  | mw <= 0 && rw <= 0 = Nothing
  | otherwise = Just $ intercalate ", " $ catMaybes
      [ if mw > 0 then Just ("meaning ×" <> show mw) else Nothing
      , if rw > 0 then Just ("reading ×" <> show rw) else Nothing
      ]

normMeaning :: Text -> Text
normMeaning = collapseSpaces . britishToAmerican . T.toCaseFold . T.strip

-- | Convert British English spellings to American English, word by word.
-- Applied after case-folding so all lookups are lowercase.
britishToAmerican :: Text -> Text
britishToAmerican = T.unwords . map convertWord . T.words
  where
    convertWord w = M.findWithDefault (applySuffixRules w) w wordTable

    -- Word-pair table for cases that don't follow simple suffix rules.
    -- All keys must be lowercase (applied after toCaseFold).
    wordTable :: M.Map Text Text
    wordTable = M.fromList $
         re "centre"   "center"
      ++ re "theatre"  "theater"
      ++ re "fibre"    "fiber"
      ++ re "litre"    "liter"
      ++ re "metre"    "meter"
      ++ re "spectre"  "specter"
      ++ re "sabre"    "saber"
      ++ re "calibre"  "caliber"
      ++ re "lustre"   "luster"
      ++ re "sombre"   "somber"
      ++ [ ("defence",  "defense"),  ("defences",  "defenses")
         , ("offence",  "offense"),  ("offences",  "offenses")
         , ("pretence", "pretense"), ("pretences", "pretenses")
         , ("licence",  "license"),  ("licences",  "licenses")
         , ("practise", "practice")
         ]
      where
        re b a = [(b, a), (b <> "s", a <> "s")]

    applySuffixRules w
      | "iour"    `T.isSuffixOf` w                  = T.dropEnd 4 w <> "ior"
      | "ourable" `T.isSuffixOf` w                  = T.dropEnd 7 w <> "orable"
      | "ourably" `T.isSuffixOf` w                  = T.dropEnd 7 w <> "orably"
      | "ourite"  `T.isSuffixOf` w                  = T.dropEnd 6 w <> "orite"
      | "ourhood" `T.isSuffixOf` w                  = T.dropEnd 7 w <> "orhood"
      | "our"     `T.isSuffixOf` w
      , w `notElem` ourBlacklist                     = T.dropEnd 3 w <> "or"
      | "yse"     `T.isSuffixOf` w                  = T.dropEnd 3 w <> "yze"
      | "isation" `T.isSuffixOf` w                  = T.dropEnd 7 w <> "ization"
      | "ise"     `T.isSuffixOf` w
      , w `notElem` iseBlacklist                     = T.dropEnd 3 w <> "ize"
      | "ogue"    `T.isSuffixOf` w
      , w `notElem` ogueBlacklist                    = T.dropEnd 4 w <> "og"
      | otherwise                                    = w

    ourBlacklist =
      [ "four", "pour", "hour", "your", "sour", "dour", "tour", "flour"
      , "amour", "contour", "detour", "velour", "troubadour", "paramour" ]

    iseBlacklist =
      [ "rise", "wise", "guise", "surprise", "revise", "advise", "devise"
      , "enterprise", "exercise", "franchise", "improvise", "promise"
      , "supervise", "advertise", "comprise", "disguise", "arise"
      , "otherwise", "likewise", "clockwise", "lengthwise"
      , "prise", "demise", "surmise", "premise", "treatise"
      , "precise", "concise"
      , "noise", "poise", "turquoise", "tortoise", "porpoise" ]

    ogueBlacklist =
      [ "rogue", "vogue", "pirogue", "brogue" ]

normReading :: Text -> Text
normReading t =
  let t' = T.strip t
      -- '-' is romaji too: it is how the chōonpu ー is typed ("cha-han").
      romajiChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
                     || c == '\'' || c == '-'
  in if T.all romajiChar t'
       then Romaji.romajiToHiragana (T.toCaseFold t')
       else T.toCaseFold t'

collapseSpaces :: Text -> Text
collapseSpaces =
  T.unwords . filter (not . T.null) . T.words

--------------------------------------------------------------------------------
-- Session timer
--------------------------------------------------------------------------------

-- | Elapsed time between two instants as @MM:SS@, or @H:MM:SS@ past the hour.
-- A clock that ran backwards (system time adjustment) clamps to zero rather
-- than rendering a negative duration.
formatElapsed :: UTCTime -> UTCTime -> String
formatElapsed start now =
  let secs  = max 0 (floor (nominalDiffTimeToSeconds (diffUTCTime now start))) :: Int
      (h, r) = secs `divMod` 3600
      (m, s) = r `divMod` 60
  in if h > 0
       then show h <> ":" <> pad2 m <> ":" <> pad2 s
       else pad2 m <> ":" <> pad2 s

pad2 :: Int -> String
pad2 n = let d = show n in replicate (2 - length d) '0' <> d

-- | Now, or the instant the session's last item was answered once it has been.
sessionAsOf :: AppState -> UTCTime
sessionAsOf st = fromMaybe (stClock st) (stSessionEnd st)

-- | Elapsed session time, stopped at the last answer.
sessionElapsed :: AppState -> String
sessionElapsed st = formatElapsed (stSessionStart st) (sessionAsOf st)

-- | The session timer as shown in the top-right corner.
elapsedLabel :: AppState -> String
elapsedLabel st = "⏱ " <> sessionElapsed st

-- | Mean time per item, given a total and the number of items it covers.
-- 'Nothing' for no items -- there is nothing to average, and the caller
-- should leave the line out rather than print a zero.
formatAvgPerItem :: NominalDiffTime -> Int -> Maybe String
formatAvgPerItem total n
  | n <= 0    = Nothing
  | otherwise =
      let secs = realToFrac (nominalDiffTimeToSeconds total) / fromIntegral n :: Double
      in Just $
         if secs >= 60
           then let (m, s) = round secs `divMod` (60 :: Int)
                in show m <> ":" <> pad2 s
           else showFFloat (Just 1) (max 0 secs) "s"

-- | Items answered clean, and items missed at least once -- the same tally
-- the by-type and by-SRS-stage breakdown is grouped from, so the headline
-- percentage always adds up to the rows below it.
sessionItemTally :: AppState -> (Int, Int)
sessionItemTally st =
  ( length (filter (not . missedItem) ps)
  , length (filter missedItem        ps) )
  where ps = M.elems (qzProgress (stQuiz st))

-- | Share of the session's items that came out clean, from 0 to 1.
-- The denominator is items, not answers: an item missed twice on the way to
-- getting it right still counts once, and both of its questions have to be
-- clean for it to count as correct. 'Nothing' with no items, where the ratio
-- is undefined and the caller should leave the line out rather than show 0%.
accuracyShare :: Int -> Int -> Maybe Double
accuracyShare clean missed
  | total <= 0 = Nothing
  | otherwise  = Just (fromIntegral clean / fromIntegral total)
  where total = clean + missed

-- | The accuracy line for the end-of-session screen, e.g.
-- @"85.0%  (17/20 items)"@. The fraction is spelled out because the
-- correct/wrong counts shown above it are answer-level and so do not divide
-- into this percentage.
formatAccuracy :: Int -> Int -> Maybe String
formatAccuracy clean missed =
  fmap render (accuracyShare clean missed)
  where
    render share =
      showFFloat (Just 1) (100 * share) "%"
        <> "  (" <> show clean <> "/" <> show (clean + missed) <> " items)"

-- | How a session's accuracy reads at a glance, which is what colours the
-- line: 'AccGood' from 80%, 'AccFair' from 60%, 'AccPoor' below. The
-- thresholds live here rather than in the drawing code so they are one
-- testable definition rather than a pair of magic numbers in a guard.
data AccuracyBand = AccGood | AccFair | AccPoor
  deriving (Eq, Show)

accuracyBand :: Double -> AccuracyBand
accuracyBand share
  | share >= 0.8 = AccGood
  | share >= 0.6 = AccFair
  | otherwise    = AccPoor

startSubmitProgress :: Int -> SubmitProgress
startSubmitProgress total = SubmitProgress 0 total Nothing

applySubmitStep :: SubmitStep -> SubmitProgress -> SubmitProgress
applySubmitStep ReviewPosted p =
  p { spDone = min (spTotal p) (spDone p + 1) }
applySubmitStep (RateLimited t) p =
  p { spResumeAt = Just (maybe t (max t) (spResumeAt p)) }

-- | The banner while a submission runs, e.g.
-- @Submitting to WaniKani… 50/80 · rate limit, resuming in 42s@. Once every
-- review is posted, what's left is the status refresh (which can itself be
-- waiting on the rate limit).
submitProgressText :: UTCTime -> SubmitProgress -> Text
submitProgressText now p =
  T.pack $
    "Submitting to WaniKani… " <> show (spDone p) <> "/" <> show (spTotal p)
    <> case waitSecs of
         Just secs -> " · rate limit, resuming in " <> show secs <> "s"
         Nothing
           | spDone p >= spTotal p -> " · refreshing review count"
           | otherwise             -> ""
  where
    waitSecs = do
      t <- spResumeAt p
      let secs = ceiling (nominalDiffTimeToSeconds (diffUTCTime t now)) :: Int
      if secs > 0 then Just secs else Nothing

-- | Take in the background delivery's new state. A rate-limit hold is passed
-- on to the submission banner, if one is showing, so its countdown covers
-- the reviews the worker is sending for it.
applySync :: (SW.Snapshot, M.Map Api.AssignmentId String) -> AppState -> AppState
applySync (snap, confirmed) st =
  maybe id (applySubmitProgress . RateLimited) (SW.snResumeAt snap)
    st { stSync = snap, stSyncLines = confirmed }

-- | Whether the background delivery needs the user to know something: a
-- review is not getting through, or could not be saved.
syncNeedsAttention :: SW.Snapshot -> Bool
syncNeedsAttention s =
  SW.snRefused s > 0
  || SW.snDropped s > 0
  || SW.snDiskError s /= Nothing
  || (SW.snQueued s > 0 && SW.snLink s /= SW.Online)

-- | The one-line delivery status, e.g. @↑ 12 sent · 2 waiting · WaniKani
-- unreachable, retry in 20s · Ctrl-s=retry now@. 'Nothing' when there is
-- nothing to say: no review has been handed over yet.
syncStatusText :: UTCTime -> SW.Snapshot -> Maybe Text
syncStatusText now s
  | null parts = Nothing
  | otherwise  = Just (T.pack ("↑ " <> intercalate " · " parts))
  where
    parts  = sent ++ waiting ++ refused ++ dropped ++ disk
    queued = SW.snQueued s
    sent   = [ show (SW.snSent s) <> " sent" | SW.snSent s > 0 ]
    waiting
      | queued <= 0 = []
      | otherwise = case SW.snLink s of
          SW.Online ->
            (show queued <> " sending")
              : [ "rate limit, resuming in " <> show secs <> "s"
                | Just secs <- [SW.snResumeAt s >>= secsUntil] ]
          SW.Offline t _ ->
            [ show queued <> " waiting"
            , "WaniKani unreachable, " <> maybe "retrying" (\secs -> "retry in " <> show secs <> "s") (secsUntil t)
            , "Ctrl-s=retry now"
            ]
          SW.Halted e ->
            [ show queued <> " waiting"
            , "sending stopped: " <> clip 40 e
            , "Ctrl-s=retry"
            ]
    refused = [ show (SW.snRefused s) <> " refused by WaniKani (kept for next run)"
              | SW.snRefused s > 0 ]
    dropped = [ show (SW.snDropped s) <> " refused again and dropped (will be asked again)"
              | SW.snDropped s > 0 ]
    disk    = [ "⚠ unsent reviews could not be saved: " <> clip 40 e
              | Just e <- [SW.snDiskError s] ]
    secsUntil t =
      let secs = ceiling (nominalDiffTimeToSeconds (diffUTCTime t now)) :: Int
      in if secs > 0 then Just secs else Nothing
    clip n str
      | length str > n = take (n - 1) str <> "…"
      | otherwise      = str

-- | Charge the time since the last sample to the item that was on screen
-- while it passed, and move the sample point to @now@. 'Nothing' (no current
-- question, i.e. the session is over) drops the interval rather than
-- misattributing Done-screen time to the last item answered.
chargeTime :: Maybe Api.SubjectId -> UTCTime -> AppState -> AppState
chargeTime msid now st =
  let dt  = max 0 (diffUTCTime now (stLastSample st))
      st' = st { stLastSample = now }
  in case msid of
       Nothing  -> st'
       Just sid -> st' { stSubjTime = M.insertWith (+) sid dt (stSubjTime st') }

-- | Stop the session timer once the queue has run out. Idempotent: the first
-- instant recorded is the one that sticks.
freezeClock :: UTCTime -> AppState -> AppState
freezeClock now st
  | quizDone (stQuiz st), Nothing <- stSessionEnd st = st { stSessionEnd = Just now }
  | otherwise                                     = st

-- | Time charged to each subject the session actually got to, newest totals
-- as of the last key event.
subjectTime :: AppState -> Api.SubjectId -> NominalDiffTime
subjectTime st sid = M.findWithDefault 0 sid (stSubjTime st)
