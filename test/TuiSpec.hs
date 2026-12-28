{-# LANGUAGE OverloadedStrings #-}

module TuiSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime)
import Data.Time.LocalTime (utc)

import qualified Api
import qualified SubmitWorker as SW
import qualified Tui
import Util (Loadable(..))

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

sid :: Int -> Api.SubjectId
sid = Api.SubjectId

aid :: Int -> Api.AssignmentId
aid = Api.AssignmentId

-- Minimal kanji subject for testing
kanjiSubj :: Api.Subject
kanjiSubj = Api.Subject
  { Api.subjId              = sid 1
  , Api.subjType            = Api.Kanji
  , Api.subjLevel           = 1
  , Api.subjChars           = Just "日"
  , Api.subjMeanings        = ["Sun", "Day"]
  , Api.subjReadings        = ["にち", "じつ"]
  , Api.subjAudioUrls       = []
  , Api.subjMeaningMnemonic = Nothing
  , Api.subjReadingMnemonic = Nothing
  , Api.subjComponentIds    = []
  , Api.subjAmalgamationIds = []
  , Api.subjVisuallySimilarIds = []
  , Api.subjAuxWhitelist = []
  , Api.subjAuxBlacklist = []
  , Api.subjUserSynonyms = []
  , Api.subjStudyMaterialId = Nothing
  , Api.subjMeaningHint = Nothing
  , Api.subjReadingHint = Nothing
  , Api.subjContextSentences = []
  , Api.subjPartsOfSpeech = []
  , Api.subjLessonPosition = 0
  }

-- Radical (no reading question)
radicalSubj :: Api.Subject
radicalSubj = Api.Subject
  { Api.subjId              = sid 2
  , Api.subjType            = Api.Radical
  , Api.subjLevel           = 1
  , Api.subjChars           = Just "一"
  , Api.subjMeanings        = ["One"]
  , Api.subjReadings        = []
  , Api.subjAudioUrls       = []
  , Api.subjMeaningMnemonic = Nothing
  , Api.subjReadingMnemonic = Nothing
  , Api.subjComponentIds    = []
  , Api.subjAmalgamationIds = []
  , Api.subjVisuallySimilarIds = []
  , Api.subjAuxWhitelist = []
  , Api.subjAuxBlacklist = []
  , Api.subjUserSynonyms = []
  , Api.subjStudyMaterialId = Nothing
  , Api.subjMeaningHint = Nothing
  , Api.subjReadingHint = Nothing
  , Api.subjContextSentences = []
  , Api.subjPartsOfSpeech = []
  , Api.subjLessonPosition = 0
  }

-- Vocab subject
vocabSubj :: Api.Subject
vocabSubj = Api.Subject
  { Api.subjId              = sid 3
  , Api.subjType            = Api.Vocabulary
  , Api.subjLevel           = 3
  , Api.subjChars           = Just "学校"
  , Api.subjMeanings        = ["School"]
  , Api.subjReadings        = ["がっこう"]
  , Api.subjAudioUrls       = []
  , Api.subjMeaningMnemonic = Nothing
  , Api.subjReadingMnemonic = Nothing
  , Api.subjComponentIds    = []
  , Api.subjAmalgamationIds = []
  , Api.subjVisuallySimilarIds = []
  , Api.subjAuxWhitelist = []
  , Api.subjAuxBlacklist = []
  , Api.subjUserSynonyms = []
  , Api.subjStudyMaterialId = Nothing
  , Api.subjMeaningHint = Nothing
  , Api.subjReadingHint = Nothing
  , Api.subjContextSentences = []
  , Api.subjPartsOfSpeech = []
  , Api.subjLessonPosition = 0
  }

mkQ :: Api.Subject -> Tui.QKind -> Tui.Q
mkQ s k = Tui.Q { Tui.qSubject = s, Tui.qKind = k }

start0 :: UTCTime
start0 = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)

config0 :: Tui.StudyConfig
config0 = Tui.StudyConfig
  { Tui.scRequeueAfter  = 7
  , Tui.scAudioPlayer   = Nothing
  , Tui.scTtsCommand    = Nothing
  , Tui.scAudioAutoplay = False
  , Tui.scKind          = Tui.Reviews Tui.AtEnd
  }

data0 :: Tui.SessionData
data0 = Tui.SessionData
  { Tui.sdUser        = Api.User { Api.userUsername = "test", Api.userLevel = 1, Api.userProfileUrl = ""
                                   , Api.userLessonsBatchSize = Nothing, Api.userMaxLevelGranted = 60 }
  , Tui.sdTZ          = utc
  , Tui.sdSubjects    = []
  , Tui.sdAllSubjects = M.empty
  , Tui.sdSubjToAsg   = M.empty
  , Tui.sdPriorWrong  = M.empty
  }

-- | A session as the program starts it ('Tui.initSession'), with nothing
-- left to ask and only its progress and assignments filled in: enough for
-- everything that is worked out from those.
stateWith :: M.Map Api.SubjectId Tui.Progress -> M.Map Api.SubjectId Api.Assignment -> Tui.AppState
stateWith prog subjToAsg =
  Tui.onQuiz (\qz -> qz { Tui.qzProgress = prog })
    (Tui.initSession config0 data0 { Tui.sdSubjToAsg = subjToAsg } start0 [])

-- | A submit result with nothing in it.
result0 :: Tui.SubmitResult
result0 = Tui.SubmitResult { Tui.srMessage = "", Tui.srHasMore = False, Tui.srDetails = [], Tui.srPending = 0 }

-- | The same session with its batch submitted.
submitted :: Tui.AppState -> Tui.AppState
submitted st = st { Tui.stSubmit = Tui.Settled result0 }

--------------------------------------------------------------------------------
-- Driving the quiz
--
-- The tests of the question-and-answer engine go through these few
-- functions rather than through the state's fields, so that they say what a
-- session does and keep saying it when the state is rearranged.
--------------------------------------------------------------------------------

-- | A session about to ask these questions, in this order.
quizOf :: Int -> [Tui.Q] -> Tui.AppState
quizOf requeueAfter qs =
  Tui.initSession config0 { Tui.scRequeueAfter = requeueAfter }
    data0 { Tui.sdSubjects = M.elems (M.fromList [ (Api.subjId s, s) | s <- map Tui.qSubject qs ]) }
    start0 qs

-- | What the person does with the question in front of them.
answerWith :: T.Text -> Tui.AppState -> Tui.AppState
answerWith txt = onCurrent (\q -> Tui.answer q txt)

override, acceptMiss, defer :: Tui.AppState -> Tui.AppState
override   = onCurrent (Tui.resolve Tui.Overridden)
acceptMiss = onCurrent (Tui.resolve Tui.Missed)
defer      = onCurrent (Tui.resolve Tui.Deferred)

onCurrent :: (Tui.Q -> Tui.Quiz -> Tui.Quiz) -> Tui.AppState -> Tui.AppState
onCurrent f st = maybe st (\q -> Tui.onQuiz (f q) st) (Tui.currentQuestion st)

-- | Where the quiz stands, as the person would describe it.
data Standing = Asking | ShowingWrong T.Text [String] | Saying T.Text | AllDone
  deriving (Show, Eq)

standing :: Tui.AppState -> Standing
standing st = case Tui.qzPhase (Tui.stQuiz st) of
  _ | Tui.quizDone (Tui.stQuiz st) -> AllDone
  Tui.WrongAnswer given accepted -> ShowingWrong given accepted
  Tui.Feedback msg               -> Saying msg
  _                              -> Asking

-- | The questions still to come, as (subject, kind).
upcoming :: Tui.AppState -> [(Api.SubjectId, Tui.QKind)]
upcoming st = [ (Api.subjId (Tui.qSubject q), Tui.qKind q) | q <- Tui.qzQueue (Tui.stQuiz st) ]

progressOf :: Api.SubjectId -> Tui.AppState -> Tui.Progress
progressOf s st = Tui.qzProgress (Tui.stQuiz st) M.! s

-- | Answers counted (correct, wrong, overridden).
tallies :: Tui.AppState -> (Int, Int, Int)
tallies st = (Tui.qzCorrect qz, Tui.qzWrong qz, Tui.qzOverridden qz)
  where qz = Tui.stQuiz st

typed :: Tui.AppState -> T.Text
typed = Tui.qzInput . Tui.stQuiz

withQueue :: [Tui.Q] -> Tui.AppState -> Tui.AppState
withQueue qs = Tui.onQuiz (\qz -> qz { Tui.qzQueue = qs })

typing :: T.Text -> Tui.AppState -> Tui.AppState
typing txt = Tui.onQuiz (\qz -> qz { Tui.qzInput = txt })

--------------------------------------------------------------------------------
-- Spec
--------------------------------------------------------------------------------

spec :: Spec
spec = do

  describe "normMeaning" $ do
    it "lowercases input"         $ Tui.normMeaning "Sun"        `shouldBe` "sun"
    it "trims whitespace"         $ Tui.normMeaning "  sun  "    `shouldBe` "sun"
    it "collapses inner spaces"   $ Tui.normMeaning "to  go"     `shouldBe` "to go"
    it "case-folds unicode"       $ Tui.normMeaning "GROß"       `shouldBe` "gross"
    it "empty string stays empty" $ Tui.normMeaning ""           `shouldBe` ""
    describe "british spellings" $ do
      it "colour → color"           $ Tui.normMeaning "colour"       `shouldBe` "color"
      it "honour → honor"           $ Tui.normMeaning "honour"       `shouldBe` "honor"
      it "honourable → honorable"   $ Tui.normMeaning "honourable"   `shouldBe` "honorable"
      it "behaviour → behavior"     $ Tui.normMeaning "behaviour"    `shouldBe` "behavior"
      it "centre → center"          $ Tui.normMeaning "centre"       `shouldBe` "center"
      it "theatre → theater"        $ Tui.normMeaning "theatre"      `shouldBe` "theater"
      it "defence → defense"        $ Tui.normMeaning "defence"      `shouldBe` "defense"
      it "licence → license"        $ Tui.normMeaning "licence"      `shouldBe` "license"
      it "analyse → analyze"        $ Tui.normMeaning "analyse"      `shouldBe` "analyze"
      it "organise → organize"      $ Tui.normMeaning "organise"     `shouldBe` "organize"
      it "organisation → organization" $ Tui.normMeaning "organisation" `shouldBe` "organization"
      it "catalogue → catalog"      $ Tui.normMeaning "catalogue"    `shouldBe` "catalog"
      it "neighbourhood → neighborhood" $ Tui.normMeaning "neighbourhood" `shouldBe` "neighborhood"
      it "four unchanged"           $ Tui.normMeaning "four"         `shouldBe` "four"
      it "rise unchanged"           $ Tui.normMeaning "rise"         `shouldBe` "rise"
      it "surprise unchanged"       $ Tui.normMeaning "surprise"     `shouldBe` "surprise"

  describe "normReading" $ do
    it "passes through hiragana unchanged" $
      Tui.normReading "にち" `shouldBe` "にち"
    it "converts romaji to hiragana" $
      Tui.normReading "nichi" `shouldBe` "にち"
    it "lowercases before converting" $
      Tui.normReading "NICHI" `shouldBe` "にち"
    it "trims whitespace" $
      Tui.normReading "  にち  " `shouldBe` "にち"
    it "romaji with doubled consonant" $
      Tui.normReading "gakkou" `shouldBe` "がっこう"
    it "romaji with apostrophe (n')" $
      Tui.normReading "n'a" `shouldBe` "んあ"
    -- A hyphen is romaji (the chōonpu ー), so it must not knock the answer
    -- out of the romaji branch and get compared as literal ASCII.
    it "romaji with chōonpu (-)" $
      Tui.normReading "cha-han" `shouldBe` "ちゃーはん"

  -- This used to be an 'error' in the NoOverlay branch, guarded only by the
  -- caller. An exception here escapes customMain and skips the end-of-session
  -- History.saveHistory, so it is now total.
  describe "overlayViewport" $ do
    it "maps the all-info overlay to its viewport" $
      Tui.overlayViewport Tui.AllInfo `shouldBe` Just Tui.InfoViewport
    it "maps the user overlay to its viewport" $
      Tui.overlayViewport Tui.UserInfo `shouldBe` Just Tui.UserViewport
    it "maps the review-schedule overlay to its viewport" $
      Tui.overlayViewport Tui.ReviewSchedule `shouldBe` Just Tui.ReviewViewport
    it "has no viewport when no overlay is open, rather than crashing" $
      Tui.overlayViewport Tui.NoOverlay `shouldBe` Nothing

  -- Quitting mid-session leaves the reviews unrecorded on WaniKani, so the
  -- same items return next run. Persisting their misses anyway counted one
  -- mistake once per abandoned attempt.
  describe "recordableWrongCounts" $ do
    let progWrong = M.fromList [ (sid 1, Tui.Progress True True False 2 1) ]
        stAfter   = stateWith progWrong M.empty

    it "records this session's misses once the batch was submitted" $
      Tui.recordableWrongCounts (submitted stAfter)
        `shouldBe` Just [(sid 1, 2, 1)]

    it "records nothing (Nothing) when abandoned before submitting" $
      Tui.recordableWrongCounts stAfter
        `shouldBe` Nothing

    it "still reports the raw session counts regardless of submission" $
      Tui.sessionWrongCounts stAfter
        `shouldBe` [(sid 1, 2, 1)]

    -- Distinct from abandonment: a completed round with no misses is
    -- 'Just []', which still lets applyPracticeSession graduate its subjects.
    it "records an empty (Just []) completed round when nothing was missed" $
      Tui.recordableWrongCounts
        (submitted (stateWith (M.fromList [ (sid 1, Tui.Progress True True True 0 0) ]) M.empty))
        `shouldBe` Just []

    -- With submit_as_you_go a session abandoned part-way has still handed
    -- over the items completed so far. Those are recorded on WaniKani and do
    -- not come back, so their misses have to be counted now or never.
    describe "abandoned after some reviews were handed over" $ do
      let prog = M.fromList
            [ (sid 1, Tui.Progress True True True 2 1)    -- completed, sent
            , (sid 3, Tui.Progress True True False 1 0)   -- half answered
            ]
          st = (stateWith prog M.empty)
                 { Tui.stEnqueued = S.fromList [sid 1] }
      it "records the misses of the items that went out" $
        Tui.recordableWrongCounts st `shouldBe` Just [(sid 1, 2, 1)]
      it "leaves out the items that will come back" $
        fmap (map (\(s, _, _) -> s)) (Tui.recordableWrongCounts st) `shouldBe` Just [sid 1]

  describe "itemComplete" $ do
    it "needs both questions of a kanji" $ do
      Tui.itemComplete (Tui.Progress True True False 0 0) `shouldBe` False
      Tui.itemComplete (Tui.Progress False True True 0 0) `shouldBe` False
      Tui.itemComplete (Tui.Progress True True True 0 0) `shouldBe` True
    it "needs only the meaning of a radical" $
      Tui.itemComplete (Tui.Progress True False False 0 0) `shouldBe` True
    it "is not affected by how many misses it took" $
      Tui.itemComplete (Tui.Progress True True True 3 2) `shouldBe` True

  describe "completedUnsent" $ do
    let mkAsg s a = Api.Assignment { Api.asId = a, Api.asSubjectId = s, Api.asSrsStage = Api.Apprentice }
        subjToAsg = M.fromList [(sid 1, mkAsg (sid 1) (aid 101)), (sid 3, mkAsg (sid 3) (aid 303))]
        prog = M.fromList
          [ (sid 1, Tui.Progress True True True 1 2)
          , (sid 3, Tui.Progress True True False 0 0)
          ]
        st = stateWith prog subjToAsg
    it "offers a completed item with its wrong counts" $
      Tui.completedUnsent st `shouldBe` [(sid 1, Tui.Submission (aid 101) 1 2)]
    it "holds back an item with a question still open" $
      map fst (Tui.completedUnsent st) `shouldNotContain` [sid 3]
    it "offers an item only until it has been handed over" $
      Tui.completedUnsent st { Tui.stEnqueued = S.fromList [sid 1] } `shouldBe` []
    it "skips a subject with no assignment to review" $
      Tui.completedUnsent (stateWith prog M.empty) `shouldBe` []

  describe "shownDetails" $ do
    let st = (stateWith M.empty M.empty)
               { Tui.stSubmit = Tui.Settled result0
                   { Tui.srDetails = [(aid 1, "日  correct (not sent yet)"), (aid 2, "一  correct → Guru")] } }
    it "shows the submit result's lines as they are" $
      Tui.shownDetails st `shouldBe` ["日  correct (not sent yet)", "一  correct → Guru"]
    it "replaces a line once WaniKani has confirmed the review" $
      Tui.shownDetails st { Tui.stSyncLines = M.fromList [(aid 1, "日  correct → Master")] }
        `shouldBe` ["日  correct → Master", "一  correct → Guru"]
    it "ignores confirmations of reviews that are not on the list" $
      Tui.shownDetails st { Tui.stSyncLines = M.fromList [(aid 9, "leftover")] }
        `shouldBe` ["日  correct (not sent yet)", "一  correct → Guru"]

  describe "syncStatusText" $ do
    let t0 = UTCTime (fromGregorian 2026 11 30) (secondsToDiffTime 43200)
        at secs = addUTCTime (fromIntegral (secs :: Int)) t0
        snap = SW.emptySnapshot
    it "says nothing before any review is handed over" $
      Tui.syncStatusText t0 snap `shouldBe` Nothing
    it "counts what has been sent" $
      Tui.syncStatusText t0 snap { SW.snSent = 12 } `shouldBe` Just "↑ 12 sent"
    it "shows reviews on their way" $
      Tui.syncStatusText t0 snap { SW.snSent = 12, SW.snQueued = 2 }
        `shouldBe` Just "↑ 12 sent · 2 sending"
    it "counts down a rate-limit hold" $
      Tui.syncStatusText (at 18) snap { SW.snQueued = 30, SW.snResumeAt = Just (at 60) }
        `shouldBe` Just "↑ 30 sending · rate limit, resuming in 42s"
    it "says when reviews are not getting through, and when it tries next" $
      Tui.syncStatusText (at 0) snap
          { SW.snSent = 3, SW.snQueued = 2, SW.snLink = SW.Offline (at 20) "ConnectionTimeout" }
        `shouldBe` Just "↑ 3 sent · 2 waiting · WaniKani unreachable, retry in 20s · Ctrl-s=retry now"
    it "does not count down past zero" $
      Tui.syncStatusText (at 25) snap
          { SW.snQueued = 2, SW.snLink = SW.Offline (at 20) "ConnectionTimeout" }
        `shouldBe` Just "↑ 2 waiting · WaniKani unreachable, retrying · Ctrl-s=retry now"
    it "says why sending stopped" $
      Tui.syncStatusText t0 snap
          { SW.snQueued = 4, SW.snLink = SW.Halted "HTTP 401 Unauthorized" }
        `shouldBe` Just "↑ 4 waiting · sending stopped: HTTP 401 Unauthorized · Ctrl-s=retry"
    it "mentions reviews WaniKani refused" $
      Tui.syncStatusText t0 snap { SW.snSent = 9, SW.snRefused = 1 }
        `shouldBe` Just "↑ 9 sent · 1 refused by WaniKani (kept for next run)"
    it "says when a review was given up on" $
      Tui.syncStatusText t0 snap { SW.snSent = 9, SW.snDropped = 1 }
        `shouldBe` Just "↑ 9 sent · 1 refused again and dropped (will be asked again)"
    it "warns when unsent reviews could not be saved" $
      Tui.syncStatusText t0 snap { SW.snQueued = 1, SW.snDiskError = Just "No space left on device" }
        `shouldBe` Just "↑ 1 sending · ⚠ unsent reviews could not be saved: No space left on device"

  describe "syncNeedsAttention" $ do
    let t0 = UTCTime (fromGregorian 2026 11 30) (secondsToDiffTime 43200)
        snap = SW.emptySnapshot
    it "is quiet while reviews go out normally" $
      Tui.syncNeedsAttention snap { SW.snSent = 5, SW.snQueued = 2 } `shouldBe` False
    it "flags reviews stuck behind a dead link" $
      Tui.syncNeedsAttention snap { SW.snQueued = 2, SW.snLink = SW.Offline t0 "x" } `shouldBe` True
    it "does not flag a dead link with nothing waiting on it" $
      Tui.syncNeedsAttention snap { SW.snLink = SW.Offline t0 "x" } `shouldBe` False
    it "flags a refused review" $
      Tui.syncNeedsAttention snap { SW.snRefused = 1 } `shouldBe` True
    it "flags a dropped review" $
      Tui.syncNeedsAttention snap { SW.snDropped = 1 } `shouldBe` True
    it "flags an outbox that cannot be written" $
      Tui.syncNeedsAttention snap { SW.snDiskError = Just "x" } `shouldBe` True

  describe "applySync" $ do
    let t0 = UTCTime (fromGregorian 2026 11 30) (secondsToDiffTime 43200)
        snap = SW.emptySnapshot { SW.snQueued = 30, SW.snResumeAt = Just (addUTCTime 40 t0) }
        st = stateWith M.empty M.empty
    it "keeps the latest delivery state" $
      Tui.stSync (Tui.applySync (snap, M.empty) st) `shouldBe` snap
    it "keeps the confirmed reviews' lines" $
      Tui.stSyncLines (Tui.applySync (snap, M.fromList [(aid 1, "日  correct → Guru")]) st)
        `shouldBe` M.fromList [(aid 1, "日  correct → Guru")]
    it "passes a rate-limit hold on to the submission banner" $
      Tui.submitBanner
        (Tui.applySync (snap, M.empty)
          st { Tui.stClock = t0, Tui.stSubmit = Tui.InFlight (Tui.startSubmitProgress 80) Nothing })
        `shouldBe` Just "Submitting to WaniKani… 0/80 · rate limit, resuming in 40s"
    it "leaves the submit state alone when no submission is in flight" $
      Tui.stSubmit (Tui.applySync (snap, M.empty) st) `shouldBe` Tui.NotSubmitted

  -- What the Done screen does with a batch. This used to be a mode, a banner
  -- whose presence meant "submitted", and three flags, updated together in
  -- the event handlers, where none of it could be tested.
  describe "submitting a batch" $ do
    let mkAsg s a = Api.Assignment { Api.asId = a, Api.asSubjectId = s, Api.asSrsStage = Api.Apprentice }
        asgs  = M.fromList [(sid 1, mkAsg (sid 1) (aid 101)), (sid 2, mkAsg (sid 2) (aid 202))]
        done  = M.fromList [ (sid 1, Tui.Progress True True True 1 0), (sid 2, Tui.Progress True False False 0 0) ]
        ofKind kind st = st { Tui.stKind = kind }
        finished = stateWith done asgs
        asYouGo  = ofKind (Tui.Reviews Tui.AsCompleted) finished
        practice = ofKind Tui.LeechPractice finished
        result   = result0 { Tui.srMessage = "Submitted 2", Tui.srDetails = [(aid 101, "日  incorrect (m:1 r:0) → Guru")] }
        settled r st = st { Tui.stSubmit = Tui.Settled r }
        withQueued n st = st { Tui.stSync = SW.emptySnapshot { SW.snQueued = n } }

    describe "a session that has not submitted" $ do
      it "starts that way" $
        Tui.stSubmit finished `shouldBe` Tui.NotSubmitted
      it "does not count as submitted" $
        Tui.wasSubmitted finished `shouldBe` False
      it "has nothing to say under the figures and no next batch to offer" $
        (Tui.submitBanner finished, Tui.hasNextBatch finished) `shouldBe` (Nothing, False)

    describe "starting the submission" $ do
      let (st, subs) = Tui.beginSubmit finished
      it "hands over one review per item, with its wrong counts" $
        subs `shouldBe` [Tui.Submission (aid 101) 1 0, Tui.Submission (aid 202) 0 0]
      it "shows it going out" $
        Tui.submitBanner st `shouldBe` Just "Submitting to WaniKani… 0/2"
      it "counts every item as handed over, so quitting now still records their misses" $ do
        Tui.stEnqueued st `shouldBe` S.fromList [sid 1, sid 2]
        Tui.recordableWrongCounts st `shouldBe` Just [(sid 1, 1, 0)]
      it "hands nothing over for a practice round, which goes nowhere" $
        Tui.stEnqueued (fst (Tui.beginSubmit practice)) `shouldBe` S.empty
      it "clears an earlier error" $
        Tui.stError (fst (Tui.beginSubmit finished { Tui.stError = Just "old" })) `shouldBe` Nothing

    describe "progress while it runs" $ do
      let st = fst (Tui.beginSubmit finished)
      it "counts the reviews that have an outcome" $
        Tui.submitBanner (Tui.applySubmitProgress Tui.ReviewPosted st)
          `shouldBe` Just "Submitting to WaniKani… 1/2"
      it "is ignored when nothing is being submitted" $
        Tui.stSubmit (Tui.applySubmitProgress Tui.ReviewPosted finished) `shouldBe` Tui.NotSubmitted

    describe "the result arriving" $ do
      let st = Tui.applySubmitDone (Right result) (fst (Tui.beginSubmit finished))
      it "settles the batch" $
        Tui.stSubmit st `shouldBe` Tui.Settled result
      it "shows the result's message and lines" $ do
        Tui.submitBanner st `shouldBe` Just "Submitted 2"
        Tui.shownDetails st `shouldBe` ["日  incorrect (m:1 r:0) → Guru"]
      it "counts as submitted" $
        Tui.wasSubmitted st `shouldBe` True
      it "offers the next batch only if the result says there is one" $ do
        Tui.hasNextBatch st `shouldBe` False
        Tui.hasNextBatch (settled result { Tui.srHasMore = True } finished) `shouldBe` True

    describe "the submission falling over" $ do
      let st = Tui.applySubmitDone (Left "boom") (fst (Tui.beginSubmit finished))
      it "says so" $
        Tui.stSubmit st `shouldBe` Tui.Failed "submit failed: boom"
      -- The reviews were in the outbox before anything else happened.
      it "still counts as submitted for the leech history" $
        Tui.wasSubmitted st `shouldBe` True
      it "offers no next batch" $
        Tui.hasNextBatch st `shouldBe` False

    describe "asking again once waiting reviews are through" $ do
      let partial = settled result { Tui.srPending = 2 } finished
      it "waits while reviews are still queued" $
        Tui.shouldResubmit (withQueued 2 partial) `shouldBe` False
      it "asks once the queue is empty" $
        Tui.shouldResubmit (withQueued 0 partial) `shouldBe` True
      it "does not ask when the result was complete" $
        Tui.shouldResubmit (settled result finished) `shouldBe` False
      it "does not ask twice: a submission in flight is not a settled one" $
        Tui.shouldResubmit (fst (Tui.beginSubmit partial)) `shouldBe` False
      it "keeps the earlier result on screen while the new one is fetched" $ do
        let st = fst (Tui.beginSubmit partial)
        Tui.shownDetails st `shouldBe` ["日  incorrect (m:1 r:0) → Guru"]
        Tui.wasSubmitted st `shouldBe` True

    describe "submitting without being asked (submit_as_you_go)" $ do
      it "happens once the last item is in" $
        Tui.shouldAutoSubmit asYouGo `shouldBe` True
      it "waits while there are questions left" $
        Tui.shouldAutoSubmit (withQueue [mkQ kanjiSubj Tui.QMeaning] asYouGo) `shouldBe` False
      it "does not happen when reviews are submitted at the end" $
        Tui.shouldAutoSubmit finished `shouldBe` False
      it "does not happen for a practice round" $
        Tui.shouldAutoSubmit practice `shouldBe` False
      it "happens once only" $ do
        Tui.shouldAutoSubmit (fst (Tui.beginSubmit asYouGo)) `shouldBe` False
        Tui.shouldAutoSubmit (settled result asYouGo) `shouldBe` False
      -- Otherwise a submission that keeps failing would be retried on
      -- every key press.
      it "does not retry a submission that fell over until asked" $
        Tui.shouldAutoSubmit (Tui.applySubmitDone (Left "boom") asYouGo) `shouldBe` False

    describe "Ctrl-s on the Done screen" $ do
      it "asks for confirmation before the first submission" $
        Tui.doneCtrlS finished `shouldBe` Tui.AskConfirm
      it "asks for confirmation before finishing a practice round" $
        Tui.doneCtrlS practice `shouldBe` Tui.AskConfirm
      it "submits straight away when the reviews already went out as answered" $
        Tui.doneCtrlS asYouGo `shouldBe` Tui.SubmitNow
      it "retries unsent reviews once the batch is submitted" $ do
        Tui.doneCtrlS (settled result finished) `shouldBe` Tui.RetryDelivery
        Tui.doneCtrlS (settled result asYouGo) `shouldBe` Tui.RetryDelivery
      it "offers to submit again after a submission fell over" $
        Tui.doneCtrlS (Tui.applySubmitDone (Left "boom") finished) `shouldBe` Tui.AskConfirm

    describe "what the session reports back" $ do
      it "carries the misses of a submitted batch" $
        Tui.soWrongCounts (Tui.sessionOutcome (settled result finished)) `shouldBe` Just [(sid 1, 1, 0)]
      it "carries nothing for a batch that was abandoned" $
        Tui.soWrongCounts (Tui.sessionOutcome finished) `shouldBe` Nothing

  describe "initSession" $ do
    let st = Tui.initSession config0 { Tui.scRequeueAfter = 3, Tui.scKind = Tui.LeechPractice }
               data0 { Tui.sdSubjects = [kanjiSubj, radicalSubj] } start0
               [mkQ kanjiSubj Tui.QMeaning, mkQ radicalSubj Tui.QMeaning, mkQ kanjiSubj Tui.QReading]
    it "asks the questions it was given, in order" $
      upcoming st `shouldBe` [(sid 1, Tui.QMeaning), (sid 2, Tui.QMeaning), (sid 1, Tui.QReading)]
    it "tracks every item of the batch from nothing" $
      Tui.qzProgress (Tui.stQuiz st)
        `shouldBe` M.fromList [(sid 1, Tui.initProgress kanjiSubj), (sid 2, Tui.initProgress radicalSubj)]
    it "takes its kind and requeue distance from the settings" $
      (Tui.stKind st, Tui.qzRequeueAfter (Tui.stQuiz st)) `shouldBe` (Tui.LeechPractice, 3)
    it "starts the clock at the given moment and leaves it running" $
      (Tui.stSessionStart st, Tui.stSessionEnd st) `shouldBe` (start0, Nothing)
    it "has fetched no review schedule yet" $
      Tui.stSchedule st `shouldBe` NotLoaded

  -- Ctrl-v used to fetch the schedule on the event thread, and the screen
  -- stood still until WaniKani answered or the retries ran out.
  describe "the review schedule overlay" $ do
    let st       = Tui.initSession config0 data0 start0 []
        summary  = Api.Summary { Api.summaryReviews = [], Api.summaryLessons = [] }
        (opened, fetch) = Tui.openSchedule st
    it "opens at once, saying that it is fetching" $
      (Tui.stOverlay opened, Tui.stSchedule opened) `shouldBe` (Tui.ReviewSchedule, Loading "")
    it "asks for the schedule to be fetched" $
      fetch `shouldBe` True
    it "does not ask twice when it is closed and opened again meanwhile" $ do
      let (again, fetchAgain) = Tui.openSchedule opened { Tui.stOverlay = Tui.NoOverlay }
      (Tui.stOverlay again, fetchAgain) `shouldBe` (Tui.ReviewSchedule, False)
    it "shows the schedule when it arrives" $
      Tui.stSchedule (Tui.applyScheduleDone (Right (start0, summary)) opened)
        `shouldBe` Loaded (start0, summary)
    it "says why when it could not be fetched" $
      Tui.stSchedule (Tui.applyScheduleDone (Left "no route to host") opened)
        `shouldBe` LoadFailed "no route to host"
    it "stays closed when the answer comes after it was closed" $
      Tui.stOverlay (Tui.applyScheduleDone (Right (start0, summary)) opened { Tui.stOverlay = Tui.NoOverlay })
        `shouldBe` Tui.NoOverlay
    it "fetches afresh the next time it is opened" $
      snd (Tui.openSchedule (Tui.applyScheduleDone (Right (start0, summary)) opened)) `shouldBe` True

  -- Esc used to leave a session at once, from the question and the Done
  -- screen alike -- the key that also closes every overlay and the
  -- wrong-answer screen.
  describe "leaving a session" $ do
    let qs        = [mkQ kanjiSubj Tui.QMeaning, mkQ kanjiSubj Tui.QReading, mkQ radicalSubj Tui.QMeaning]
        ofKind kind st = st { Tui.stKind = kind }
        withProgress prog = Tui.onQuiz (\qz -> qz { Tui.qzProgress = M.fromList prog })
        untouched = [ (sid 1, Tui.Progress False True False 0 0), (sid 2, Tui.Progress False False False 0 0) ]
        oneDone   = [ (sid 1, Tui.Progress False True False 1 0), (sid 2, Tui.Progress True False False 0 0) ]
        midway    = withProgress untouched (quizOf 7 qs)
        over      = withQueue [] midway
        asked     = Tui.requestLeave (typing "ab" midway)
        cards     = Tui.initSession config0 { Tui.scKind = Tui.Lessons }
                      data0 { Tui.sdSubjects = [radicalSubj, kanjiSubj] } start0 qs
        how st    = (Tui.stOverlay st, Tui.stLeave st)

    describe "while there are questions left" $ do
      it "asks first" $
        how asked `shouldBe` (Tui.LeaveConfirm, Nothing)
      it "leaves on yes" $
        how (Tui.answerLeave True asked) `shouldBe` (Tui.NoOverlay, Just Tui.Back)
      it "stays on no, with the question and what was typed as they were" $ do
        let stayed = Tui.answerLeave False asked
        (how stayed, typed stayed, upcoming stayed)
          `shouldBe` ((Tui.NoOverlay, Nothing), "ab", upcoming midway)
      it "has no viewport to scroll while it asks" $
        Tui.overlayViewport Tui.LeaveConfirm `shouldBe` Nothing

    it "asks on a lesson card too" $
      how (Tui.requestLeave cards) `shouldBe` (Tui.LeaveConfirm, Nothing)

    -- Esc on the wrong-answer screen used to put the question back as
    -- though it had not been answered.
    describe "from a wrong answer" $ do
      let wrong  = answerWith "zzz" midway
          stayed = Tui.answerLeave False (Tui.requestLeave wrong)
      it "asks, like anywhere else" $
        how (Tui.requestLeave wrong) `shouldBe` (Tui.LeaveConfirm, Nothing)
      it "comes back to the wrong answer on no, not to a question never asked" $
        (standing wrong, standing stayed) `shouldBe`
          (ShowingWrong "zzz" ["Sun", "Day"], ShowingWrong "zzz" ["Sun", "Day"])

    describe "once the quiz is done" $ do
      it "asks while the batch has not been submitted" $
        how (Tui.requestLeave over) `shouldBe` (Tui.LeaveConfirm, Nothing)
      it "asks while the submission is only being confirmed" $
        how (Tui.requestLeave over { Tui.stSubmit = Tui.Confirming }) `shouldBe` (Tui.LeaveConfirm, Nothing)
      it "asks for a practice round that has not been recorded" $
        how (Tui.requestLeave (ofKind Tui.LeechPractice over)) `shouldBe` (Tui.LeaveConfirm, Nothing)
      -- Everything is in the outbox before it is sent.
      it "leaves at once while the batch is going out" $
        how (Tui.requestLeave (fst (Tui.beginSubmit over))) `shouldBe` (Tui.NoOverlay, Just Tui.Back)
      it "leaves at once when it has been submitted" $
        how (Tui.requestLeave (submitted over)) `shouldBe` (Tui.NoOverlay, Just Tui.Back)
      it "leaves at once when every item went out as it was completed" $
        map (how . Tui.requestLeave . (`ofKind` over)) [Tui.Reviews Tui.AsCompleted, Tui.Lessons]
          `shouldBe` replicate 2 (Tui.NoOverlay, Just Tui.Back)

    describe "what it says leaving would cost" $ do
      let asYouGo = ofKind (Tui.Reviews Tui.AsCompleted)
      it "counts what has gone out and what stays due, sending as you go" $
        Tui.leaveWarning (asYouGo (withProgress oneDone midway)) `shouldBe`
          "1 of 2 items is finished and handed over to WaniKani. The other one stays due, \
          \and what you have answered on it so far is not kept."
      it "says so when nothing is finished yet" $
        Tui.leaveWarning (asYouGo midway) `shouldBe`
          "No item of this batch is finished yet. Both stay due, and what you have answered so far is not kept."
      it "says that nothing at all has gone out when the batch is sent at the end" $
        Tui.leaveWarning midway `shouldBe`
          "Nothing of this batch has been sent to WaniKani: with submit_as_you_go off, a batch \
          \goes out when it is finished. Both stay due, and the answers given so far are not kept."
      it "points at Ctrl-s for a finished batch that was not submitted" $
        Tui.leaveWarning over `shouldBe`
          "This batch has not been submitted yet (Ctrl-s does that). Leaving now drops its \
          \answers, and both stay due."
      it "says that no lesson has been started while the cards are shown" $
        Tui.leaveWarning cards `shouldBe`
          "No lesson has been started yet. The same items will be offered again."
      it "counts the lessons that were started once the quiz runs" $
        Tui.leaveWarning (withProgress oneDone (Tui.finishTeaching cards)) `shouldBe`
          "1 of 2 lessons is finished and handed over to WaniKani. The other one stays in your lessons."
      it "says that a practice round is not recorded" $
        Tui.leaveWarning (ofKind Tui.LeechPractice midway) `shouldBe`
          "Nothing of this practice round has been recorded. Leaving now drops it, \
          \and the same items come up again in the next round."

  describe "the heading over a batch's results" $
    it "says what became of the batch, for each kind of session" $
      map Tui.detailsHeading [Tui.Reviews Tui.AtEnd, Tui.Reviews Tui.AsCompleted, Tui.LeechPractice, Tui.Lessons]
        `shouldBe` [ "--- submitted ---", "--- submitted ---"
                   , "--- practice recorded ---", "--- started on WaniKani ---" ]

  -- "Adding synonym…" used to ignore every key until WaniKani answered.
  -- Now that Esc goes back without waiting, the answer can arrive when the
  -- session has moved on.
  describe "applySynonymDone" $ do
    let kM  = mkQ kanjiSubj Tui.QMeaning
        rM  = mkQ radicalSubj Tui.QMeaning
        sm  = Api.StudyMaterial
                { Api.smId = Api.StudyMaterialId 77, Api.smSubjectId = sid 1
                , Api.smMeaningSynonyms = ["daytime"] }
        phase p = Tui.onQuiz (\qz -> qz { Tui.qzPhase = p })
        waiting = phase (Tui.SynonymSubmitting ("daytime", ["Sun", "Day"])) (quizOf 2 [kM, rM])
        escaped = phase (Tui.WrongAnswer "daytime" ["Sun", "Day"]) (quizOf 2 [kM, rM])
        movedOn = acceptMiss escaped

    describe "while it is being waited for" $ do
      let st = Tui.applySynonymDone (Right sm) waiting
      it "counts the question as answered, as an override" $ do
        tallies st `shouldBe` (1, 0, 1)
        progressOf (sid 1) st `shouldBe` Tui.Progress True True False 0 0
      it "moves on and says the synonym was added" $ do
        upcoming st `shouldBe` [(sid 2, Tui.QMeaning)]
        Tui.stNotice st `shouldBe` Just "✓ synonym added"

    describe "after going back without waiting" $ do
      let st = Tui.applySynonymDone (Right sm) escaped
      it "does not answer the question on the person's behalf" $ do
        tallies st `shouldBe` (0, 0, 0)
        standing st `shouldBe` ShowingWrong "daytime" ["Sun", "Day"]
      it "still makes the session accept the synonym from then on" $
        standing (answerWith "daytime" (phase Tui.Asking st)) `shouldBe` Saying "✓"

    it "does not resolve a different question that has since come up" $ do
      let st = Tui.applySynonymDone (Right sm) movedOn
      upcoming st `shouldBe` upcoming movedOn
      tallies st `shouldBe` tallies movedOn

    describe "when WaniKani does not take it" $ do
      it "goes back to the wrong answer with the reason" $ do
        let st = Tui.applySynonymDone (Left "HTTP 422") waiting
        standing st `shouldBe` ShowingWrong "daytime" ["Sun", "Day"]
        Tui.stError st `shouldBe` Just "synonym add failed: HTTP 422"
      it "only reports the reason if the person has moved on" $ do
        let st = Tui.applySynonymDone (Left "HTTP 422") movedOn
        standing st `shouldBe` standing movedOn
        Tui.stError st `shouldBe` Just "synonym add failed: HTTP 422"

  describe "lesson cards" $ do
    let kanji = kanjiSubj { Api.subjComponentIds = [sid 2], Api.subjAmalgamationIds = [sid 3] }
        vocab = vocabSubj { Api.subjComponentIds = [sid 1], Api.subjContextSentences = [("学校へ行く。", "I go to school.")] }
        kana  = vocabSubj { Api.subjType = Api.KanaVocabulary, Api.subjReadings = [], Api.subjComponentIds = [] }
        Just t0 = Tui.newTeach [radicalSubj, kanji]
        at t = (Api.subjId (Tui.teachSubject t), Tui.teachSection t)

    describe "sections" $ do
      it "has a radical show only its meaning" $
        Tui.sections radicalSubj `shouldBe` [Tui.Meaning]
      it "has a kanji show its radicals, meaning, reading and the words it is in" $
        Tui.sections kanji `shouldBe` [Tui.Composition, Tui.Meaning, Tui.Reading, Tui.Examples]
      it "has vocabulary show its kanji, meaning, reading and example sentences" $
        Tui.sections vocab `shouldBe` [Tui.Composition, Tui.Meaning, Tui.Reading, Tui.Examples]
      it "leaves out what there is nothing to show for" $
        Tui.sections kana `shouldBe` [Tui.Meaning]
      it "leaves out examples a kanji has none of" $
        Tui.sections kanji { Api.subjAmalgamationIds = [] } `shouldBe` [Tui.Composition, Tui.Meaning, Tui.Reading]

    describe "paging" $ do
      it "starts on the first item's first section" $
        at t0 `shouldBe` (sid 2, Tui.Meaning)
      it "goes on to the next item after the last section of one" $
        fmap at (Tui.teachForward t0) `shouldBe` Just (sid 1, Tui.Composition)
      it "goes through an item's sections in order" $
        fmap at (Tui.teachForward t0 >>= Tui.teachForward >>= Tui.teachForward)
          `shouldBe` Just (sid 1, Tui.Reading)
      it "ends after the last section of the last item: the quiz begins" $
        (Tui.teachForward t0 >>= Tui.teachForward >>= Tui.teachForward >>= Tui.teachForward >>= Tui.teachForward)
          `shouldBe` Nothing
      it "goes back into the previous item's last section" $
        fmap (at . Tui.teachBack) (Tui.teachForward t0) `shouldBe` Just (sid 2, Tui.Meaning)
      it "goes back to the item before from the start of the next one" $
        fmap (at . Tui.teachBack . Tui.teachBack) (Tui.teachForward t0 >>= Tui.teachForward)
          `shouldBe` Just (sid 2, Tui.Meaning)
      it "stays put going back from the very first section" $
        at (Tui.teachBack t0) `shouldBe` at t0
      it "skips to the next item's start" $
        fmap at (Tui.teachNextItem t0) `shouldBe` Just (sid 1, Tui.Composition)
      it "has no next item after the last" $
        (Tui.teachNextItem t0 >>= Tui.teachNextItem) `shouldBe` Nothing
      it "goes back to the start of the item, then to the one before" $ do
        let deep = Tui.teachForward t0 >>= Tui.teachForward
        fmap (at . Tui.teachPrevItem) deep `shouldBe` Just (sid 1, Tui.Composition)
        fmap (at . Tui.teachPrevItem . Tui.teachPrevItem) deep `shouldBe` Just (sid 2, Tui.Meaning)
      it "has no cards for an empty batch" $
        Tui.newTeach [] `shouldBe` Nothing

  describe "reading sentences aloud" $ do
    let vocab = vocabSubj { Api.subjContextSentences = [("学校へ行く。", "I go to school."), ("学校が好き。", "I like school.")] }
        lessons = config0 { Tui.scKind = Tui.Lessons }
        onExamples cfg =
          let st = Tui.initSession cfg data0 { Tui.sdSubjects = [vocab] } start0 []
              Just t = Tui.stTeach st
          in st { Tui.stTeach = Just t { Tui.tSection = length (Tui.sections vocab) - 1 } }
        withBoth  = onExamples lessons { Tui.scTtsCommand = Just "say-it", Tui.scAudioPlayer = Just "mpv" }
    it "offers the card's sentences, numbered from 1" $
      Tui.readAloud withBoth `shouldBe` Tui.CanRead ["学校へ行く。", "学校が好き。"]
    it "reads the sentence a number picks" $ do
      Tui.sentenceToRead 2 withBoth `shouldBe` Just "学校が好き。"
      Tui.sentenceToRead 3 withBoth `shouldBe` Nothing
    -- No command configured means the feature is not wanted: nothing shows.
    it "is not there without a command" $
      Tui.readAloud (onExamples lessons { Tui.scAudioPlayer = Just "mpv" }) `shouldBe` Tui.NoReadAloud
    it "asks for a player when there is a command but nothing to play with" $
      Tui.readAloud (onExamples lessons { Tui.scTtsCommand = Just "say-it" }) `shouldBe` Tui.NeedsPlayer
    it "is only on the examples" $ do
      let onMeaning = withBoth { Tui.stTeach = fmap (\t -> t { Tui.tSection = 1 }) (Tui.stTeach withBoth) }
      Tui.readAloud onMeaning `shouldBe` Tui.NoReadAloud
    it "is not there once the quiz has begun" $
      Tui.readAloud (Tui.finishTeaching withBoth) `shouldBe` Tui.NoReadAloud

  describe "reading sentences aloud from the all-info overlay" $ do
    let vocab = vocabSubj { Api.subjContextSentences = [("学校へ行く。", "I go to school.")] }
        reviewing = Tui.initSession config0 { Tui.scTtsCommand = Just "say-it", Tui.scAudioPlayer = Just "mpv" }
                      data0 { Tui.sdSubjects = [vocab, kanjiSubj] } start0
                      [mkQ vocab Tui.QMeaning, mkQ kanjiSubj Tui.QMeaning]
        overlay st = st { Tui.stOverlay = Tui.AllInfo }
    it "offers the sentences of the item the overlay shows" $
      Tui.readAloud (overlay reviewing) `shouldBe` Tui.CanRead ["学校へ行く。"]
    it "is not there with the overlay closed" $
      Tui.readAloud reviewing `shouldBe` Tui.NoReadAloud
    -- Right after an answer the overlay shows the item just answered, so
    -- its sentences can still be heard.
    it "follows the overlay to the item just answered" $
      Tui.sentenceToRead 1 (overlay (answerWith "school" reviewing)) `shouldBe` Just "学校へ行く。"
    it "has nothing to read for an item without sentences" $
      Tui.readAloud (overlay (typing "x" (answerWith "school" reviewing))) `shouldBe` Tui.NoReadAloud
    it "is not there without a command" $
      Tui.readAloud (overlay reviewing { Tui.stTtsCommand = Nothing }) `shouldBe` Tui.NoReadAloud
    it "is not offered from the other overlays" $
      Tui.readAloud reviewing { Tui.stOverlay = Tui.ReviewSchedule } `shouldBe` Tui.NoReadAloud

  describe "a lesson session" $ do
    let lessons = config0 { Tui.scKind = Tui.Lessons }
        sd      = data0 { Tui.sdSubjects = [radicalSubj, kanjiSubj] }
        qs      = [mkQ radicalSubj Tui.QMeaning, mkQ kanjiSubj Tui.QMeaning, mkQ kanjiSubj Tui.QReading]
        st0     = Tui.initSession lessons sd start0 qs
        quizzing = Tui.finishTeaching st0
    it "starts by teaching the items, in the order given" $
      fmap Tui.tItems (Tui.stTeach st0) `shouldBe` Just [radicalSubj, kanjiSubj]
    it "has the card's item on screen while teaching, not the first question" $
      fmap Api.subjId (Tui.onScreenSubject st0) `shouldBe` Just (sid 2)
    it "has the question on screen once the quiz has begun" $
      fmap Api.subjId (Tui.onScreenSubject quizzing) `shouldBe` Just (sid 2)
    it "quizzes every item once teaching is over" $
      length (upcoming quizzing) `shouldBe` 3
    it "does not teach a review session" $
      Tui.stTeach (Tui.initSession config0 sd start0 qs) `shouldBe` Nothing
    it "hands each item over as soon as it is complete" $
      Tui.deliversAsCompleted Tui.Lessons `shouldBe` True
    it "finishes by itself once the quiz is done" $
      Tui.shouldAutoSubmit (withQueue [] quizzing) `shouldBe` True
    -- A lesson quiz's misses are part of learning the item.
    it "never writes its misses into the leech history" $ do
      let missed = Tui.onQuiz (\qz -> qz { Tui.qzProgress = M.fromList [(sid 1, Tui.Progress True True True 3 2)] }) quizzing
      Tui.recordableWrongCounts (submitted missed) `shouldBe` Nothing
      Tui.recordableWrongCounts missed { Tui.stEnqueued = S.fromList [sid 1] } `shouldBe` Nothing

  -- Validation for adding a meaning synonym: catch the common mistakes
  -- client-side before any network call, and return the complete new list
  -- WaniKani should store (it replaces the array wholesale).
  describe "mergeSynonym" $ do
    it "appends a new synonym to the existing list" $
      Tui.mergeSynonym ["evade"] ["sun", "day", "evade"] "flee"
        `shouldBe` Right ["evade", "flee"]
    it "trims surrounding whitespace" $
      Tui.mergeSynonym [] [] "  flee  " `shouldBe` Right ["flee"]
    it "rejects an empty synonym" $
      Tui.mergeSynonym [] [] "   " `shouldBe` Left "Enter a synonym."
    it "rejects a too-long synonym" $
      Tui.mergeSynonym [] [] (T.replicate (Tui.maxSynonymLength + 1) "x")
        `shouldBe` Left "Too long (max 64 characters)."
    it "rejects a duplicate existing synonym (case-insensitive)" $
      Tui.mergeSynonym ["Flee"] ["Flee"] "flee"
        `shouldBe` Left "Already accepted for this item."
    it "rejects a duplicate of an already-accepted meaning" $
      Tui.mergeSynonym [] ["Sun"] "sun"
        `shouldBe` Left "Already accepted for this item."
    it "rejects adding beyond the synonym cap" $
      Tui.mergeSynonym (map (T.pack . show) [1 .. Tui.maxSynonyms]) [] "extra"
        `shouldBe` Left "WaniKani allows at most 8 synonyms."

  describe "checkAnswer" $ do

    describe "meaning questions" $ do
      it "accepts exact match" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "Sun") `shouldBe` True
      it "accepts case-insensitive match" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "sun") `shouldBe` True
      it "accepts second accepted meaning" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "day") `shouldBe` True
      it "rejects wrong answer" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "Moon") `shouldBe` False
      it "returns accepted meanings on failure" $
        snd (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "Moon") `shouldBe` ["Sun", "Day"]

    -- kroki must accept exactly what WaniKani accepts. Checking only the
    -- primary meanings marked a legitimate answer wrong, requeued it,
    -- recorded it as a leech, and submitted it to WaniKani as incorrect --
    -- lowering the SRS stage for an answer WaniKani would have taken.
    describe "meanings WaniKani accepts beyond the primary ones" $ do
      let auxSubj = kanjiSubj
            { Api.subjAuxWhitelist = ["Evade"]
            , Api.subjAuxBlacklist = ["Escape"]
            }
          synSubj = kanjiSubj { Api.subjUserSynonyms = ["daylight"] }

      it "accepts a whitelisted auxiliary meaning" $
        fst (Tui.checkAnswer (mkQ auxSubj Tui.QMeaning) "Evade") `shouldBe` True
      it "accepts a whitelisted auxiliary meaning case-insensitively" $
        fst (Tui.checkAnswer (mkQ auxSubj Tui.QMeaning) "evade") `shouldBe` True
      it "accepts one of the user's own synonyms" $
        fst (Tui.checkAnswer (mkQ synSubj Tui.QMeaning) "Daylight") `shouldBe` True
      it "still rejects a genuinely wrong answer" $
        fst (Tui.checkAnswer (mkQ auxSubj Tui.QMeaning) "Moon") `shouldBe` False
      it "rejects a blacklisted meaning" $
        fst (Tui.checkAnswer (mkQ auxSubj Tui.QMeaning) "Escape") `shouldBe` False
      it "keeps displaying only the canonical meanings" $
        snd (Tui.checkAnswer (mkQ auxSubj Tui.QMeaning) "Moon") `shouldBe` ["Sun", "Day"]

      describe "acceptedMeanings" $ do
        it "unions primary, whitelist and user synonyms" $
          Tui.acceptedMeanings kanjiSubj
            { Api.subjAuxWhitelist = ["Evade"]
            , Api.subjUserSynonyms = ["daylight"]
            } `shouldBe` ["Sun", "Day", "Evade", "daylight"]
        it "excludes blacklisted meanings even if otherwise present" $
          Tui.acceptedMeanings kanjiSubj
            { Api.subjAuxWhitelist = ["Evade", "Escape"]
            , Api.subjAuxBlacklist = ["Escape"]
            } `shouldBe` ["Sun", "Day", "Evade"]
        it "is just the primary meanings when nothing extra is set" $
          Tui.acceptedMeanings kanjiSubj `shouldBe` ["Sun", "Day"]

    describe "reading questions" $ do
      it "accepts hiragana directly" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QReading) "にち") `shouldBe` True
      it "accepts romaji (converted to hiragana)" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QReading) "nichi") `shouldBe` True
      it "rejects wrong reading" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QReading) "ka") `shouldBe` False
      it "returns accepted readings on failure" $
        snd (Tui.checkAnswer (mkQ kanjiSubj Tui.QReading) "ka") `shouldBe` ["にち", "じつ"]
      it "accepts vocab reading" $
        fst (Tui.checkAnswer (mkQ vocabSubj Tui.QReading) "gakkou") `shouldBe` True

    describe "british spelling normalisation" $ do
      let britSubj = kanjiSubj { Api.subjMeanings = ["Color"] }
      it "user types british, accepted is american" $
        fst (Tui.checkAnswer (mkQ britSubj Tui.QMeaning) "colour") `shouldBe` True
      let britSubj2 = kanjiSubj { Api.subjMeanings = ["Colour"] }
      it "user types american, accepted is british" $
        fst (Tui.checkAnswer (mkQ britSubj2 Tui.QMeaning) "color") `shouldBe` True

    describe "radical (meaning only)" $ do
      it "accepts radical meaning" $
        fst (Tui.checkAnswer (mkQ radicalSubj Tui.QMeaning) "one") `shouldBe` True
      it "rejects wrong meaning" $
        fst (Tui.checkAnswer (mkQ radicalSubj Tui.QMeaning) "two") `shouldBe` False

    describe "empty input" $ do
      it "rejects empty meaning" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "") `shouldBe` False
      it "rejects empty reading" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QReading) "") `shouldBe` False
      it "rejects whitespace-only meaning" $
        fst (Tui.checkAnswer (mkQ kanjiSubj Tui.QMeaning) "   ") `shouldBe` False

  describe "requeueAfterK" $ do
    let qs = map (\n -> mkQ kanjiSubj { Api.subjId = sid n } Tui.QMeaning) [1..5]
        q0 = mkQ kanjiSubj Tui.QMeaning

    it "inserts at position k" $
      map (Api.subjId . Tui.qSubject) (Tui.requeueAfterK 2 q0 qs)
        `shouldBe` map sid [1, 2, 1, 3, 4, 5]
    it "k=0 puts item at front" $
      Api.subjId (Tui.qSubject (head (Tui.requeueAfterK 0 q0 qs)))
        `shouldBe` Api.subjId kanjiSubj
    it "k > length appends at end" $
      last (Tui.requeueAfterK 100 q0 qs) `shouldBe` q0
    it "empty queue returns singleton" $
      Tui.requeueAfterK 3 q0 [] `shouldBe` [q0]
    it "negative k treated as 0 (front)" $
      Api.subjId (Tui.qSubject (head (Tui.requeueAfterK (-1) q0 qs)))
        `shouldBe` Api.subjId kanjiSubj

  -- What a session does with an answer. These pin the engine that reviews
  -- run on and that lessons are to reuse.
  describe "answering a question" $ do
    let kM = mkQ kanjiSubj Tui.QMeaning
        kR = mkQ kanjiSubj Tui.QReading
        rM = mkQ radicalSubj Tui.QMeaning
        vM = mkQ vocabSubj Tui.QMeaning
        st0 = quizOf 2 [kM, rM, kR, vM]

    describe "correctly" $ do
      let st = answerWith "sun" st0
      it "moves on to the next question" $
        upcoming st `shouldBe` [(sid 2, Tui.QMeaning), (sid 1, Tui.QReading), (sid 3, Tui.QMeaning)]
      it "says so" $
        standing st `shouldBe` Saying "✓"
      it "marks that question of the item as done" $
        progressOf (sid 1) st `shouldBe` Tui.Progress True True False 0 0
      it "counts one correct answer" $
        tallies st `shouldBe` (1, 0, 0)
      it "leaves the item incomplete while its other question is open" $
        Tui.itemComplete (progressOf (sid 1) st) `shouldBe` False
      it "remembers it as the question last dealt with" $
        Tui.qzLastCompleted (Tui.stQuiz st) `shouldBe` Just kM

    it "accepts a reading typed in romaji" $
      standing (answerWith "nichi" (quizOf 2 [kR, rM])) `shouldBe` Saying "✓"

    describe "wrongly" $ do
      let st = answerWith "moon" (typing "moon" st0)
      it "stays on the question and shows what was expected" $ do
        standing st `shouldBe` ShowingWrong "moon" ["Sun", "Day"]
        upcoming st `shouldBe` upcoming st0
      it "counts nothing yet: the miss is only recorded once it is accepted" $ do
        tallies st `shouldBe` (0, 0, 0)
        progressOf (sid 1) st `shouldBe` Tui.initProgress kanjiSubj
      it "clears what was typed" $
        typed st `shouldBe` ""

    describe "accepting the miss" $ do
      let st = acceptMiss (answerWith "moon" st0)
      it "counts it against the item, on the question that was missed" $
        progressOf (sid 1) st `shouldBe` Tui.Progress False True False 1 0
      it "counts one wrong answer" $
        tallies st `shouldBe` (0, 1, 0)
      it "brings the question back a few places later" $
        upcoming st `shouldBe`
          [(sid 2, Tui.QMeaning), (sid 1, Tui.QReading), (sid 1, Tui.QMeaning), (sid 3, Tui.QMeaning)]
      it "says it was requeued" $
        standing st `shouldBe` Saying "requeued"
      it "counts a reading miss as a reading miss" $
        progressOf (sid 1) (acceptMiss (answerWith "ka" (quizOf 2 [kR, rM])))
          `shouldBe` Tui.Progress False True False 0 1

    describe "overriding a wrong answer" $ do
      let st = override (answerWith "moon" st0)
      it "counts the question as answered, with no miss" $
        progressOf (sid 1) st `shouldBe` Tui.Progress True True False 0 0
      it "counts it as correct and as overridden" $
        tallies st `shouldBe` (1, 0, 1)
      it "moves on" $ do
        standing st `shouldBe` Saying "override"
        upcoming st `shouldBe` drop 1 (upcoming st0)

    describe "putting a question off" $ do
      let st = defer st0
      it "brings it back later without counting anything" $ do
        upcoming st `shouldBe`
          [(sid 2, Tui.QMeaning), (sid 1, Tui.QReading), (sid 1, Tui.QMeaning), (sid 3, Tui.QMeaning)]
        tallies st `shouldBe` (0, 0, 0)
        progressOf (sid 1) st `shouldBe` Tui.initProgress kanjiSubj

    describe "the last question" $ do
      let one = quizOf 2 [rM]
      it "ends the quiz when answered" $
        standing (answerWith "one" one) `shouldBe` AllDone
      it "ends the quiz when overridden" $
        standing (override (answerWith "two" one)) `shouldBe` AllDone
      it "does not end it when missed: it comes straight back" $ do
        let st = acceptMiss (answerWith "two" one)
        standing st `shouldBe` Saying "requeued"
        upcoming st `shouldBe` [(sid 2, Tui.QMeaning)]
      it "completes a one-question item" $
        Tui.itemComplete (progressOf (sid 2) (answerWith "one" one)) `shouldBe` True

    it "runs a whole item through to complete, misses included" $ do
      -- The missed meaning comes back after the reading.
      let st = answerWith "sun" . answerWith "nichi" . acceptMiss . answerWith "moon"
                 $ quizOf 1 [kM, kR]
      standing st `shouldBe` AllDone
      progressOf (sid 1) st `shouldBe` Tui.Progress True True True 1 0
      tallies st `shouldBe` (2, 1, 0)

  describe "mkQuestions" $ do
    let kinds = map Tui.qKind . Tui.mkQuestions
    it "asks a kanji for meaning and reading" $
      kinds kanjiSubj `shouldBe` [Tui.QMeaning, Tui.QReading]
    it "asks a radical for its meaning only" $
      kinds radicalSubj `shouldBe` [Tui.QMeaning]
    it "asks vocabulary for meaning and reading" $
      kinds vocabSubj `shouldBe` [Tui.QMeaning, Tui.QReading]
    it "does not ask for a reading there is none of" $
      kinds vocabSubj { Api.subjReadings = ["", "  "] } `shouldBe` [Tui.QMeaning]

  describe "spaceOutSameSubject" $ do
    let q n k = mkQ (kanjiSubj { Api.subjId = sid n }) k
        ids   = map (\x -> (Api.subjId (Tui.qSubject x), Tui.qKind x))
        adjacentPairs xs = [ () | (a, b) <- zip xs (drop 1 xs), fst a == fst b ]
    it "separates an item's two questions when something can go between them" $ do
      let out = Tui.spaceOutSameSubject [q 1 Tui.QMeaning, q 1 Tui.QReading, q 2 Tui.QMeaning]
      ids out `shouldBe` [(sid 1, Tui.QMeaning), (sid 2, Tui.QMeaning), (sid 1, Tui.QReading)]
    it "leaves an order alone that already keeps them apart" $ do
      let qs = [q 1 Tui.QMeaning, q 2 Tui.QMeaning, q 1 Tui.QReading, q 2 Tui.QReading]
      ids (Tui.spaceOutSameSubject qs) `shouldBe` ids qs
    it "keeps them adjacent when there is nothing else left to ask" $ do
      let qs = [q 1 Tui.QMeaning, q 1 Tui.QReading]
      ids (Tui.spaceOutSameSubject qs) `shouldBe` ids qs
    it "neither drops nor repeats a question" $ do
      let qs = [q 1 Tui.QMeaning, q 1 Tui.QReading, q 2 Tui.QMeaning, q 2 Tui.QReading, q 3 Tui.QMeaning]
          out = Tui.spaceOutSameSubject qs
      length out `shouldBe` length qs
      S.fromList (ids out) `shouldBe` S.fromList (ids qs)
      adjacentPairs (ids out) `shouldBe` []

  describe "applyAddedSynonyms" $ do
    let st0 = (quizOf 2 [mkQ kanjiSubj Tui.QMeaning, mkQ radicalSubj Tui.QMeaning, mkQ kanjiSubj Tui.QReading])
                { Tui.stAllSubjects = M.fromList [(sid 1, kanjiSubj), (sid 2, radicalSubj)] }
        st  = Tui.applyAddedSynonyms (sid 1) ["daytime"] (Just (Api.StudyMaterialId 77)) st0
        synonymsInQueue x = [ Api.subjUserSynonyms (Tui.qSubject q) | q <- Tui.qzQueue (Tui.stQuiz x) ]
    it "makes every question still to come for that item accept the synonym" $
      synonymsInQueue st `shouldBe` [["daytime"], [], ["daytime"]]
    it "lets the synonym answer the question from then on" $
      standing (answerWith "daytime" st) `shouldBe` Saying "✓"
    it "did not accept it before" $
      standing (answerWith "daytime" st0) `shouldBe` ShowingWrong "daytime" ["Sun", "Day"]
    it "updates the subject shown in the info overlay too" $
      fmap Api.subjUserSynonyms (M.lookup (sid 1) (Tui.stAllSubjects st)) `shouldBe` Just ["daytime"]
    it "records the study material the synonym now lives in" $
      fmap Api.subjStudyMaterialId (M.lookup (sid 1) (Tui.stAllSubjects st))
        `shouldBe` Just (Just (Api.StudyMaterialId 77))
    it "leaves other items alone" $
      fmap Api.subjUserSynonyms (M.lookup (sid 2) (Tui.stAllSubjects st)) `shouldBe` Just []

  describe "infoQuestion" $ do
    let kM = mkQ kanjiSubj Tui.QMeaning
        rM = mkQ radicalSubj Tui.QMeaning
        st0 = quizOf 2 [kM, rM]
    it "shows the question in front of you before anything was answered" $
      Tui.infoQuestion st0 `shouldBe` Just kM
    it "shows the one just answered, so its details can be looked up" $
      Tui.infoQuestion (answerWith "sun" st0) `shouldBe` Just kM
    it "switches to the new question once you start typing" $
      Tui.infoQuestion (typing "o" (answerWith "sun" st0)) `shouldBe` Just rM
    it "shows the question you got wrong while its answer is on screen" $
      Tui.infoQuestion (answerWith "three" (answerWith "sun" st0)) `shouldBe` Just rM

  describe "putting a question off (Ctrl-r)" $ do
    let q0   = mkQ kanjiSubj Tui.QMeaning
        qs   = map (\n -> mkQ (kanjiSubj { Api.subjId = sid n }) Tui.QMeaning) [2..4]
        st0  = quizOf 2 (q0 : qs)

    it "does not count a wrong answer" $
      tallies (defer st0) `shouldBe` (0, 0, 0)

    it "does not count a miss against the item" $
      Tui.pMeaningWrong (progressOf (sid 1) (defer st0)) `shouldBe` 0

    it "takes the question off the front of the queue" $
      take 1 (map fst (upcoming (defer st0))) `shouldBe` [sid 2]

    it "puts it back at the requeue position" $
      map fst (upcoming (defer st0)) `shouldBe` map sid [2, 3, 1, 4]

    it "clears what was typed" $
      typed (defer (typing "foo" st0)) `shouldBe` ""

  describe "initProgress" $ do
    it "kanji needs reading" $
      Tui.pReadingNeeded (Tui.initProgress kanjiSubj) `shouldBe` True
    it "radical does not need reading" $
      Tui.pReadingNeeded (Tui.initProgress radicalSubj) `shouldBe` False
    it "vocab with readings needs reading" $
      Tui.pReadingNeeded (Tui.initProgress vocabSubj) `shouldBe` True
    it "kanji with no readings does not need reading" $
      Tui.pReadingNeeded (Tui.initProgress (kanjiSubj { Api.subjReadings = [] })) `shouldBe` False
    it "starts with nothing correct" $ do
      let p = Tui.initProgress kanjiSubj
      Tui.pMeaningOk p `shouldBe` False
      Tui.pReadingOk p `shouldBe` False
    it "starts with zero wrong counts" $ do
      let p = Tui.initProgress kanjiSubj
      Tui.pMeaningWrong p `shouldBe` 0
      Tui.pReadingWrong p `shouldBe` 0

  describe "markOk" $ do
    let prog0 = M.singleton (sid 1) (Tui.initProgress kanjiSubj)

    it "marks meaning ok" $ do
      let result = Tui.markOk kanjiSubj Tui.QMeaning prog0
      Tui.pMeaningOk (result M.! sid 1) `shouldBe` True

    it "marks reading ok" $ do
      let result = Tui.markOk kanjiSubj Tui.QReading prog0
      Tui.pReadingOk (result M.! sid 1) `shouldBe` True

    it "marking meaning ok does not affect readingOk" $ do
      let result = Tui.markOk kanjiSubj Tui.QMeaning prog0
      Tui.pReadingOk (result M.! sid 1) `shouldBe` False

    it "marking reading ok does not affect meaningOk" $ do
      let result = Tui.markOk kanjiSubj Tui.QReading prog0
      Tui.pMeaningOk (result M.! sid 1) `shouldBe` False

    it "does not affect other subjects" $
      M.lookup (sid 99) (Tui.markOk kanjiSubj Tui.QMeaning prog0) `shouldBe` Nothing

  describe "incWrong" $ do
    let prog0 = M.singleton (sid 1) (Tui.initProgress kanjiSubj)

    it "increments meaning wrong count" $
      Tui.pMeaningWrong (Tui.incWrong kanjiSubj Tui.QMeaning prog0 M.! sid 1) `shouldBe` 1
    it "increments reading wrong count" $
      Tui.pReadingWrong (Tui.incWrong kanjiSubj Tui.QReading prog0 M.! sid 1) `shouldBe` 1
    it "meaning wrong does not affect reading wrong" $
      Tui.pReadingWrong (Tui.incWrong kanjiSubj Tui.QMeaning prog0 M.! sid 1) `shouldBe` 0
    it "reading wrong does not affect meaning wrong" $
      Tui.pMeaningWrong (Tui.incWrong kanjiSubj Tui.QReading prog0 M.! sid 1) `shouldBe` 0
    it "accumulates multiple wrongs" $ do
      let result = ( Tui.incWrong kanjiSubj Tui.QMeaning
                   . Tui.incWrong kanjiSubj Tui.QMeaning
                   $ prog0
                   ) M.! sid 1
      Tui.pMeaningWrong result `shouldBe` 2

  describe "mkSubmissions" $ do
    let mkAsg s a = Api.Assignment { Api.asId = a, Api.asSubjectId = s, Api.asSrsStage = Api.Apprentice }
        subjToAsg = M.fromList [(sid 1, mkAsg (sid 1) (aid 101)), (sid 3, mkAsg (sid 3) (aid 303))]

    it "produces one submission per subject with an assignment" $ do
      let prog = M.fromList
            [ (sid 1, (Tui.initProgress kanjiSubj) { Tui.pMeaningWrong = 0, Tui.pReadingWrong = 1 })
            , (sid 3, (Tui.initProgress vocabSubj)  { Tui.pMeaningWrong = 2, Tui.pReadingWrong = 0 })
            ]
          subs = Tui.mkSubmissions (stateWith prog subjToAsg)
      length subs `shouldBe` 2

    it "carries wrong counts into submission" $ do
      let prog = M.singleton (sid 1)
            (Tui.initProgress kanjiSubj) { Tui.pMeaningWrong = 3, Tui.pReadingWrong = 1 }
          [sub] = Tui.mkSubmissions (stateWith prog subjToAsg)
      Tui.subWrongMeaning sub `shouldBe` 3
      Tui.subWrongReading sub `shouldBe` 1

    it "uses the correct assignment id" $ do
      let prog  = M.singleton (sid 1) (Tui.initProgress kanjiSubj)
          [sub] = Tui.mkSubmissions (stateWith prog subjToAsg)
      Tui.subAssignmentId sub `shouldBe` aid 101

    it "excludes subjects without an assignment mapping" $ do
      let prog = M.singleton (sid 99) (Tui.initProgress (kanjiSubj { Api.subjId = sid 99 }))
          subs = Tui.mkSubmissions (stateWith prog subjToAsg)
      subs `shouldBe` []

    it "includes subject with zero wrong counts" $ do
      let prog  = M.singleton (sid 1) (Tui.initProgress kanjiSubj)
          [sub] = Tui.mkSubmissions (stateWith prog subjToAsg)
      Tui.subWrongMeaning sub `shouldBe` 0
      Tui.subWrongReading sub `shouldBe` 0

  describe "sessionWrongCounts" $ do
    it "omits subjects with zero wrong counts" $ do
      let prog = M.singleton (sid 1) (Tui.initProgress kanjiSubj)
      Tui.sessionWrongCounts (stateWith prog M.empty) `shouldBe` []

    it "includes subjects missed at least once, with their counts" $ do
      let prog = M.singleton (sid 1)
            (Tui.initProgress kanjiSubj) { Tui.pMeaningWrong = 2, Tui.pReadingWrong = 1 }
      Tui.sessionWrongCounts (stateWith prog M.empty) `shouldBe` [(sid 1, 2, 1)]

    it "includes a subject missed on only one axis" $ do
      let prog = M.singleton (sid 1)
            (Tui.initProgress kanjiSubj) { Tui.pMeaningWrong = 0, Tui.pReadingWrong = 3 }
      Tui.sessionWrongCounts (stateWith prog M.empty) `shouldBe` [(sid 1, 0, 3)]

  describe "missedBeforeLabel" $ do
    it "is Nothing when never missed" $
      Tui.missedBeforeLabel (0, 0) `shouldBe` Nothing
    it "shows meaning-only misses" $
      Tui.missedBeforeLabel (2, 0) `shouldBe` Just "meaning ×2"
    it "shows reading-only misses" $
      Tui.missedBeforeLabel (0, 5) `shouldBe` Just "reading ×5"
    it "shows both when both are non-zero" $
      Tui.missedBeforeLabel (1, 1) `shouldBe` Just "meaning ×1, reading ×1"

  describe "shouldAutoplay / markAutoplayed" $ do
    let vocabWithAudio = vocabSubj { Api.subjAudioUrls = ["https://example.com/a.mp3"] }
        readingQ = mkQ vocabWithAudio Tui.QReading
        meaningQ = mkQ vocabWithAudio Tui.QMeaning
        autoplayReady = (stateWith M.empty M.empty)
          { Tui.stAudioAutoplay = True
          , Tui.stAudioPlayer   = Just "mpv --really-quiet"
          }

    it "is False when autoplay is disabled" $
      Tui.shouldAutoplay autoplayReady { Tui.stAudioAutoplay = False } readingQ
        `shouldBe` False

    it "is True for a fresh vocab reading question with audio configured" $
      Tui.shouldAutoplay autoplayReady readingQ `shouldBe` True

    it "is False for a meaning question" $
      Tui.shouldAutoplay autoplayReady meaningQ `shouldBe` False

    it "is False for a kanji reading question" $
      Tui.shouldAutoplay autoplayReady (mkQ kanjiSubj Tui.QReading) `shouldBe` False

    it "is False without an audio player configured" $
      Tui.shouldAutoplay autoplayReady { Tui.stAudioPlayer = Nothing } readingQ
        `shouldBe` False

    it "is False once already marked auto-played" $
      let st' = Tui.markAutoplayed readingQ autoplayReady
      in Tui.shouldAutoplay st' readingQ `shouldBe` False

  describe "formatElapsed" $ do
    let t0 = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)
        after n = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime n)

    it "renders zero elapsed" $
      Tui.formatElapsed t0 t0 `shouldBe` "00:00"

    it "zero-pads minutes and seconds" $
      Tui.formatElapsed t0 (after 65) `shouldBe` "01:05"

    it "keeps MM:SS just under an hour" $
      Tui.formatElapsed t0 (after 3599) `shouldBe` "59:59"

    it "switches to H:MM:SS at an hour" $
      Tui.formatElapsed t0 (after 3600) `shouldBe` "1:00:00"

    it "truncates sub-second remainders instead of rounding up" $
      Tui.formatElapsed t0 (after 90) `shouldBe` "01:30"

    it "clamps a backwards clock to zero" $
      Tui.formatElapsed (after 60) t0 `shouldBe` "00:00"

  describe "formatAvgPerItem" $ do
    it "is Nothing with no items" $
      Tui.formatAvgPerItem 100 0 `shouldBe` Nothing

    it "shows one decimal of seconds" $
      Tui.formatAvgPerItem 42 5 `shouldBe` Just "8.4s"

    it "switches to M:SS at a minute" $
      Tui.formatAvgPerItem 300 4 `shouldBe` Just "1:15"

    it "carries the minute rather than rounding to :60" $
      Tui.formatAvgPerItem 119.7 1 `shouldBe` Just "2:00"

  describe "submit progress" $ do
    let t0 = UTCTime (fromGregorian 2026 10 16) (secondsToDiffTime 43200)
        at secs = addUTCTime (fromIntegral (secs :: Int)) t0
        stepAll = foldl (flip Tui.applySubmitStep)

    it "counts posted reviews" $
      Tui.submitProgressText t0
        (stepAll (Tui.startSubmitProgress 80) (replicate 30 Tui.ReviewPosted))
        `shouldBe` "Submitting to WaniKani… 30/80"

    it "never counts past the total" $
      Tui.spDone (stepAll (Tui.startSubmitProgress 2) (replicate 3 Tui.ReviewPosted))
        `shouldBe` 2

    it "counts down while rate limited, rounding up" $
      Tui.submitProgressText (at 17)
        (stepAll (Tui.startSubmitProgress 80)
          (replicate 50 Tui.ReviewPosted ++ [Tui.RateLimited (addUTCTime 0.5 (at 59))]))
        `shouldBe` "Submitting to WaniKani… 50/80 · rate limit, resuming in 43s"

    it "keeps the countdown when an in-flight review finishes during the wait" $
      Tui.submitProgressText (at 10)
        (stepAll (Tui.startSubmitProgress 80)
          [Tui.RateLimited (at 60), Tui.ReviewPosted])
        `shouldBe` "Submitting to WaniKani… 1/80 · rate limit, resuming in 50s"

    it "keeps the latest resume time when held requests report out of order" $
      Tui.spResumeAt
        (stepAll (Tui.startSubmitProgress 80) [Tui.RateLimited (at 60), Tui.RateLimited (at 59)])
        `shouldBe` Just (at 60)

    it "drops the countdown once the wait is over" $
      Tui.submitProgressText (at 61)
        (stepAll (Tui.startSubmitProgress 80) [Tui.RateLimited (at 60)])
        `shouldBe` "Submitting to WaniKani… 0/80"

    it "says what it is doing after the last review" $
      Tui.submitProgressText t0
        (stepAll (Tui.startSubmitProgress 2) (replicate 2 Tui.ReviewPosted))
        `shouldBe` "Submitting to WaniKani… 2/2 · refreshing review count"

  describe "formatAccuracy" $ do
    it "is Nothing with no items" $
      Tui.formatAccuracy 0 0 `shouldBe` Nothing

    it "is the share of items that came out clean" $
      Tui.formatAccuracy 17 3 `shouldBe` Just "85.0%  (17/20 items)"

    it "shows a clean session as 100%" $
      Tui.formatAccuracy 12 0 `shouldBe` Just "100.0%  (12/12 items)"

    it "shows a session with nothing clean as 0%" $
      Tui.formatAccuracy 0 3 `shouldBe` Just "0.0%  (0/3 items)"

  describe "accuracyBand" $ do
    it "is good from 80%" $ do
      Tui.accuracyBand 1.0  `shouldBe` Tui.AccGood
      Tui.accuracyBand 0.8  `shouldBe` Tui.AccGood

    it "is fair from 60% up to 80%" $ do
      Tui.accuracyBand 0.79 `shouldBe` Tui.AccFair
      Tui.accuracyBand 0.6  `shouldBe` Tui.AccFair

    it "is poor below 60%" $ do
      Tui.accuracyBand 0.59 `shouldBe` Tui.AccPoor
      Tui.accuracyBand 0.0  `shouldBe` Tui.AccPoor

    it "puts an exact 4-in-5 session on the good side of the boundary" $
      fmap Tui.accuracyBand (Tui.accuracyShare 16 4) `shouldBe` Just Tui.AccGood

    it "puts an exact 3-in-5 session on the fair side of the boundary" $
      fmap Tui.accuracyBand (Tui.accuracyShare 12 8) `shouldBe` Just Tui.AccFair

  describe "sessionItemTally" $ do
    it "is empty before anything has been reviewed" $
      Tui.sessionItemTally (stateWith M.empty M.empty) `shouldBe` (0, 0)

    it "counts an item missed on either question as missed, once" $ do
      let prog = M.fromList
            [ (sid 1, Tui.initProgress kanjiSubj)
            , (sid 2, (Tui.initProgress kanjiSubj) { Tui.pMeaningWrong = 2 })
            , (sid 3, (Tui.initProgress vocabSubj) { Tui.pReadingWrong = 1 })
            ]
      Tui.sessionItemTally (stateWith prog M.empty) `shouldBe` (1, 2)
  describe "freezeClock / chargeTime" $ do
    let t0' = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)
        at n = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime n)
        base = stateWith M.empty M.empty

    it "stops the clock when the queue is empty" $
      Tui.stSessionEnd (Tui.freezeClock (at 30) (withQueue [] base))
        `shouldBe` Just (at 30)

    it "leaves the clock running while questions remain" $
      Tui.stSessionEnd (Tui.freezeClock (at 30) (withQueue [mkQ kanjiSubj Tui.QMeaning] base))
        `shouldBe` Nothing

    it "keeps the first stop time once stopped" $
      let st1 = Tui.freezeClock (at 30) base
          st2 = Tui.freezeClock (at 90) st1
      in Tui.stSessionEnd st2 `shouldBe` Just (at 30)

    it "reports elapsed time as of the stop, not the ticking clock" $
      let st' = (Tui.freezeClock (at 30) base) { Tui.stClock = at 300 }
      in Tui.sessionElapsed st' `shouldBe` "00:30"

    it "charges the interval to the item that was on screen" $
      let st' = Tui.chargeTime (Just (sid 1)) (at 12) base { Tui.stLastSample = t0' }
      in Tui.subjectTime st' (sid 1) `shouldBe` 12

    it "accumulates across a subject's later appearances" $
      let st1 = Tui.chargeTime (Just (sid 1)) (at 12) base
          st2 = Tui.chargeTime (Just (sid 1)) (at 20) st1
      in Tui.subjectTime st2 (sid 1) `shouldBe` 20

    it "drops the interval when no question is on screen" $
      let st' = Tui.chargeTime Nothing (at 12) base
      in (M.null (Tui.stSubjTime st'), Tui.stLastSample st') `shouldBe` (True, at 12)
