{-# LANGUAGE OverloadedStrings #-}

module TuiSpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Vector as Vec
import qualified Brick.Widgets.List as L
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime)
import Data.Time.LocalTime (utc)

import qualified Api
import qualified SubmitWorker as SW
import qualified Tui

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
  }

mkQ :: Api.Subject -> Tui.QKind -> Tui.Q
mkQ s k = Tui.Q { Tui.qSubject = s, Tui.qKind = k }

-- Bare AppState with only progress/subjToAsg populated (for mkSubmissions)
stateWith :: M.Map Api.SubjectId Tui.Progress -> M.Map Api.SubjectId Api.Assignment -> Tui.AppState
stateWith prog subjToAsg = Tui.AppState
  { Tui.stQueue        = []
  , Tui.stQueueWidget  = L.list Tui.QueueList (Vec.fromList []) 1
  , Tui.stInput        = ""
  , Tui.stProgress     = prog
  , Tui.stSubjToAsg    = subjToAsg
  , Tui.stRequeueAfter = 7
  , Tui.stCorrect      = 0
  , Tui.stWrong        = 0
  , Tui.stOverridden   = 0
  , Tui.stMode         = Tui.Normal
  , Tui.stBanner       = Nothing
  , Tui.stError        = Nothing
  , Tui.stNotice       = Nothing
  , Tui.stHasMore      = False
  , Tui.stWantsMore    = False
  , Tui.stAudioPlayer   = Nothing
  , Tui.stSubmitDetails = []
  , Tui.stOverlay       = Tui.NoOverlay
  , Tui.stAllSubjects   = M.empty
  , Tui.stUser          = Api.User { Api.userUsername = "test", Api.userLevel = 1, Api.userProfileUrl = "" }
  , Tui.stSummary       = Api.Summary { Api.summaryReviews = [] }
  , Tui.stNow           = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)
  , Tui.stTZ            = utc
  , Tui.stSessionStart  = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)
  , Tui.stClock         = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)
  , Tui.stSessionEnd    = Nothing
  , Tui.stLastSample    = UTCTime (fromGregorian 2024 1 1) (secondsToDiffTime 0)
  , Tui.stSubjTime      = M.empty
  , Tui.stSubmitChan    = error "stSubmitChan: not used in pure tests"
  , Tui.stLastCompleted = Nothing
  , Tui.stPriorWrong    = M.empty
  , Tui.stAudioAutoplay = False
  , Tui.stAutoplayed    = S.empty
  , Tui.stPracticeOnly  = False
  , Tui.stSubmitProgress = Nothing
  , Tui.stSubmitAttempted = True
  , Tui.stSubmitAsYouGo = False
  , Tui.stEnqueued      = S.empty
  , Tui.stSync          = SW.emptySnapshot
  , Tui.stSyncLines     = M.empty
  , Tui.stSubmitPartial = False
  }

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
  (stateWith (M.fromList [ (Api.subjId s, Tui.initProgress s) | s <- map Tui.qSubject qs ]) M.empty)
    { Tui.stQueue        = qs
    , Tui.stQueueWidget  = L.list Tui.QueueList (Vec.fromList qs) 1
    , Tui.stRequeueAfter = requeueAfter
    }

-- | What the person does with the question in front of them.
answerWith :: T.Text -> Tui.AppState -> Tui.AppState
answerWith txt st = onCurrent (\q -> Tui.submitAnswer q txt) st

override, acceptMiss, defer :: Tui.AppState -> Tui.AppState
override   = onCurrent Tui.advanceOverride
acceptMiss = onCurrent Tui.requeueWrong
defer      = onCurrent Tui.requeueOnly

onCurrent :: (Tui.Q -> Tui.AppState -> Tui.AppState) -> Tui.AppState -> Tui.AppState
onCurrent f st = maybe st (\q -> f q st) (Tui.currentQuestion st)

-- | Where the quiz stands, as the person would describe it.
data Standing = Asking | ShowingWrong T.Text [String] | Saying T.Text | AllDone
  deriving (Show, Eq)

standing :: Tui.AppState -> Standing
standing st = case Tui.stMode st of
  _ | null (Tui.stQueue st) -> AllDone
  Tui.WrongAnswer given accepted -> ShowingWrong given accepted
  Tui.Feedback msg               -> Saying msg
  _                              -> Asking

-- | The questions still to come, as (subject, kind).
upcoming :: Tui.AppState -> [(Api.SubjectId, Tui.QKind)]
upcoming st = [ (Api.subjId (Tui.qSubject q), Tui.qKind q) | q <- Tui.stQueue st ]

progressOf :: Api.SubjectId -> Tui.AppState -> Tui.Progress
progressOf s st = Tui.stProgress st M.! s

-- | Answers counted (correct, wrong, overridden).
tallies :: Tui.AppState -> (Int, Int, Int)
tallies st = (Tui.stCorrect st, Tui.stWrong st, Tui.stOverridden st)

typed :: Tui.AppState -> T.Text
typed = Tui.stInput

typing :: T.Text -> Tui.AppState -> Tui.AppState
typing txt st = st { Tui.stInput = txt }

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
      Tui.recordableWrongCounts stAfter { Tui.stSubmitAttempted = True }
        `shouldBe` Just [(sid 1, 2, 1)]

    it "records nothing (Nothing) when abandoned before submitting" $
      Tui.recordableWrongCounts stAfter { Tui.stSubmitAttempted = False }
        `shouldBe` Nothing

    it "still reports the raw session counts regardless of submission" $
      Tui.sessionWrongCounts stAfter { Tui.stSubmitAttempted = False }
        `shouldBe` [(sid 1, 2, 1)]

    -- Distinct from abandonment: a completed round with no misses is
    -- 'Just []', which still lets applyPracticeSession graduate its subjects.
    it "records an empty (Just []) completed round when nothing was missed" $
      Tui.recordableWrongCounts
        (stateWith (M.fromList [ (sid 1, Tui.Progress True True True 0 0) ]) M.empty)
          { Tui.stSubmitAttempted = True } `shouldBe` Just []

    -- With submit_as_you_go a session abandoned part-way has still handed
    -- over the items completed so far. Those are recorded on WaniKani and do
    -- not come back, so their misses have to be counted now or never.
    describe "abandoned after some reviews were handed over" $ do
      let prog = M.fromList
            [ (sid 1, Tui.Progress True True True 2 1)    -- completed, sent
            , (sid 3, Tui.Progress True True False 1 0)   -- half answered
            ]
          st = (stateWith prog M.empty)
                 { Tui.stSubmitAttempted = False, Tui.stEnqueued = S.fromList [sid 1] }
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
               { Tui.stSubmitDetails = [(aid 1, "日  correct (not sent yet)"), (aid 2, "一  correct → Guru")] }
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
      Tui.submitProgressText t0
        <$> Tui.stSubmitProgress
              (Tui.applySync (snap, M.empty) st { Tui.stSubmitProgress = Just (Tui.startSubmitProgress 80) })
        `shouldBe` Just "Submitting to WaniKani… 0/80 · rate limit, resuming in 40s"
    it "leaves the banner alone when no submission is showing" $
      Tui.stSubmitProgress (Tui.applySync (snap, M.empty) st) `shouldBe` Nothing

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
        Tui.stLastCompleted st `shouldBe` Just kM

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
        synonymsInQueue x = [ Api.subjUserSynonyms (Tui.qSubject q) | q <- Tui.stQueue x ]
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

  describe "requeueOnly" $ do
    let q0   = mkQ kanjiSubj Tui.QMeaning
        qs   = map (\n -> mkQ (kanjiSubj { Api.subjId = sid n }) Tui.QMeaning) [2..4]
        st0  = (stateWith (M.singleton (sid 1) (Tui.initProgress kanjiSubj)) M.empty)
                 { Tui.stQueue        = q0 : qs
                 , Tui.stQueueWidget  = L.list Tui.QueueList (Vec.fromList (q0 : qs)) 1
                 , Tui.stRequeueAfter = 2
                 , Tui.stWrong        = 0
                 }

    it "does not increment wrong count" $ do
      let st' = Tui.requeueOnly q0 st0
      Tui.stWrong st' `shouldBe` 0

    it "does not increment pMeaningWrong" $ do
      let st' = Tui.requeueOnly q0 st0
      Tui.pMeaningWrong (Tui.stProgress st' M.! sid 1) `shouldBe` 0

    it "removes item from front of queue" $ do
      let st' = Tui.requeueOnly q0 st0
      Api.subjId (Tui.qSubject (head (Tui.stQueue st'))) `shouldBe` sid 2

    it "reinserts item at requeue position" $ do
      let st' = Tui.requeueOnly q0 st0
      map (Api.subjId . Tui.qSubject) (Tui.stQueue st') `shouldBe` map sid [2, 3, 1, 4]

    it "clears input" $ do
      let st' = Tui.requeueOnly q0 st0 { Tui.stInput = "foo" }
      Tui.stInput st' `shouldBe` ""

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
      Tui.stSessionEnd (Tui.freezeClock (at 30) base { Tui.stQueue = [] })
        `shouldBe` Just (at 30)

    it "leaves the clock running while questions remain" $
      Tui.stSessionEnd (Tui.freezeClock (at 30) base { Tui.stQueue = [mkQ kanjiSubj Tui.QMeaning] })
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
