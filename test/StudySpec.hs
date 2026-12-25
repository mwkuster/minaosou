{-# LANGUAGE OverloadedStrings #-}

-- | The parts of the study flow that are decisions rather than I/O: which
-- settings win, and how a batch's outcome is put into words. They lived in
-- @main@ until now, where no test could reach them.
module StudySpec (spec) where

import Test.Hspec
import qualified Data.Map.Strict as M

import qualified Api
import qualified Cli
import qualified Config
import qualified Study
import qualified SubmitWorker as SW
import qualified Tui

subject :: Api.Subject
subject = Api.Subject
  { Api.subjId              = Api.SubjectId 1
  , Api.subjType            = Api.Kanji
  , Api.subjLevel           = 1
  , Api.subjChars           = Just "日"
  , Api.subjMeanings        = ["Sun", "Day"]
  , Api.subjReadings        = ["にち"]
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

spec :: Spec
spec = describe "Study" $ do

  describe "settings for a review session" $ do
    let noOptions = Cli.StudyOpts Nothing Nothing False
        settings cfg opts = Study.reviewSettings (Config.parseConfig cfg) opts

    it "falls back to the defaults" $
      settings "" noOptions `shouldBe` Study.Settings
        { Study.sBatchSize     = Config.defaultBatchSize
        , Study.sRequeueAfter  = Config.defaultRequeueAfter
        , Study.sAudioPlayer   = Nothing
        , Study.sAudioAutoplay = False
        , Study.sDelivery      = Tui.AsCompleted
        , Study.sLessonBatch   = Nothing
        , Study.sTtsCommand    = Nothing
        }

    it "takes what the config file says" $
      settings "batch_size=5\nrequeue_after=3\naudio_player=mpv --really-quiet\naudio_autoplay=true\n" noOptions
        `shouldBe` Study.Settings 5 3 (Just "mpv --really-quiet") True Tui.AsCompleted Nothing Nothing

    it "lets the command line override the config file" $ do
      let s = settings "batch_size=5\nrequeue_after=3\n" (Cli.StudyOpts (Just 20) (Just 4) False)
      (Study.sBatchSize s, Study.sRequeueAfter s) `shouldBe` (20, 4)

    it "reads a batch size of 0 as no limit, wherever it was set" $ do
      Study.sBatchSize (settings "batch_size=0\n" noOptions) `shouldBe` maxBound
      Study.sBatchSize (settings "batch_size=5\n" (Cli.StudyOpts (Just 0) Nothing False)) `shouldBe` maxBound

    it "sends reviews as they are completed unless the config says otherwise" $
      Study.sDelivery (settings "" noOptions) `shouldBe` Tui.AsCompleted

    it "sends them all at the end when the config turns it off" $
      Study.sDelivery (settings "submit_as_you_go=false\n" noOptions) `shouldBe` Tui.AtEnd

    it "sends reviews as they are completed when the flag asks for it, whatever the config" $
      Study.sDelivery (settings "submit_as_you_go=false\n" (Cli.StudyOpts Nothing Nothing True)) `shouldBe` Tui.AsCompleted

  describe "settings for a run that starts on Home" $ do
    it "are the config file's, with nothing to overrule it" $
      Study.homeSettings (Config.parseConfig "batch_size=5\nsubmit_as_you_go=false\n")
        `shouldBe` Study.reviewSettings (Config.parseConfig "batch_size=5\nsubmit_as_you_go=false\n")
                                        Cli.noStudyOpts
    it "take the yes/no defaults from where the Settings screen takes them" $ do
      let s = Study.homeSettings (Config.parseConfig "")
      (Study.sDelivery s == Tui.AsCompleted, Study.sAudioAutoplay s)
        `shouldBe` (Config.defaultSubmitAsYouGo, Config.defaultAudioAutoplay)

  describe "a batch size of \"all there are\"" $ do
    it "is written as 0" $
      (Study.batchLimit 0, Study.batchWritten Study.allItems) `shouldBe` (Study.allItems, 0)
    it "leaves any other size as it is, both ways" $
      map (Study.batchWritten . Study.batchLimit) [1, 10, 999] `shouldBe` [1, 10, 999]

  it "takes the read-aloud command from the config" $
    Study.sTtsCommand (Study.reviewSettings (Config.parseConfig "tts_command=~/bin/say -v 3\n")
                                            (Cli.StudyOpts Nothing Nothing False))
      `shouldBe` Just "~/bin/say -v 3"

  describe "settings for leech practice" $ do
    let settings = Study.practiceSettings . Config.parseConfig
    it "uses the config's batch size and requeue distance" $ do
      let s = settings "batch_size=4\nrequeue_after=2\n"
      (Study.sBatchSize s, Study.sRequeueAfter s) `shouldBe` (4, 2)
    -- Nothing from a practice round goes to WaniKani, in any mode.
    it "never sends anything as it goes" $
      Study.sDelivery (settings "submit_as_you_go=true\n") `shouldBe` Tui.AtEnd

  describe "settings for lessons" $ do
    let settings cfg n = Study.lessonSettings (Config.parseConfig cfg) (Cli.LessonsOpts n)
    it "leaves the batch size to the WaniKani setting when nothing says otherwise" $
      Study.sLessonBatch (settings "" Nothing) `shouldBe` Nothing
    it "takes the config file's" $
      Study.sLessonBatch (settings "lesson_batch_size=3\n" Nothing) `shouldBe` Just 3
    it "lets --count override it" $
      Study.sLessonBatch (settings "lesson_batch_size=3\n" (Just 8)) `shouldBe` Just 8
    -- The review batch size is a different thing.
    it "does not take the review batch size for it" $
      Study.sLessonBatch (settings "batch_size=20\n" Nothing) `shouldBe` Nothing

  describe "choosing lessons" $ do
    let subj n lvl pos = subject { Api.subjId = Api.SubjectId n, Api.subjLevel = lvl, Api.subjLessonPosition = pos }
        ids = map (Api.unSubjectId . Api.subjId)
    it "takes the first ones in WaniKani's order" $
      ids (Study.chooseLessons 2 [subj 1 5 3, subj 2 4 9, subj 3 5 1, subj 4 4 2]) `shouldBe` [4, 2]
    it "takes what there is when fewer are waiting" $
      ids (Study.chooseLessons 10 [subj 1 5 3]) `shouldBe` [1]

  describe "the leech practice queue" $ do
    let ids = map Api.SubjectId
    it "takes a batch's worth from the front, and says that more follow" $
      Study.practiceRound 2 (ids [1, 2, 3]) `shouldBe` (ids [1, 2], True)
    it "says when the round is the last" $
      Study.practiceRound 5 (ids [1, 2, 3]) `shouldBe` (ids [1, 2, 3], False)
    it "has no round when nothing is queued" $
      Study.practiceRound 5 [] `shouldBe` ([], False)
    it "moves on once a round is finished" $
      Study.afterPracticeRound True (ids [1, 2]) (Just (ids [1, 2, 3])) `shouldBe` Just (ids [3])
    -- Preparing a round used to take it off the queue, so one prepared and
    -- never finished -- Esc while it was loading -- was lost for the run.
    it "keeps a round that was not finished at the front" $
      Study.afterPracticeRound False (ids [1, 2]) (Just (ids [1, 2, 3])) `shouldBe` Just (ids [1, 2, 3])
    it "gives the same round again until it is finished" $ do
      let queue = Just (ids [1, 2, 3])
          again = Study.afterPracticeRound False (ids [1, 2]) queue
      fmap (fst . Study.practiceRound 2) again `shouldBe` Just (ids [1, 2])
    -- A finished queue used to stay behind empty, and the next practice
    -- from Home said there were no leeches.
    it "forgets a queue with nothing left, so practice starts again from the history" $
      Study.afterPracticeRound True (ids [3]) (Just (ids [3])) `shouldBe` Nothing

  describe "the subjects a batch refers to" $ do
    let ids = map Api.SubjectId
        kanji = subject { Api.subjComponentIds = ids [10, 11], Api.subjAmalgamationIds = ids [20]
                        , Api.subjVisuallySimilarIds = ids [30] }
        vocab = subject { Api.subjId = Api.SubjectId 2, Api.subjType = Api.Vocabulary
                        , Api.subjComponentIds = ids [1, 10], Api.subjAmalgamationIds = ids [99] }
    it "are a kanji's components, the vocabulary using it and its look-alikes" $
      Study.referencedIds [kanji] `shouldBe` ids [10, 11, 20, 30]
    it "are only the components for anything that is not a kanji" $
      Study.referencedIds [vocab] `shouldBe` ids [1, 10]
    it "names each subject once across the batch" $
      Study.referencedIds [kanji, vocab] `shouldBe` ids [10, 11, 1, 20, 30]

  describe "a lesson's line on the Done screen" $ do
    let asg       = Api.Assignment { Api.asId = Api.AssignmentId 101, Api.asSubjectId = Api.SubjectId 1, Api.asSrsStage = Api.Initiate }
        asgToInfo = M.fromList [(Api.AssignmentId 101, (subject, asg))]
        line      = Study.fmtStart asgToInfo (Tui.Submission (Api.AssignmentId 101) 2 1)
    it "says the item is now in reviews, and leaves the quiz's misses out" $
      line (Just (SW.Delivered SW.Started)) `shouldBe` "日 (Sun)  started → Apprentice"
    it "says when it was learned but has not gone out yet" $
      line Nothing `shouldBe` "日 (Sun)  learned, not sent yet"
    it "says when WaniKani had already started it" $
      line (Just SW.AlreadyRecorded) `shouldBe` "日 (Sun)  already started on WaniKani"

  describe "summing up lessons" $
    it "says how many were started" $
      Study.submitSummary "Started" (Study.submitTally [Just (SW.Delivered SW.Started)]) `shouldBe` "Started 1"

  describe "summing up a submitted batch" $ do
    let guru      = SW.Delivered (SW.Reviewed (Api.ReviewResult Api.Guru 5))
        delivered = replicate 3 (Just guru)
        mixed     = [ Just guru, Just SW.AlreadyRecorded, Just (SW.Refused "HTTP 422")
                    , Just (SW.Dropped "HTTP 422"), Nothing, Nothing ]

    it "counts each outcome" $
      Study.submitTally mixed `shouldBe` Study.SubmitTally
        { Study.stDelivered = 1, Study.stAlready = 1, Study.stRefused = 1
        , Study.stDropped = 1, Study.stPending = 2 }

    it "says only how many went through when all did" $
      Study.submitSummary "Submitted" (Study.submitTally delivered) `shouldBe` "Submitted 3"

    it "says what became of the rest" $
      Study.submitSummary "Submitted" (Study.submitTally mixed) `shouldBe`
        "Submitted 1 (1 already recorded on WaniKani, 1 refused, kept for next run, \
        \1 refused again and dropped, 2 not sent yet -- saved, retrying)"

    it "does not count a review as pending once it has any outcome" $
      Study.stPending (Study.submitTally [Just (SW.Refused "x"), Just (SW.Dropped "x")]) `shouldBe` 0

  describe "a review's line on the Done screen" $ do
    let asg       = Api.Assignment { Api.asId = Api.AssignmentId 101, Api.asSubjectId = Api.SubjectId 1, Api.asSrsStage = Api.Apprentice }
        asgToInfo = M.fromList [(Api.AssignmentId 101, (subject, asg))]
        clean     = Tui.Submission (Api.AssignmentId 101) 0 0
        missed    = Tui.Submission (Api.AssignmentId 101) 1 2
        line      = Study.fmtSub asgToInfo
        guru      = SW.Delivered (SW.Reviewed (Api.ReviewResult Api.Guru 5))

    it "names the item, says it was correct and where it went" $
      line clean (Just guru) `shouldBe` "日 (Sun)  correct → Guru"
    it "says how it was missed" $
      line missed (Just guru) `shouldBe` "日 (Sun)  incorrect (m:1 r:2) → Guru"
    it "says when a review has not gone out yet" $
      line clean Nothing `shouldBe` "日 (Sun)  correct (not sent yet)"
    it "says when WaniKani already had it" $
      line clean (Just SW.AlreadyRecorded) `shouldBe` "日 (Sun)  correct (already recorded on WaniKani)"
    it "says why a review was refused" $
      line clean (Just (SW.Refused "HTTP 422")) `shouldBe` "日 (Sun)  correct (refused: HTTP 422)"
    it "says when a review was given up on, and that the item comes back" $
      line clean (Just (SW.Dropped "HTTP 422"))
        `shouldBe` "日 (Sun)  correct (refused again and dropped, will be asked again: HTTP 422)"
    it "falls back to the assignment number for an item it has no subject for" $
      Study.fmtSub M.empty clean Nothing `shouldBe` "assignment #101  correct (not sent yet)"
    it "has no destination to report for a practice round" $
      Study.fmtLeechPractice asgToInfo missed `shouldBe` "日 (Sun)  incorrect (m:1 r:2)"

  describe "subjLabel" $ do
    it "shows the characters with the first meaning" $
      Study.subjLabel subject `shouldBe` "日 (Sun)"
    it "shows the meaning alone for a radical that is only an image" $
      Study.subjLabel subject { Api.subjChars = Nothing } `shouldBe` "Sun"

  describe "applyStudyMaterials" $ do
    let material = Api.StudyMaterial (Api.StudyMaterialId 77) (Api.SubjectId 1) ["daytime"]
        other    = subject { Api.subjId = Api.SubjectId 2 }
        [a, b]   = Study.applyStudyMaterials (M.fromList [(Api.SubjectId 1, material)]) [subject, other]
    it "gives a subject its user synonyms and where they are stored" $
      (Api.subjUserSynonyms a, Api.subjStudyMaterialId a)
        `shouldBe` (["daytime"], Just (Api.StudyMaterialId 77))
    it "leaves a subject without study materials alone" $
      b `shouldBe` other
