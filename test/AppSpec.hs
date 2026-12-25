{-# LANGUAGE OverloadedStrings #-}

-- | The application's pure parts: what Home lists and opens, the batch
-- sizes on it, the Forecast screen's pace, and editing a setting.
module AppSpec (spec) where

import Test.Hspec

import qualified Api
import qualified App.State as S
import qualified Config
import qualified Study
import qualified Data.Text as T

import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime)

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 12 20) (secondsToDiffTime 43200)

at :: Int -> UTCTime
at mins = addUTCTime (fromIntegral (mins * 60)) t0

bucket :: Int -> [Int] -> Api.ReviewBucket
bucket mins ids = Api.ReviewBucket (at mins) (map Api.SubjectId ids)

spec :: Spec
spec = describe "App" $ do

  describe "Home" $ do
    it "lists reviews first" $
      take 1 S.homeEntries `shouldBe` [S.EReviews]
    it "opens each entry with its own key" $
      map S.entryKey S.homeEntries `shouldBe` "rlpsfc"
    it "starts a round from the first three entries and opens a screen from the rest" $
      map S.entryTarget S.homeEntries `shouldBe`
        [ Left Study.ReviewsActivity, Left Study.LessonsActivity, Left Study.PracticeActivity
        , Right S.ScheduleScreen, Right S.ForecastScreen, Right S.SettingsScreen ]
    it "gives a batch size to the entries that start a round, and to no other" $
      [ e | e <- S.homeEntries, S.entryActivity e /= Nothing ]
        `shouldBe` [S.EReviews, S.ELessons, S.EPractice]
    it "calls an entry what its activity is called everywhere else" $
      map S.entryName S.homeEntries
        `shouldBe` ["Reviews", "Lessons", "Leech practice", "Schedule", "Forecast", "Settings"]
    it "moves the selection one entry at a time and stops at the ends" $ do
      S.moveEntry 1 S.EReviews `shouldBe` S.ELessons
      S.moveEntry (-1) S.EReviews `shouldBe` S.EReviews
      S.moveEntry 1 S.ESettings `shouldBe` S.ESettings
      S.moveEntry (-1) S.ESettings `shouldBe` S.EForecast
    it "has something to say when an activity has nothing to do" $
      map S.nothingToDo [Study.ReviewsActivity, Study.LessonsActivity, Study.PracticeActivity]
        `shouldBe` [ "No reviews available right now.", "No lessons available right now."
                   , "No leeches to practise." ]

    describe "its counts" $ do
      let summary = Api.Summary
            { Api.summaryReviews = [bucket (-30) [1, 2], bucket 0 [3], bucket 95 [4, 5], bucket 40 []]
            , Api.summaryLessons = map Api.SubjectId [10, 11, 12] }
          c = S.homeCounts t0 summary 4
      it "counts the reviews due now" $
        S.hcReviewsNow c `shouldBe` 3
      it "says exactly when the next ones come, and how many" $
        S.hcNextReviews c `shouldBe` Just (at 95, 2)
      it "counts the lessons waiting" $
        S.hcLessons c `shouldBe` 3
      it "passes the leech count on" $
        S.hcLeeches c `shouldBe` 4
      it "has no next reviews when none are scheduled" $
        S.hcNextReviews (S.homeCounts t0 summary { Api.summaryReviews = [bucket 0 [1]] } 0) `shouldBe` Nothing

  describe "batch sizes on Home" $ do
    let settings = Study.homeSettings (Config.parseConfig "batch_size=30\n")
        reviews  = Study.ReviewsActivity
        lessons  = Study.LessonsActivity
        practice = Study.PracticeActivity
        bs0 = S.batchSizes settings 5
        typed :: Study.Activity -> String -> S.BatchSizes
        typed act cs = foldl (flip (S.typeBatchDigit act)) bs0 cs
    it "starts from the settings" $
      map (`S.batchOf` bs0) [reviews, lessons, practice] `shouldBe` [30, 5, 30]
    it "shows a review batch of all that are due as \"all\"" $ do
      let allDue = S.batchSizes settings { Study.sBatchSize = Study.allItems } 5
      S.batchOf reviews allDue `shouldBe` 0
      S.batchShown reviews 0 `shouldBe` "all"
      S.batchShown practice 0 `shouldBe` "all"
    it "never shows a lesson batch as \"all\"" $
      S.batchShown lessons 0 `shouldBe` "0"
    it "replaces the number with the first digit typed, then appends" $ do
      S.batchOf reviews (typed reviews "1") `shouldBe` 1
      S.batchOf reviews (typed reviews "15") `shouldBe` 15
    it "starts afresh once typing has stopped" $
      S.batchOf reviews (S.typeBatchDigit reviews '8' (S.stopTyping (typed reviews "15"))) `shouldBe` 8
    it "only changes the activity it is typed for" $ do
      S.batchOf lessons (typed reviews "12") `shouldBe` 5
      S.batchOf practice (typed reviews "12") `shouldBe` 30
    it "takes no more than three digits" $
      S.batchOf reviews (typed reviews "12345") `shouldBe` 999
    it "ignores what is not a digit" $
      S.typeBatchDigit reviews 'x' bs0 `shouldBe` bs0
    it "steps by one, never below one lesson or below \"all\"" $ do
      S.batchOf lessons (S.stepBatch 1 lessons bs0) `shouldBe` 6
      S.batchOf lessons (iterate (S.stepBatch (-1) lessons) bs0 !! 10) `shouldBe` 1
      S.batchOf reviews (iterate (S.stepBatch (-1) reviews) bs0 !! 40) `shouldBe` 0
    it "turns a lesson size typed down to nothing into one" $
      S.batchOf lessons (S.stopTyping (S.eraseBatchDigit lessons bs0)) `shouldBe` 1
    it "gives the round its size, and leaves the settings otherwise alone" $ do
      let bs = typed lessons "3"
      Study.sLessonBatch (S.applyBatch lessons bs settings) `shouldBe` Just 3
      Study.sBatchSize (S.applyBatch lessons bs settings) `shouldBe` 30
      Study.sBatchSize (S.applyBatch reviews (typed reviews "0") settings) `shouldBe` Study.allItems
    it "gives practice its own size, not the one typed for reviews" $ do
      let bs = typed reviews "7"
      Study.sBatchSize (S.applyBatch practice bs settings) `shouldBe` 30
      Study.sBatchSize (S.applyBatch practice (typed practice "4") settings) `shouldBe` 4
    it "never starts a lesson round of nothing" $
      Study.sLessonBatch (S.applyBatch lessons (S.eraseBatchDigit lessons bs0) settings) `shouldBe` Just 1

  describe "the Forecast screen's pace" $ do
    it "steps up from the pace shown, rounded" $
      S.stepPace 1 3.6 Nothing `shouldBe` Just 5
    it "steps from the pace already chosen" $
      S.stepPace (-1) 3.6 (Just 9) `shouldBe` Just 8
    it "never goes below one lesson a day" $ do
      S.stepPace (-1) 0.2 Nothing `shouldBe` Just 1
      S.stepPace (-1) 3 (Just 1) `shouldBe` Just 1

  describe "Settings" $ do
    let cfg  = Config.parseConfig "token=secret\nbatch_size=10\naudio_autoplay=true\n"
        sf0  = S.settingsForm cfg
        keyOf sf = S.fKey (S.sfFields sf !! S.sfSel sf)
        selectKey k sf = head [ sf { S.sfSel = i } | (i, f) <- zip [0 ..] (S.sfFields sf), S.fKey f == k ]

    it "lets the read-aloud command be set, and shows when there is none" $ do
      let f = S.sfFields (selectKey "tts_command" sf0) !! S.sfSel (selectKey "tts_command" sf0)
      S.fieldShown f `shouldBe` "nothing (default)"
    it "never shows the token" $
      map S.fKey (S.sfFields sf0) `shouldNotContain` ["token"]
    it "shows a value the file sets as it is" $
      S.fieldShown (head (S.sfFields sf0)) `shouldBe` "10"
    it "says when a default applies" $
      S.fieldShown (S.sfFields (selectKey "requeue_after" sf0) !! S.sfSel (selectKey "requeue_after" sf0))
        `shouldBe` "7 (default)"
    it "moves the selection within the list" $ do
      keyOf (S.selectField (-1) sf0) `shouldBe` "batch_size"
      keyOf (S.selectField 100 sf0) `shouldBe` "tts_command"

    describe "typing a number" $ do
      let typed :: String -> S.SettingsForm
          typed s = foldl (flip S.typeChar) (S.beginEdit sf0) s
      it "starts from the current value" $
        S.sfEdit (S.beginEdit sf0) `shouldBe` Just "10"
      it "writes the new value" $
        fmap snd (S.confirmEdit (typed "5")) `shouldBe` Right ("batch_size", Just "105")
      it "refuses what is not a whole number, and keeps editing" $ do
        S.confirmEdit (typed "x") `shouldBe` Left "Reviews per batch has to be a whole number"
      it "removes the key when emptied, so the default applies" $ do
        let emptied = S.backspace (S.backspace (S.beginEdit sf0))
        fmap snd (S.confirmEdit emptied) `shouldBe` Right ("batch_size", Nothing)
      it "can be abandoned" $
        S.sfEdit (S.cancelEdit (typed "5")) `shouldBe` Nothing
      it "ignores the arrows while typing" $
        S.sfSel (S.selectField 1 (typed "5")) `shouldBe` 0

    describe "a yes/no setting" $ do
      let autoplay = selectKey "audio_autoplay" sf0
          asYouGo  = selectKey "submit_as_you_go" sf0
      it "is switched, not typed" $ do
        S.sfEdit (S.beginEdit autoplay) `shouldBe` Nothing
        fmap snd (S.toggleField autoplay) `shouldBe` Just ("audio_autoplay", Just "false")
      it "switches from its default when the file does not set it" $
        fmap snd (S.toggleField asYouGo) `shouldBe` Just ("submit_as_you_go", Just "false")
      -- The default used to be read off the text the screen shows for it.
      it "takes that default from the settings themselves, whatever the screen calls it" $ do
        let field sf = S.sfFields sf !! S.sfSel sf
            unset    = S.sfFields (S.settingsForm (Config.parseConfig ""))
        S.fType (field asYouGo) `shouldBe` S.BoolField Config.defaultSubmitAsYouGo
        [ S.fType f | f <- unset, S.fKey f == "audio_autoplay" ]
          `shouldBe` [S.BoolField Config.defaultAudioAutoplay]
      it "shows an unset one as its default says" $ do
        let shown k = [ S.fieldShown f | f <- S.sfFields (S.settingsForm (Config.parseConfig "")), S.fKey f == k ]
        shown "submit_as_you_go" `shouldBe` ["yes (default)"]
        shown "audio_autoplay" `shouldBe` ["no (default)"]
      it "shows a set one as yes or no" $
        S.fieldShown (S.sfFields autoplay !! S.sfSel autoplay) `shouldBe` "yes"
      it "switches back and forth" $ do
        let Just (once, _) = S.toggleField asYouGo
        fmap snd (S.toggleField once) `shouldBe` Just ("submit_as_you_go", Just "true")
      it "is not switchable when it is a number" $
        fmap snd (S.toggleField sf0) `shouldBe` Nothing

    it "goes back to the default by removing the key" $
      snd (S.resetField sf0) `shouldBe` ("batch_size", Nothing)

  describe "keys" $ do
    it "has help for every screen" $
      [ s | s <- [ S.HomeScreen, S.LoadingScreen 1 Study.ReviewsActivity, S.ScheduleScreen
                 , S.ForecastScreen, S.SettingsScreen, S.NoticeScreen "" ]
          , null (S.keysFor s) ]
        `shouldBe` []
    it "lists on Home the key for every entry" $
      [ [S.entryKey e] | e <- S.homeEntries ]
        `shouldSatisfy` all (`elem` map (T.unpack . fst) (S.keysFor S.HomeScreen))

  describe "the loading screen" $
    -- The answer to an earlier request must not open a session on a later
    -- request's screen, even for the same activity.
    it "is a different screen for each request" $
      S.LoadingScreen 1 Study.ReviewsActivity `shouldNotBe` S.LoadingScreen 2 Study.ReviewsActivity
