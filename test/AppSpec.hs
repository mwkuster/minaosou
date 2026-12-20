{-# LANGUAGE OverloadedStrings #-}

-- | The application's pure parts: what Home lists, the Forecast screen's
-- pace, and editing a setting.
module AppSpec (spec) where

import Test.Hspec

import qualified Api
import qualified App.State as S
import qualified Config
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

  describe "the Forecast screen's pace" $ do
    it "steps up from the measured pace, rounded" $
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
      it "is not switchable when it is a number" $
        fmap snd (S.toggleField sf0) `shouldBe` Nothing

    it "goes back to the default by removing the key" $
      snd (S.resetField sf0) `shouldBe` ("batch_size", Nothing)

  describe "keys" $ do
    it "has help for every screen one can land on outside a session" $
      [ k | k <- [S.KHome, S.KLoading, S.KSchedule, S.KForecast, S.KSettings, S.KNotice], null (S.keysFor k) ]
        `shouldBe` []
    it "lists on Home the key for every entry" $
      [ [S.entryKey e] | e <- S.homeEntries ]
        `shouldSatisfy` all (`elem` map (T.unpack . fst) (S.keysFor S.KHome))
