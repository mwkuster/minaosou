{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Test.Hspec
import Control.Concurrent (threadDelay)
import Control.Exception
  ( ErrorCall(..), SomeException, AsyncException(ThreadKilled)
  , bracket, throwIO, toException, try )
import Data.Aeson (ToJSON, Value(..), decode, encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.ByteString.Lazy (ByteString)
import Data.Char (isDigit)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (UTCTime(..), addUTCTime, diffUTCTime, fromGregorian, getCurrentTime, secondsToDiffTime)
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.Internal as HCI
import qualified Network.HTTP.Req as Req
import Network.HTTP.Types (Status(..), http11)
import System.Directory
  ( createDirectoryIfMissing, doesFileExist, getPermissions, getTemporaryDirectory
  , removeDirectoryRecursive, setOwnerExecutable, setPermissions )
import System.FilePath ((</>))
import Data.Time.LocalTime (hoursToTimeZone, utc)
import qualified Romaji
import qualified Schedule
import qualified Speech
import qualified TuiSpec
import qualified AppSpec
import qualified SrsSpec
import qualified StudySpec
import qualified SubmitWorkerSpec
import qualified Config
import qualified History
import qualified ForecastCache
import qualified JsonStore
import qualified Util
import qualified Api
import qualified Outbox

main :: IO ()
main = hspec $ do
  TuiSpec.spec
  AppSpec.spec
  SrsSpec.spec
  StudySpec.spec
  SubmitWorkerSpec.spec
  configSpec
  apiSpec
  reviewSubmissionSpec
  historySpec
  forecastCacheSpec
  utilSpec
  jsonStoreSpec
  speechSpec
  scheduleSpec

  describe "groupDigits" $ do
    it "leaves a short number alone" $ Util.groupDigits 42 `shouldBe` "42"
    it "groups thousands" $ Util.groupDigits 1000 `shouldBe` "1,000"
    it "groups a six-figure count" $ Util.groupDigits 162668 `shouldBe` "162,668"
    it "groups an exact multiple of a thousand" $ Util.groupDigits 1000000 `shouldBe` "1,000,000"
    it "keeps the sign outside the grouping" $ Util.groupDigits (-1234) `shouldBe` "-1,234"

  -- `minaosou leeches` padded its first column by character count, so every
  -- kanji in a label pushed the rest of its row one cell to the right.
  describe "padRightWidth" $ do
    it "pads plain text to the width" $
      Util.padRightWidth 6 "abc" `shouldBe` "abc   "
    it "counts a kanji as the two cells it takes" $
      Util.padRightWidth 6 "日本" `shouldBe` "日本  "
    it "leaves text alone that is already too wide" $
      Util.padRightWidth 2 "日本" `shouldBe` "日本"

  describe "median" $ do
    it "has no answer for an empty list" $ Util.median [] `shouldBe` Nothing
    it "takes the middle of an odd-length list" $ Util.median [1, 5, 100] `shouldBe` Just 5
    it "averages the middle pair of an even-length list" $
      Util.median [1, 4, 6, 100] `shouldBe` Just 5

  describe "romajiToHiragana" $ do

    describe "basic vowels" $ do
      it "a → あ" $ Romaji.romajiToHiragana "a"  `shouldBe` "あ"
      it "i → い" $ Romaji.romajiToHiragana "i"  `shouldBe` "い"
      it "u → う" $ Romaji.romajiToHiragana "u"  `shouldBe` "う"
      it "e → え" $ Romaji.romajiToHiragana "e"  `shouldBe` "え"
      it "o → お" $ Romaji.romajiToHiragana "o"  `shouldBe` "お"

    describe "basic consonant+vowel" $ do
      it "ka → か" $ Romaji.romajiToHiragana "ka" `shouldBe` "か"
      it "ki → き" $ Romaji.romajiToHiragana "ki" `shouldBe` "き"
      it "sa → さ" $ Romaji.romajiToHiragana "sa" `shouldBe` "さ"
      it "ta → た" $ Romaji.romajiToHiragana "ta" `shouldBe` "た"
      it "na → な" $ Romaji.romajiToHiragana "na" `shouldBe` "な"
      it "ha → は" $ Romaji.romajiToHiragana "ha" `shouldBe` "は"
      it "ma → ま" $ Romaji.romajiToHiragana "ma" `shouldBe` "ま"
      it "ya → や" $ Romaji.romajiToHiragana "ya" `shouldBe` "や"
      it "ra → ら" $ Romaji.romajiToHiragana "ra" `shouldBe` "ら"
      it "wa → わ" $ Romaji.romajiToHiragana "wa" `shouldBe` "わ"

    describe "special spellings" $ do
      it "shi → し" $ Romaji.romajiToHiragana "shi" `shouldBe` "し"
      it "chi → ち" $ Romaji.romajiToHiragana "chi" `shouldBe` "ち"
      it "tsu → つ" $ Romaji.romajiToHiragana "tsu" `shouldBe` "つ"
      it "fu  → ふ" $ Romaji.romajiToHiragana "fu"  `shouldBe` "ふ"
      it "ji  → じ" $ Romaji.romajiToHiragana "ji"  `shouldBe` "じ"
      it "bu  → ぶ" $ Romaji.romajiToHiragana "bu"  `shouldBe` "ぶ"
      it "dzu → づ" $ Romaji.romajiToHiragana "dzu" `shouldBe` "づ"

    describe "palatalized sounds" $ do
      it "kya → きゃ" $ Romaji.romajiToHiragana "kya" `shouldBe` "きゃ"
      it "sha → しゃ" $ Romaji.romajiToHiragana "sha" `shouldBe` "しゃ"
      it "shu → しゅ" $ Romaji.romajiToHiragana "shu" `shouldBe` "しゅ"
      it "sho → しょ" $ Romaji.romajiToHiragana "sho" `shouldBe` "しょ"
      it "cha → ちゃ" $ Romaji.romajiToHiragana "cha" `shouldBe` "ちゃ"
      it "ryu → りゅ" $ Romaji.romajiToHiragana "ryu" `shouldBe` "りゅ"

    describe "ん (n)" $ do
      it "n' → ん"              $ Romaji.romajiToHiragana "n'"     `shouldBe` "ん"
      it "nn → ん (not んん)"   $ Romaji.romajiToHiragana "nn"     `shouldBe` "ん"
      it "trailing n → ん"      $ Romaji.romajiToHiragana "n"      `shouldBe` "ん"
      it "n before consonant"   $ Romaji.romajiToHiragana "nka"    `shouldBe` "んか"
      it "n before vowel stays" $ Romaji.romajiToHiragana "na"     `shouldBe` "な"
      it "denwa → でんわ"       $ Romaji.romajiToHiragana "denwa"  `shouldBe` "でんわ"
      it "n'a → んあ"           $ Romaji.romajiToHiragana "n'a"    `shouldBe` "んあ"
      it "shinnsei → しんせい"   $ Romaji.romajiToHiragana "shinnsei"    `shouldBe` "しんせい"

      -- wanakana / WaniKani convention: "nn" is a committed ん (both n's
      -- consumed), so a vowel after it stands alone rather than joining the
      -- second n into a な-row syllable.
      describe "nn consumes both n's (a following vowel stands alone)" $ do
        it "nna → んあ"            $ Romaji.romajiToHiragana "nna"    `shouldBe` "んあ"
        it "kanna → かんあ"        $ Romaji.romajiToHiragana "kanna"  `shouldBe` "かんあ"
        it "onna → おんあ"         $ Romaji.romajiToHiragana "onna"   `shouldBe` "おんあ"
        -- and the ways to actually get ん + な-row:
        it "on'na → おんな"        $ Romaji.romajiToHiragana "on'na"  `shouldBe` "おんな"
        it "onnna → おんな"        $ Romaji.romajiToHiragana "onnna"  `shouldBe` "おんな"
        -- 全員: "zennin" and "zen'in" now converge on ぜんいん
        it "zennin → ぜんいん"     $ Romaji.romajiToHiragana "zennin" `shouldBe` "ぜんいん"
        it "zen'in → ぜんいん"     $ Romaji.romajiToHiragana "zen'in" `shouldBe` "ぜんいん"

    describe "っ (small tsu / doubled consonant)" $ do
      it "kka → っか" $ Romaji.romajiToHiragana "kka"  `shouldBe` "っか"
      it "tte → って" $ Romaji.romajiToHiragana "tte"  `shouldBe` "って"
      it "ssh → っし" $ Romaji.romajiToHiragana "sshi" `shouldBe` "っし"
      it "pp  → っぱ" $ Romaji.romajiToHiragana "ppa"  `shouldBe` "っぱ"

    describe "multi-syllable words" $ do
      it "nihon → にほん"    $ Romaji.romajiToHiragana "nihon"    `shouldBe` "にほん"
      it "sakura → さくら"  $ Romaji.romajiToHiragana "sakura"   `shouldBe` "さくら"
      it "gakkou → がっこう" $ Romaji.romajiToHiragana "gakkou"  `shouldBe` "がっこう"
      it "macchi → まっち"  $ Romaji.romajiToHiragana "macchi"   `shouldBe` "まっち"
      it "chidimaru → ちぢまる"  $ Romaji.romajiToHiragana "chidimaru" `shouldBe` "ちぢまる"
      -- '-' is the chōonpu ー (炒飯 チャーハン, ラーメン)
      it "cha-han → ちゃーはん"  $ Romaji.romajiToHiragana "cha-han"   `shouldBe` "ちゃーはん"
      it "ra-men → らーめん"     $ Romaji.romajiToHiragana "ra-men"    `shouldBe` "らーめん"
      it "efferutou → えっふぇるとう" $ Romaji.romajiToHiragana "efferutou" `shouldBe` "えっふぇるとう"

    -- wanakana spellings; 'ti'/'tu' are ち/つ, like 'di'/'du'
    describe "extended kana (loanwords)" $ do
      it "fa fi fe fo → ふぁふぃふぇふぉ" $ Romaji.romajiToHiragana "fafifefo" `shouldBe` "ふぁふぃふぇふぉ"
      it "fyu → ふゅ"   $ Romaji.romajiToHiragana "fyu"     `shouldBe` "ふゅ"
      it "she → しぇ"   $ Romaji.romajiToHiragana "she"     `shouldBe` "しぇ"
      it "che → ちぇ"   $ Romaji.romajiToHiragana "che"     `shouldBe` "ちぇ"
      it "je → じぇ"    $ Romaji.romajiToHiragana "je"      `shouldBe` "じぇ"
      it "thi → てぃ"   $ Romaji.romajiToHiragana "thi"     `shouldBe` "てぃ"
      it "dhi → でぃ"   $ Romaji.romajiToHiragana "dhi"     `shouldBe` "でぃ"
      it "twu → とぅ"   $ Romaji.romajiToHiragana "twu"     `shouldBe` "とぅ"
      it "dwu → どぅ"   $ Romaji.romajiToHiragana "dwu"     `shouldBe` "どぅ"
      it "ti → ち"      $ Romaji.romajiToHiragana "ti"      `shouldBe` "ち"
      it "tu → つ"      $ Romaji.romajiToHiragana "tu"      `shouldBe` "つ"
      it "wi we → うぃうぇ" $ Romaji.romajiToHiragana "wiwe" `shouldBe` "うぃうぇ"
      it "va vi vu ve vo → ゔぁゔぃゔゔぇゔぉ" $ Romaji.romajiToHiragana "vavivuvevo" `shouldBe` "ゔぁゔぃゔゔぇゔぉ"
      it "paathi- → ぱあてぃー" $ Romaji.romajiToHiragana "paathi-" `shouldBe` "ぱあてぃー"
      it "cheekku → ちぇえっく" $ Romaji.romajiToHiragana "cheekku" `shouldBe` "ちぇえっく"
      it "vv doubles → っゔぁ" $ Romaji.romajiToHiragana "vva" `shouldBe` "っゔぁ"

    describe "case insensitivity" $ do
      it "KA → か" $ Romaji.romajiToHiragana "KA"  `shouldBe` "か"
      it "SHI → し" $ Romaji.romajiToHiragana "SHI" `shouldBe` "し"

  describe "romajiToHiraganaLive" $ do

    describe "complete input converts fully" $ do
      it "ka → か"  $ Romaji.romajiToHiraganaLive "ka"  `shouldBe` "か"
      it "shi → し" $ Romaji.romajiToHiraganaLive "shi" `shouldBe` "し"

    describe "pending suffix shown as-is" $ do
      it "k stays pending"  $ Romaji.romajiToHiraganaLive "k"  `shouldBe` "k"
      it "sh stays pending" $ Romaji.romajiToHiraganaLive "sh" `shouldBe` "sh"
      it "n stays pending"  $ Romaji.romajiToHiraganaLive "n"  `shouldBe` "n"
      it "th stays pending" $ Romaji.romajiToHiraganaLive "th" `shouldBe` "th"
      it "tw stays pending" $ Romaji.romajiToHiraganaLive "tw" `shouldBe` "tw"
      it "effe → えっふぇ" $ Romaji.romajiToHiraganaLive "effe" `shouldBe` "えっふぇ"

    describe "mixed converted + pending" $ do
      it "kak → か + k pending" $ Romaji.romajiToHiraganaLive "kak"  `shouldBe` "かk"
      it "kas → か + s pending" $ Romaji.romajiToHiraganaLive "kas"  `shouldBe` "かs"
      it "shan → しゃ + n pending" $ Romaji.romajiToHiraganaLive "shan" `shouldBe` "しゃn"
      it "shik → し + k pending"  $ Romaji.romajiToHiraganaLive "shik" `shouldBe` "しk"

    describe "nn handling" $ do
      it "nn alone → ん"   $ Romaji.romajiToHiraganaLive "nn"   `shouldBe` "ん"
      it "nna → んあ"      $ Romaji.romajiToHiraganaLive "nna"  `shouldBe` "んあ"
      it "kanna → かんあ"  $ Romaji.romajiToHiraganaLive "kanna" `shouldBe` "かんあ"
      -- Live keeps a trailing lone "n" pending (the user might still type
      -- "na", "ni", …), so mid-type "zennin" shows the last n as-is. It
      -- resolves to ん on submission -- see the romajiToHiragana "zennin →
      -- ぜんいん" case above, which is what checkAnswer/normReading use.
      it "zennin → ぜんい + pending n" $
        Romaji.romajiToHiraganaLive "zennin" `shouldBe` "ぜんいn"

    describe "っ (doubled consonant)" $ do
      it "kka → っか" $ Romaji.romajiToHiraganaLive "kka" `shouldBe` "っか"
      it "kk pending" $ Romaji.romajiToHiraganaLive "kk"  `shouldBe` "っk"

    -- '-' is the chōonpu ー. Live, the trailing lone n is still pending as
    -- everywhere else; it resolves to ん on submission -- see the
    -- romajiToHiragana "cha-han → ちゃーはん" case above.
    describe "ー (chōonpu)" $ do
      it "cha-han → ちゃーはn" $ Romaji.romajiToHiraganaLive "cha-han" `shouldBe` "ちゃーはn"
      it "ra-me → らーめ"      $ Romaji.romajiToHiraganaLive "ra-me"   `shouldBe` "らーめ"

--------------------------------------------------------------------------------
-- Config parsing tests
--------------------------------------------------------------------------------

configSpec :: Spec
configSpec = describe "parseConfig" $ do

  it "parses token" $
    Config.cfgToken (Config.parseConfig "token=abc123") `shouldBe` Just "abc123"

  it "parses batch_size" $
    Config.cfgBatchSize (Config.parseConfig "batch_size=5") `shouldBe` Just 5

  it "parses requeue_after" $
    Config.cfgRequeueAfter (Config.parseConfig "requeue_after=3") `shouldBe` Just 3

  it "parses audio_player with spaces in command" $
    Config.cfgAudioPlayer (Config.parseConfig "audio_player=mpv --really-quiet")
      `shouldBe` Just "mpv --really-quiet"

  it "ignores comment lines" $
    Config.cfgToken (Config.parseConfig "# this is a comment\ntoken=xyz") `shouldBe` Just "xyz"

  it "ignores blank lines" $
    Config.cfgToken (Config.parseConfig "\n\ntoken=abc\n\n") `shouldBe` Just "abc"

  it "returns Nothing for missing key" $
    Config.cfgToken (Config.parseConfig "") `shouldBe` Nothing

  it "returns Nothing for empty value" $
    Config.cfgToken (Config.parseConfig "token=") `shouldBe` Nothing

  it "returns Nothing for malformed int" $
    Config.cfgBatchSize (Config.parseConfig "batch_size=not_a_number") `shouldBe` Nothing

  it "trims whitespace around key and value" $
    Config.cfgToken (Config.parseConfig "  token  =  mytoken  ") `shouldBe` Just "mytoken"

  it "uses first occurrence when key appears twice" $
    Config.cfgToken (Config.parseConfig "token=first\ntoken=second") `shouldBe` Just "first"

  it "defaultBatchSize is 10" $
    Config.defaultBatchSize `shouldBe` 10

  it "defaultRequeueAfter is 7" $
    Config.defaultRequeueAfter `shouldBe` 7

  describe "audio_autoplay" $ do
    it "parses true" $
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=true") `shouldBe` Just True
    it "parses false" $
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=false") `shouldBe` Just False
    it "parses yes/no" $ do
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=yes") `shouldBe` Just True
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=no")  `shouldBe` Just False
    it "parses 1/0" $ do
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=1") `shouldBe` Just True
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=0") `shouldBe` Just False
    it "is case-insensitive" $
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=TRUE") `shouldBe` Just True
    it "is Nothing when absent" $
      Config.cfgAudioAutoplay (Config.parseConfig "") `shouldBe` Nothing
    it "is Nothing for an unrecognized value" $
      Config.cfgAudioAutoplay (Config.parseConfig "audio_autoplay=maybe") `shouldBe` Nothing

    describe "setConfigValues" $ do
      let file = "# my settings\ntoken=abc\n\nbatch_size=10\n# audio\naudio_player=mpv\n"
      it "replaces a value in place, keeping comments and order" $
        Config.setConfigValues [("batch_size", Just "20")] file
          `shouldBe` "# my settings\ntoken=abc\n\nbatch_size=20\n# audio\naudio_player=mpv\n"
      it "adds a key that is not there at the end" $
        Config.setConfigValues [("lesson_batch_size", Just "3")] file
          `shouldBe` file <> "lesson_batch_size=3\n"
      it "removes a key set to nothing" $
        Config.setConfigValues [("audio_player", Nothing)] file
          `shouldBe` "# my settings\ntoken=abc\n\nbatch_size=10\n# audio\n"
      it "does not touch a key that is only mentioned in a comment" $
        Config.setConfigValues [("batch_size", Just "5")] "# batch_size=99\n"
          `shouldBe` "# batch_size=99\nbatch_size=5\n"
      it "leaves keys it was not asked about, the token above all, alone" $
        Config.cfgToken (Config.parseConfig (Config.setConfigValues [("batch_size", Just "5")] file))
          `shouldBe` Just "abc"
      it "reads back what it wrote" $ do
        let cfg = Config.parseConfig (Config.setConfigValues
                    [("batch_size", Just "7"), ("submit_as_you_go", Just "false")] file)
        (Config.cfgBatchSize cfg, Config.cfgSubmitAsYouGo cfg) `shouldBe` (Just 7, Just False)

    it "parses submit_as_you_go" $
      Config.cfgSubmitAsYouGo (Config.parseConfig "submit_as_you_go=true") `shouldBe` Just True
    it "leaves submit_as_you_go unset when absent, so the default applies" $
      Config.cfgSubmitAsYouGo (Config.parseConfig "batch_size=5") `shouldBe` Nothing

--------------------------------------------------------------------------------
-- API JSON parsing tests
--------------------------------------------------------------------------------

apiSpec :: Spec
apiSpec = describe "Api JSON parsing" $ do

  describe "User" $ do
    let innerJson :: ByteString
        innerJson = "{\"username\":\"bob\",\"level\":5,\"profile_url\":\"https://example.com\"}"
    let envelopeJson :: ByteString
        envelopeJson = "{\"data\":{\"username\":\"bob\",\"level\":5,\"profile_url\":\"https://example.com\"}}"

    it "parses username" $
      fmap Api.userUsername (decode innerJson :: Maybe Api.User) `shouldBe` Just "bob"

    it "parses level" $
      fmap Api.userLevel (decode innerJson :: Maybe Api.User) `shouldBe` Just 5

    it "parses profile_url" $
      fmap Api.userProfileUrl (decode innerJson :: Maybe Api.User) `shouldBe` Just "https://example.com"

    it "fails on missing required field" $
      (decode "{\"username\":\"bob\"}" :: Maybe Api.User) `shouldBe` Nothing

    it "parses full API envelope via UserEnvelope" $
      fmap (Api.userUsername . Api.ueData) (decode envelopeJson :: Maybe Api.UserEnvelope)
        `shouldBe` Just "bob"

    it "UserEnvelope fails on missing data wrapper" $
      (decode innerJson :: Maybe Api.UserEnvelope) `shouldBe` Nothing

  describe "ReviewBucket" $ do
    let validJson :: ByteString
        validJson = "{\"available_at\":\"2024-01-01T00:00:00.000000Z\",\"subject_ids\":[1,2,3]}"

    it "parses subject_ids" $
      fmap Api.rbSubjectIds (decode validJson) `shouldBe` Just (map Api.SubjectId [1, 2, 3])

    it "fails on invalid available_at" $
      (decode "{\"available_at\":\"not-a-date\",\"subject_ids\":[]}" :: Maybe Api.ReviewBucket)
        `shouldBe` Nothing

  describe "PagedEnvelope" $ do
    let withNextUrl :: ByteString
        withNextUrl =
          "{\"data\":[1,2,3],\"pages\":{\"next_url\":\"https://api.wanikani.com/v2/assignments?page_after_id=3\",\"per_page\":500}}"
        withoutNextUrl :: ByteString
        withoutNextUrl =
          "{\"data\":[1,2,3],\"pages\":{\"next_url\":null,\"per_page\":500}}"
        noPagesKey :: ByteString
        noPagesKey = "{\"data\":[1,2,3]}"

    it "parses data" $
      fmap Api.peData (decode withNextUrl :: Maybe (Api.PagedEnvelope Int))
        `shouldBe` Just [1, 2, 3]

    it "parses a present next_url" $
      fmap Api.peNextUrl (decode withNextUrl :: Maybe (Api.PagedEnvelope Int))
        `shouldBe` Just (Just "https://api.wanikani.com/v2/assignments?page_after_id=3")

    it "parses a null next_url as Nothing" $
      fmap Api.peNextUrl (decode withoutNextUrl :: Maybe (Api.PagedEnvelope Int))
        `shouldBe` Just Nothing

    it "defaults to Nothing when the pages key itself is absent" $
      fmap Api.peNextUrl (decode noPagesKey :: Maybe (Api.PagedEnvelope Int))
        `shouldBe` Just Nothing

  describe "admitRequest (rate limiting)" $ do
    let t0 = UTCTime (fromGregorian 2026 7 22) (secondsToDiffTime 0)
        at secs = addUTCTime (fromIntegral (secs :: Int)) t0

    it "admits a request when the window is empty" $
      Api.admitRequest 3 t0 [] `shouldBe` Right [t0]

    it "records the new request at the front of the window" $
      Api.admitRequest 3 (at 1) [t0] `shouldBe` Right [at 1, t0]

    it "admits right up to the budget" $
      Api.admitRequest 3 (at 2) [at 1, t0] `shouldBe` Right [at 2, at 1, t0]

    -- A burst up to the budget must not be throttled: a normal batch of 30
    -- submissions should still go out at full speed.
    it "refuses once the budget is used up inside the window" $
      Api.admitRequest 3 (at 2) [at 1, at 1, t0]
        `shouldBe` Left 58   -- wait until the oldest (t0) ages out at t0+60

    -- At t0+60 the two t0+1 entries are still inside the window (59s old)
    -- but t0 itself is exactly 60s old and has aged out, freeing one slot.
    it "admits again once an old request has aged out of the window" $
      Api.admitRequest 3 (at 60) [at 1, at 1, t0]
        `shouldBe` Right [at 60, at 1, at 1]

    it "treats an exactly-60s-old request as outside the window" $
      Api.admitRequest 1 (at 60) [t0] `shouldBe` Right [at 60]

    it "still counts a 59s-old request as inside the window" $
      Api.admitRequest 1 (at 59) [t0] `shouldBe` Left 1

    it "drops aged-out entries rather than letting the window grow" $
      Api.admitRequest 3 (at 120) [at 59, t0] `shouldBe` Right [at 120]

    it "keeps a real budget's worth of headroom under WaniKani's 60/min" $
      Api.requestBudgetPerMinute `shouldSatisfy` (< 60)

  describe "Subject auxiliary_meanings" $ do
    let auxJson :: ByteString
        auxJson = "{\"id\":440,\"object\":\"kanji\",\"data\":{\"level\":1,\"characters\":\"\\u907F\",\
                  \\"meanings\":[{\"meaning\":\"Dodge\",\"accepted_answer\":true},\
                  \{\"meaning\":\"Avoid\",\"accepted_answer\":true}],\
                  \\"auxiliary_meanings\":[{\"meaning\":\"Evade\",\"type\":\"whitelist\"},\
                  \{\"meaning\":\"Escape\",\"type\":\"blacklist\"}],\
                  \\"readings\":[{\"reading\":\"\\u3072\",\"accepted_answer\":true}]}}"
        noAuxJson :: ByteString
        noAuxJson = "{\"id\":1,\"object\":\"kanji\",\"data\":{\"level\":1,\"characters\":\"\\u4E00\",\
                    \\"meanings\":[{\"meaning\":\"One\",\"accepted_answer\":true}],\
                    \\"readings\":[{\"reading\":\"\\u3044\\u3061\",\"accepted_answer\":true}]}}"

    it "parses whitelisted auxiliary meanings" $
      fmap Api.subjAuxWhitelist (decode auxJson :: Maybe Api.Subject)
        `shouldBe` Just ["Evade"]

    it "parses blacklisted auxiliary meanings separately" $
      fmap Api.subjAuxBlacklist (decode auxJson :: Maybe Api.Subject)
        `shouldBe` Just ["Escape"]

    it "leaves the primary meanings untouched" $
      fmap Api.subjMeanings (decode auxJson :: Maybe Api.Subject)
        `shouldBe` Just ["Dodge", "Avoid"]

    it "defaults to empty when the key is absent" $
      fmap Api.subjAuxWhitelist (decode noAuxJson :: Maybe Api.Subject)
        `shouldBe` Just []

    it "starts with no user synonyms (filled in from study_materials)" $
      fmap Api.subjUserSynonyms (decode auxJson :: Maybe Api.Subject)
        `shouldBe` Just []

  describe "StudyMaterial" $ do
    let smJson :: ByteString
        smJson = "{\"id\":65231,\"object\":\"study_material\",\
                 \\"data\":{\"subject_id\":8693,\"meaning_synonyms\":[\"both directions\"]}}"
        smNoSyn :: ByteString
        smNoSyn = "{\"id\":1,\"object\":\"study_material\",\"data\":{\"subject_id\":42}}"

    it "parses the record id (needed to update the record)" $
      fmap Api.smId (decode smJson :: Maybe Api.StudyMaterial)
        `shouldBe` Just (Api.StudyMaterialId 65231)

    it "parses the subject id" $
      fmap Api.smSubjectId (decode smJson :: Maybe Api.StudyMaterial)
        `shouldBe` Just (Api.SubjectId 8693)

    it "parses meaning synonyms" $
      fmap Api.smMeaningSynonyms (decode smJson :: Maybe Api.StudyMaterial)
        `shouldBe` Just ["both directions"]

    it "defaults to no synonyms when the key is absent" $
      fmap Api.smMeaningSynonyms (decode smNoSyn :: Maybe Api.StudyMaterial)
        `shouldBe` Just []

  describe "Subject (kanji)" $ do
    -- WaniKani omits absent optional fields rather than sending null;
    -- aeson's .:? only yields Nothing for absent keys, not for null values
    -- when the target type is Text.
    let validJson :: ByteString
        validJson = mconcat
          [ "{\"id\":1,\"object\":\"kanji\",\"data\":{"
          , "\"level\":3,"
          , "\"characters\":\"\\u65e5\","
          , "\"meanings\":[{\"meaning\":\"Sun\",\"accepted_answer\":true}"
          , ",{\"meaning\":\"Day\",\"accepted_answer\":true}],"
          , "\"readings\":[{\"reading\":\"\\u306b\\u3061\",\"accepted_answer\":true}"
          , ",{\"reading\":\"\\u3058\\u3064\",\"accepted_answer\":false}],"
          , "\"visually_similar_subject_ids\":[440,449],"
          , "\"component_subject_ids\":[]}}"
          ]

    it "parses subject type" $
      fmap Api.subjType (decode validJson) `shouldBe` Just Api.Kanji

    it "parses accepted meanings only" $
      fmap Api.subjMeanings (decode validJson) `shouldBe` Just ["Sun", "Day"]

    it "parses visually similar subject ids" $
      fmap (map Api.unSubjectId . Api.subjVisuallySimilarIds) (decode validJson)
        `shouldBe` Just [440, 449]

    it "parses accepted readings only" $
      fmap Api.subjReadings (decode validJson) `shouldBe` Just ["\12395\12385"]

    it "parses characters" $
      fmap Api.subjChars (decode validJson) `shouldBe` Just (Just "\26085")

  describe "Subject (radical)" $ do
    let validJson :: ByteString
        validJson = mconcat
          [ "{\"id\":2,\"object\":\"radical\",\"data\":{"
          , "\"level\":1,"
          , "\"characters\":\"\\u4e00\","
          , "\"meanings\":[{\"meaning\":\"One\",\"accepted_answer\":true}],"
          , "\"component_subject_ids\":[]}}"
          ]

    it "has no readings" $
      fmap Api.subjReadings (decode validJson) `shouldBe` Just []

    it "has no reading mnemonic" $
      fmap Api.subjReadingMnemonic (decode validJson) `shouldBe` Just Nothing

  describe "Subject (what lessons show)" $ do
    let vocabJson = BL.fromStrict (TE.encodeUtf8 (T.concat
          [ "{\"id\":2467,\"object\":\"vocabulary\",\"data\":{"
          , "\"level\":1,\"characters\":\"一つ\",\"lesson_position\":44,"
          , "\"meanings\":[{\"meaning\":\"One Thing\",\"primary\":true,\"accepted_answer\":true}],"
          , "\"readings\":[{\"reading\":\"ひとつ\",\"primary\":true,\"accepted_answer\":true}],"
          , "\"parts_of_speech\":[\"numeral\",\"noun\"],"
          , "\"context_sentences\":[{\"en\":\"Let's meet up once.\",\"ja\":\"一つ会いましょう。\"}],"
          , "\"component_subject_ids\":[440]}}" ]))
        kanjiJson = BL.fromStrict (TE.encodeUtf8 (T.concat
          [ "{\"id\":440,\"object\":\"kanji\",\"data\":{"
          , "\"level\":1,\"characters\":\"一\",\"lesson_position\":26,"
          , "\"meanings\":[{\"meaning\":\"One\",\"primary\":true,\"accepted_answer\":true}],"
          , "\"readings\":[{\"reading\":\"いち\",\"primary\":true,\"accepted_answer\":true}],"
          , "\"meaning_hint\":\"Think of the number one.\",\"reading_hint\":\"Itchy.\"}}" ]))
        vocab = decode vocabJson :: Maybe Api.Subject
        kanji = decode kanjiJson :: Maybe Api.Subject
    it "reads the example sentences, Japanese first" $
      fmap Api.subjContextSentences vocab `shouldBe` Just [("一つ会いましょう。", "Let's meet up once.")]
    it "reads the parts of speech" $
      fmap Api.subjPartsOfSpeech vocab `shouldBe` Just ["numeral", "noun"]
    it "reads where the subject comes among its level's lessons" $
      fmap Api.subjLessonPosition vocab `shouldBe` Just 44
    it "reads a kanji's hints" $
      fmap (\k -> (Api.subjMeaningHint k, Api.subjReadingHint k)) kanji
        `shouldBe` Just (Just "Think of the number one.", Just "Itchy.")
    it "does without all of them, as subjects of other kinds come" $
      fmap (\k -> (Api.subjContextSentences k, Api.subjPartsOfSpeech k, Api.subjLessonPosition k)) kanji
        `shouldBe` Just ([], [], 26)

  describe "lessonOrder" $ do
    let subj n lvl pos = (unsafeSubject n) { Api.subjLevel = lvl, Api.subjLessonPosition = pos }
        ids = map (\s -> Api.unSubjectId (Api.subjId s))
    it "puts lower levels first, then WaniKani's own position within the level" $
      ids (Api.lessonOrder [subj 1 3 0, subj 2 2 5, subj 3 2 1, subj 4 3 0])
        `shouldBe` [3, 2, 1, 4]

  describe "User (lesson settings)" $ do
    let full = "{\"username\":\"bob\",\"level\":5,\"profile_url\":\"x\",\
               \\"preferences\":{\"lessons_batch_size\":7},\
               \\"subscription\":{\"max_level_granted\":3}}"
        bare = "{\"username\":\"bob\",\"level\":5,\"profile_url\":\"x\"}"
    it "reads the lesson batch size set on WaniKani" $
      fmap Api.userLessonsBatchSize (decode full :: Maybe Api.User) `shouldBe` Just (Just 7)
    it "reads the highest level the subscription grants" $
      fmap Api.userMaxLevelGranted (decode full :: Maybe Api.User) `shouldBe` Just 3
    it "does without both" $
      fmap (\u -> (Api.userLessonsBatchSize u, Api.userMaxLevelGranted u)) (decode bare :: Maybe Api.User)
        `shouldBe` Just (Nothing, 60)

  describe "Summary (lessons)" $ do
    let json = "{\"lessons\":[{\"available_at\":\"2026-12-20T10:00:00.000000Z\",\"subject_ids\":[1,2]}],\
               \\"reviews\":[]}"
    it "reads the subjects waiting for lessons" $
      fmap Api.summaryLessons (decode json :: Maybe Api.Summary) `shouldBe` Just [Api.SubjectId 1, Api.SubjectId 2]
    it "does without them" $
      fmap Api.summaryLessons (decode "{\"reviews\":[]}" :: Maybe Api.Summary) `shouldBe` Just []

  describe "startBody" $ do
    let at = UTCTime (fromGregorian 2026 12 20) (secondsToDiffTime 3600)
    it "names no time for a start made right away" $
      encode (Api.startBody Nothing) `shouldBe` "{\"assignment\":{}}"
    it "names the time when one is given" $
      encode (Api.startBody (Just at)) `shouldBe` "{\"assignment\":{\"started_at\":\"2026-12-20T01:00:00Z\"}}"

  describe "Subject (unknown type)" $ do
    it "fails to parse unknown object type" $
      (decode "{\"id\":1,\"object\":\"unknown\",\"data\":{}}" :: Maybe Api.Subject)
        `shouldBe` Nothing

--------------------------------------------------------------------------------
-- Cross-session leech history tests
--------------------------------------------------------------------------------

historySpec :: Spec
historySpec = describe "History" $ do

  let t1 = UTCTime (fromGregorian 2026 7 1) (secondsToDiffTime 0)
      t2 = UTCTime (fromGregorian 2026 7 17) (secondsToDiffTime 0)

  describe "LeechEntry JSON" $ do
    let entry = History.LeechEntry
          { History.leSubjectId    = Api.SubjectId 42
          , History.leWrongMeaning = 2
          , History.leWrongReading = 1
          , History.leLastSeen     = t1
          , History.leRetired      = False
          , History.leRelapses     = 0
          }

    it "round-trips through encode/decode" $
      (decode (encode entry) :: Maybe History.LeechEntry) `shouldBe` Just entry

    it "decodes a fixed JSON object" $ do
      let json :: ByteString
          json = "{\"subject_id\":42,\"wrong_meaning\":2,\"wrong_reading\":1,\"last_seen\":\"2026-07-01T00:00:00Z\"}"
      fmap History.leSubjectId (decode json) `shouldBe` Just (Api.SubjectId 42)
      fmap History.leWrongMeaning (decode json) `shouldBe` Just 2
      fmap History.leWrongReading (decode json) `shouldBe` Just 1

    it "defaults retired/relapses to False/0 for a pre-existing file missing those keys" $ do
      let json :: ByteString
          json = "{\"subject_id\":42,\"wrong_meaning\":2,\"wrong_reading\":1,\"last_seen\":\"2026-07-01T00:00:00Z\"}"
      fmap History.leRetired (decode json) `shouldBe` Just False
      fmap History.leRelapses (decode json) `shouldBe` Just 0

  describe "mergeSession" $ do
    it "adds a new entry for a subject missed for the first time" $ do
      let merged = History.mergeSession t1 [(Api.SubjectId 1, 2, 0)] M.empty
      History.historyCounts merged `shouldBe` M.singleton (Api.SubjectId 1) (2, 0)

    it "accumulates counts across repeated merges for the same subject" $ do
      let after1 = History.mergeSession t1 [(Api.SubjectId 1, 1, 1)] M.empty
          after2 = History.mergeSession t2 [(Api.SubjectId 1, 2, 0)] after1
      History.historyCounts after2 `shouldBe` M.singleton (Api.SubjectId 1) (3, 1)

    it "bumps last_seen to the latest merge" $ do
      let after1 = History.mergeSession t1 [(Api.SubjectId 1, 1, 0)] M.empty
          after2 = History.mergeSession t2 [(Api.SubjectId 1, 1, 0)] after1
      fmap History.leLastSeen (M.lookup (Api.SubjectId 1) after2) `shouldBe` Just t2

    it "leaves untouched entries alone" $ do
      let existing = History.mergeSession t1 [(Api.SubjectId 1, 1, 0)] M.empty
          merged   = History.mergeSession t2 [(Api.SubjectId 2, 5, 0)] existing
      History.historyCounts merged `shouldBe` M.fromList
        [ (Api.SubjectId 1, (1, 0)), (Api.SubjectId 2, (5, 0)) ]

    it "un-retires and bumps leRelapses when a retired leech is wrong again in a real review" $ do
      let graduated = History.applyPracticeSession t1 [Api.SubjectId 1] []
                        (History.mergeSession t1 [(Api.SubjectId 1, 2, 0)] M.empty)
          relapsed  = History.mergeSession t2 [(Api.SubjectId 1, 1, 0)] graduated
          Just e    = M.lookup (Api.SubjectId 1) relapsed
      History.leRetired e `shouldBe` False
      History.leRelapses e `shouldBe` 1
      History.historyCounts relapsed `shouldBe` M.singleton (Api.SubjectId 1) (1, 0)

    it "gives a relapsed leech higher weight than a fresh leech with equal raw misses" $ do
      let graduated    = History.applyPracticeSession t1 [Api.SubjectId 1] []
                           (History.mergeSession t1 [(Api.SubjectId 1, 2, 0)] M.empty)
          relapsed     = History.mergeSession t2 [(Api.SubjectId 1, 1, 0)] graduated
          fresh        = History.mergeSession t2 [(Api.SubjectId 2, 1, 0)] M.empty
          Just relapsedE = M.lookup (Api.SubjectId 1) relapsed
          Just freshE    = M.lookup (Api.SubjectId 2) fresh
      (History.leechWeight relapsedE > History.leechWeight freshE) `shouldBe` True

  describe "historyCounts" $
    it "projects to (meaning, reading) pairs" $ do
      let merged = History.mergeSession t1 [(Api.SubjectId 1, 3, 4)] M.empty
      History.historyCounts merged `shouldBe` M.singleton (Api.SubjectId 1) (3, 4)

  describe "applyPracticeSession" $ do
    it "retires (rather than drops) a leech answered fully correctly this round" $ do
      let existing = History.mergeSession t1 [(Api.SubjectId 1, 2, 1)] M.empty
          after    = History.applyPracticeSession t2 [Api.SubjectId 1] [] existing
      -- record kept for relapse-tracking purposes, not deleted
      History.historyCounts after `shouldBe` M.singleton (Api.SubjectId 1) (2, 1)
      fmap History.leRetired (M.lookup (Api.SubjectId 1) after) `shouldBe` Just True
      -- but excluded from the active leech list
      M.null (History.activeLeeches after) `shouldBe` True

    it "adds this round's misses to a leech still missed in practice" $ do
      let existing = History.mergeSession t1 [(Api.SubjectId 1, 5, 5)] M.empty
          after    = History.applyPracticeSession t2 [Api.SubjectId 1]
                       [(Api.SubjectId 1, 1, 0)] existing
      -- meaning miss raises only the meaning counter; reading is unchanged
      History.historyCounts after `shouldBe` M.singleton (Api.SubjectId 1) (6, 5)

    it "raises the reading counter for a reading miss in practice" $ do
      let existing = History.mergeSession t1 [(Api.SubjectId 1, 2, 3)] M.empty
          after    = History.applyPracticeSession t2 [Api.SubjectId 1]
                       [(Api.SubjectId 1, 0, 2)] existing
      History.historyCounts after `shouldBe` M.singleton (Api.SubjectId 1) (2, 5)

    it "keeps a repeatedly-failed leech active and climbing in weight" $ do
      let existing = History.mergeSession t1 [(Api.SubjectId 1, 1, 0)] M.empty
          Just before = M.lookup (Api.SubjectId 1) existing
          after    = History.applyPracticeSession t2 [Api.SubjectId 1]
                       [(Api.SubjectId 1, 2, 1)] existing
          Just afterE = M.lookup (Api.SubjectId 1) after
      History.leRetired afterE `shouldBe` False
      (History.leechWeight afterE > History.leechWeight before) `shouldBe` True

    it "bumps last_seen for a leech that is kept" $ do
      let existing = History.mergeSession t1 [(Api.SubjectId 1, 1, 0)] M.empty
          after    = History.applyPracticeSession t2 [Api.SubjectId 1]
                       [(Api.SubjectId 1, 1, 0)] existing
      fmap History.leLastSeen (M.lookup (Api.SubjectId 1) after) `shouldBe` Just t2

    it "leaves subjects not part of this practice round untouched" $ do
      let existing = History.mergeSession t1
                       [(Api.SubjectId 1, 1, 0), (Api.SubjectId 2, 3, 0)] M.empty
          after    = History.applyPracticeSession t2 [Api.SubjectId 1] [] existing
      -- subject 1 is retired (record kept) but subject 2's entry is untouched
      History.historyCounts after `shouldBe` M.fromList
        [ (Api.SubjectId 1, (1, 0)), (Api.SubjectId 2, (3, 0)) ]
      History.historyCounts (History.activeLeeches after) `shouldBe`
        M.singleton (Api.SubjectId 2) (3, 0)

--------------------------------------------------------------------------------
-- ForecastCache
--------------------------------------------------------------------------------

sampleTime :: UTCTime
sampleTime = UTCTime (fromGregorian 2026 8 16) (secondsToDiffTime 0)

stat :: Int -> Int -> Api.ReviewStat
stat sid reviews = Api.ReviewStat (Api.SubjectId sid) reviews 0 0 True

prog :: Int -> Int -> Api.Progress
prog sid stage = Api.Progress (Api.SubjectId sid) stage (Just sampleTime) Nothing

forecastCacheSpec :: Spec
forecastCacheSpec = describe "ForecastCache" $ do

  describe "tokenFingerprint" $ do
    -- The published FNV-1a 64-bit test vectors. Pinning them proves the
    -- constants in the source are the algorithm's own and not something
    -- derived from any particular token.
    it "matches the FNV-1a 64-bit vector for the empty string" $
      ForecastCache.tokenFingerprint "" `shouldBe` 0xcbf29ce484222325

    it "matches the FNV-1a 64-bit vector for \"a\"" $
      ForecastCache.tokenFingerprint "a" `shouldBe` 0xaf63dc4c8601ec8c

    it "matches the FNV-1a 64-bit vector for \"foobar\"" $
      ForecastCache.tokenFingerprint "foobar" `shouldBe` 0x85944171f73967e8

    it "separates two different tokens" $
      ForecastCache.tokenFingerprint "token-a"
        `shouldNotBe` ForecastCache.tokenFingerprint "token-b"

  describe "mergeById" $ do
    it "lets a freshly fetched record win over the cached one" $ do
      let merged = ForecastCache.mergeById Api.rsSubjectId [stat 1 5, stat 2 9] [stat 1 7]
      map Api.rsReviews merged `shouldBe` [7, 9]

    it "keeps records the incremental fetch did not mention" $ do
      let merged = ForecastCache.mergeById Api.rsSubjectId [stat 1 5, stat 2 9] []
      map Api.rsReviews merged `shouldBe` [5, 9]

    it "adds records that were not cached before" $ do
      let merged = ForecastCache.mergeById Api.rsSubjectId [stat 1 5] [stat 3 2]
      map (Api.unSubjectId . Api.rsSubjectId) merged `shouldBe` [1, 3]

  describe "forToken" $ do
    it "keeps a cache built with the same token" $ do
      let c = (ForecastCache.emptyCache (ForecastCache.tokenFingerprint "tok"))
                { ForecastCache.cacheStats = [stat 1 5] }
      ForecastCache.cacheStats (ForecastCache.forToken "tok" c) `shouldBe` [stat 1 5]

    it "discards a cache built with a different token" $ do
      -- Otherwise switching accounts would report someone else's history.
      let c = (ForecastCache.emptyCache (ForecastCache.tokenFingerprint "other"))
                { ForecastCache.cacheStats = [stat 1 5] }
      ForecastCache.cacheStats (ForecastCache.forToken "tok" c) `shouldBe` []

  describe "JSON round-trip" $
    it "preserves records and both watermarks" $ do
      let c = ForecastCache.Cache
                { ForecastCache.cacheToken    = ForecastCache.tokenFingerprint "tok"
                , ForecastCache.cacheStats    = [stat 1 5, stat 2 9]
                , ForecastCache.cacheStatsAt  = Just sampleTime
                , ForecastCache.cacheProgress = [prog 1 4, prog 2 8]
                , ForecastCache.cacheProgAt   = Just sampleTime
                }
      decode (encode c) `shouldBe` Just c

--------------------------------------------------------------------------------
-- Util
--------------------------------------------------------------------------------

-- | A 'HC.StatusCodeException' carrying the given status and body.
statusCodeException :: Int -> BS.ByteString -> BS.ByteString -> HC.HttpExceptionContent
statusCodeException code msg body =
  HC.StatusCodeException
    (HCI.Response
       (Status code msg) http11 [] ()
       (HC.createCookieJar []) (HCI.ResponseClose (pure ()))
       HC.defaultRequest [])
    body

utilSpec :: Spec
utilSpec = describe "Util" $ do

  describe "shortErr" $ do
    -- Regression: HttpException's Show instance dumps the whole multi-line
    -- Request record *before* the content saying what actually went wrong,
    -- so summarising by first line rendered every network failure alike as
    -- the constant string "VanillaHttpException (HttpExceptionRequest
    -- Request {" -- making a rate limit indistinguishable from a dropped
    -- connection in both the Done screen and the logs.
    it "reports the failure content, not the request dump" $
      Util.shortErr
        (toException (HC.HttpExceptionRequest HC.defaultRequest HC.ConnectionTimeout))
        `shouldBe` "ConnectionTimeout"

    it "unwraps req's VanillaHttpException wrapper" $
      Util.shortErr
        (toException (Req.VanillaHttpException
          (HC.HttpExceptionRequest HC.defaultRequest HC.ResponseTimeout)))
        `shouldBe` "ResponseTimeout"

    it "surfaces the status code of a rate-limited response" $
      Util.shortErr
        (toException (HC.HttpExceptionRequest HC.defaultRequest
          (statusCodeException 429 "Too Many Requests" "slow down")))
        `shouldBe` "HTTP 429 Too Many Requests: slow down"

    it "distinguishes a 422 rejection from a 429 rate limit" $
      Util.shortErr
        (toException (HC.HttpExceptionRequest HC.defaultRequest
          (statusCodeException 422 "Unprocessable Entity" "")))
        `shouldBe` "HTTP 422 Unprocessable Entity"

  -- Regression: the retry on a failed connection never ran. The judge handed
  -- to req matched only the VanillaHttpException-wrapped form, and req shows
  -- its judge the bare http-client exception.
  describe "isTransientFailure" $ do
    let bare    = toException . HC.HttpExceptionRequest HC.defaultRequest
        wrapped = toException . Req.VanillaHttpException . HC.HttpExceptionRequest HC.defaultRequest
        status code = statusCodeException code "" ""

    it "recognises a failed connection, bare" $
      Util.isTransientFailure (bare HC.ConnectionTimeout) `shouldBe` True
    it "recognises a failed connection, wrapped by req" $
      Util.isTransientFailure (wrapped HC.ConnectionTimeout) `shouldBe` True
    it "covers the ways a connection goes away" $
      map (Util.isTransientFailure . wrapped)
        [HC.ResponseTimeout, HC.ConnectionClosed, HC.NoResponseDataReceived]
        `shouldBe` [True, True, True]
    it "recognises a rate limit and a server error" $
      map (Util.isTransientFailure . wrapped . status) [429, 500, 502, 503, 504]
        `shouldBe` replicate 5 True
    it "does not retry a request WaniKani rejected" $
      map (Util.isTransientFailure . wrapped . status) [401, 404, 422]
        `shouldBe` replicate 3 False
    it "does not retry something that is not an HTTP failure" $
      Util.isTransientFailure (toException (ErrorCall "boom")) `shouldBe` False

  describe "retrying API calls" $ do
    it "waits half a second, doubling, and gives up after four retries" $
      map Api.retryDelay [0 .. 5] `shouldBe` [Just 0.5, Just 1, Just 2, Just 4, Nothing, Nothing]

    let run failures = do
          calls <- newIORef (0 :: Int)
          slots <- newIORef (0 :: Int)
          waits <- newIORef []
          let act = do
                n <- atomicModifyIORef' calls (\c -> (c + 1, c))
                if n < failures
                  then throwIO (HC.HttpExceptionRequest HC.defaultRequest HC.ConnectionTimeout)
                  else pure "ok"
          r <- try (Api.retryingWith (modifyIORef' slots (+ 1)) (\d -> modifyIORef' waits (++ [d]))
                      Api.retryDelay Util.isTransientFailure act)
                 :: IO (Either SomeException String)
          (,,,) (either (const "failed") id r) <$> readIORef calls <*> readIORef slots <*> readIORef waits

    it "returns at once when the call succeeds" $
      run 0 >>= (`shouldBe` ("ok", 1, 1, []))
    it "tries again after a failed connection" $
      run 2 >>= (`shouldBe` ("ok", 3, 3, [0.5, 1]))
    -- The point of retrying here rather than inside req: a retry is a
    -- request like any other and has to queue for the rate limit.
    it "takes a rate-limit slot for every attempt" $ do
      (_, calls, slots, _) <- run 3
      slots `shouldBe` calls
    it "gives up after the last retry and reports the failure" $
      run 99 >>= (`shouldBe` ("failed", 5, 5, [0.5, 1, 2, 4]))
    it "does not retry a failure that would only repeat" $ do
      calls <- newIORef (0 :: Int)
      r <- try (Api.retryingWith (pure ()) (const (pure ())) Api.retryDelay Util.isTransientFailure
                  (modifyIORef' calls (+ 1) >> throwIO (ErrorCall "bad token") :: IO ()))
      either (\(_ :: SomeException) -> "failed") (const "ok") r `shouldBe` ("failed" :: String)
      readIORef calls >>= (`shouldBe` 1)

  describe "isRateLimit" $ do
    it "recognises a 429" $
      Util.isRateLimit
        (toException (HC.HttpExceptionRequest HC.defaultRequest
          (statusCodeException 429 "Too Many Requests" "slow down")))
        `shouldBe` True

    it "sees through req's VanillaHttpException wrapper" $
      Util.isRateLimit
        (toException (Req.VanillaHttpException
          (HC.HttpExceptionRequest HC.defaultRequest
            (statusCodeException 429 "Too Many Requests" ""))))
        `shouldBe` True

    it "does not mistake a 422 rejection for a rate limit" $
      Util.isRateLimit
        (toException (HC.HttpExceptionRequest HC.defaultRequest
          (statusCodeException 422 "Unprocessable Entity" "")))
        `shouldBe` False

    it "does not mistake a dropped connection for a rate limit" $
      Util.isRateLimit
        (toException (HC.HttpExceptionRequest HC.defaultRequest HC.ConnectionTimeout))
        `shouldBe` False

  describe "shortErr, continued" $ do
    it "describes an invalid URL" $
      Util.shortErr (toException (HC.InvalidUrlException "htp://x" "unknown scheme"))
        `shouldBe` "invalid URL htp://x: unknown scheme"

    it "describes a malformed JSON response" $
      Util.shortErr (toException (Req.JsonHttpException "expected Object"))
        `shouldBe` "malformed JSON in response: expected Object"

    it "falls back to displayException for non-HTTP exceptions" $
      Util.shortErr (toException (ErrorCall "boom")) `shouldBe` "boom"

    it "never spans multiple lines" $
      Util.shortErr (toException (ErrorCall "one\ntwo\nthree"))
        `shouldBe` "one two three"

    it "truncates an over-long message to 200 characters" $
      length (Util.shortErr (toException (ErrorCall (replicate 500 'x'))))
        `shouldBe` 200

  describe "trySync" $ do
    it "returns the value when nothing throws" $ do
      r <- Util.trySync (pure (42 :: Int))
      case r of
        Right v -> v `shouldBe` 42
        Left e  -> expectationFailure ("unexpected exception: " <> show e)

    it "catches a synchronous exception" $ do
      r <- Util.trySync (throwIO (userError "boom") :: IO ())
      case r of
        Left e  -> show e `shouldContain` "boom"
        Right _ -> expectationFailure "expected the exception to be caught"

    -- mapConcurrently cancels its siblings as soon as one action throws;
    -- swallowing that cancellation would record it as an ordinary failed
    -- review and persist it for a retry never actually attempted.
    it "rethrows an asynchronous exception instead of swallowing it" $ do
      outcome <- try (Util.trySync (throwIO ThreadKilled :: IO ()))
                   :: IO (Either SomeException (Either SomeException ()))
      case outcome of
        Left _  -> pure ()
        Right _ -> expectationFailure "trySync swallowed an asynchronous exception"

  describe "displayWidth" $ do
    it "counts ASCII as one cell each"        $ Util.displayWidth "abc"  `shouldBe` 3
    it "counts a kanji as two cells"          $ Util.displayWidth "贅"    `shouldBe` 2
    it "counts kana as two cells each"        $ Util.displayWidth "ぜい"  `shouldBe` 4
    it "mixes ASCII and wide characters"      $ Util.displayWidth "a贅b"  `shouldBe` 4
    it "is zero for empty text"               $ Util.displayWidth ""     `shouldBe` 0

  describe "wrapTextWidth" $ do
    it "leaves a line that already fits verbatim (alignment spaces intact)" $
      Util.wrapTextWidth 40 "accepted:    ぜい" `shouldBe` ["accepted:    ぜい"]

    it "keeps existing newlines as hard breaks" $
      Util.wrapTextWidth 80 "line one\nline two" `shouldBe` ["line one", "line two"]

    -- The bug: naive (code-point) wrapping counts "ab ぜい" as length 5 and
    -- leaves it on one line, but it is 7 display cells wide and overflows a
    -- 6-wide pane. Display-width wrapping must break it earlier.
    it "wraps by display width, not code-point count" $
      Util.wrapTextWidth 6 "ab ぜい cd" `shouldBe` ["ab", "ぜい", "cd"]

    -- Japanese has no spaces, so a sentence used to be one unbreakable word
    -- that ran off the edge of the screen.
    describe "Japanese" $ do
      let sentence = "好き嫌いしないの！黒魔術だけじゃなくて白魔術もちゃんと勉強しなさい！"
          lns = Util.wrapTextWidth 20 sentence
      it "breaks a sentence between its characters" $ do
        length lns `shouldSatisfy` (> 1)
        all ((<= 20) . Util.displayWidth) lns `shouldBe` True
      it "loses and adds nothing" $
        T.concat lns `shouldBe` sentence
      it "does not start a line with closing punctuation or small kana" $
        [ l | l <- drop 1 lns, Just (c, _) <- [T.uncons l], c `elem` ("。、！」ゃょっー" :: String) ]
          `shouldBe` []
      it "keeps an opening bracket with what follows it" $
        [ l | l <- Util.wrapTextWidth 10 "あいうえおかきく「さしすせそ」", T.isSuffixOf "「" l ] `shouldBe` []
      it "still breaks English at spaces, not inside words" $
        Util.wrapTextWidth 12 "I go to school every day." `shouldBe` ["I go to", "school every", "day."]
      it "puts no space where there was none between Japanese and Latin text" $
        T.concat (Util.wrapTextWidth 8 "東京でWiFiを使う") `shouldBe` "東京でWiFiを使う"
      it "cuts a piece too long for any line instead of letting it overflow" $
        Util.wrapTextWidth 5 "abcdefghijk" `shouldBe` ["abcde", "fghij", "k"]

    it "never emits a line wider than the limit (CJK-heavy prose)" $ do
      let mnemonic = "you eat them with a zeiber (ぜい), a German saber. "
                  <> "A fork is just too plain for these extravagant shellfish."
          limit    = 30
          lns      = Util.wrapTextWidth limit mnemonic
      all ((<= limit) . Util.displayWidth) lns `shouldBe` True
      -- and nothing is dropped: rejoining recovers every word
      T.words (T.unwords lns) `shouldBe` T.words mnemonic

--------------------------------------------------------------------------------
-- JsonStore
--------------------------------------------------------------------------------

withTempDir :: (FilePath -> IO a) -> IO a
withTempDir act = do
  base  <- getTemporaryDirectory
  stamp <- (filter isDigit . show) <$> getCurrentTime
  let dir = base </> ("minaosou-test-" <> stamp)
  bracket
    (createDirectoryIfMissing True dir >> pure dir)
    removeDirectoryRecursive
    act

-- The schedule's table is drawn once, for `minaosou reviews`, the Schedule
-- screen and a session's Ctrl-v overlay alike.
scheduleSpec :: Spec
scheduleSpec = describe "Schedule" $ do
  let now     = UTCTime (fromGregorian 2026 12 25) (secondsToDiffTime (13 * 3600 + 20 * 60))
      at mins = addUTCTime (fromIntegral (mins * 60 :: Int)) now
      bucket mins ids = Api.ReviewBucket (at mins) (map Api.SubjectId ids)
      summary = Api.Summary
        { Api.summaryReviews = [bucket (-30) [1, 2], bucket 50 [3], bucket 110 [4, 5, 6]]
        , Api.summaryLessons = [] }
      rows = Schedule.scheduleRows utc now summary
  it "has a row for each of the next 24 hours" $
    length rows `shouldBe` 24
  it "says what each hour adds and how many are open by then" $
    take 3 rows `shouldBe`
      [ "2026-12-25 13:00        2     2"
      , "2026-12-25 14:00        1     3"
      , "2026-12-25 15:00        3     6" ]
  it "puts its numbers under the header's columns" $ do
    let column name = T.length (fst (T.breakOn name (T.pack Schedule.scheduleHeader))) + T.length name
    map (\c -> take 1 (drop (column c - 1) (head rows))) ["New", "Open"] `shouldBe` ["2", "2"]
  it "shows the hours in local time" $
    take 16 (head (Schedule.scheduleRows (hoursToTimeZone 9) now summary)) `shouldBe` "2026-12-25 22:00"

speechSpec :: Spec
speechSpec = describe "Speech" $ do
  let sentence = "学校へ行く。" :: T.Text

  describe "cacheKey" $ do
    it "is the same for the same command and text" $
      Speech.cacheKey "say" sentence `shouldBe` Speech.cacheKey "say" sentence
    it "differs by text" $
      Speech.cacheKey "say" sentence `shouldNotBe` Speech.cacheKey "say" "学校が好き。"
    -- Another engine or voice must not replay the old one's recording.
    it "differs by command" $
      Speech.cacheKey "say -v 1" sentence `shouldNotBe` Speech.cacheKey "say -v 2" sentence

  describe "synthesizeCached" $ do
    it "keeps what the command wrote, given the text on its input" $ withTempDir $ \dir -> do
      path <- Speech.synthesizeCached dir "cat" sentence
      BS.readFile path >>= (`shouldBe` TE.encodeUtf8 sentence)

    it "runs the command only once per text" $ withTempDir $ \dir -> do
      let counter = dir </> "runs"
          command = "echo run >> " <> counter <> "; cat"
      _ <- Speech.synthesizeCached dir command sentence
      _ <- Speech.synthesizeCached dir command sentence
      lines <$> readFile counter >>= (`shouldBe` ["run"])

    it "says why the command failed, in its own words" $ withTempDir $ \dir -> do
      r <- try (Speech.synthesizeCached dir "echo 'no voice called ono' >&2; exit 3" sentence)
      either (\(e :: SomeException) -> show e) (const "no failure") r
        `shouldBe` "user error (tts_command exited with 3: no voice called ono)"

    it "refuses a command that produced no audio, and keeps nothing" $ withTempDir $ \dir -> do
      r <- try (Speech.synthesizeCached dir "true" sentence)
      either (\(e :: SomeException) -> take 41 (show e)) (const "no failure") r
        `shouldBe` "user error (tts_command produced no audio"
      doesFileExist (dir </> Speech.cacheKey "true" sentence) >>= (`shouldBe` False)

  describe "playWith" $ do
    -- The player used to be started on minaosou's own terminal, and one that
    -- reads its terminal (mpv does) took the keys typed while it played.
    it "gives the player nothing to read, whatever our own input is" $ withTempDir $ \dir -> do
      let player = dir </> "player.sh"
          clip   = dir </> "clip"
      -- Reads its input to the end, which never comes on a terminal or an
      -- open pipe, and then says that it got there.
      writeFile player "#!/bin/sh\ncat > \"$1.heard\"\necho done > \"$1.done\"\n"
      getPermissions player >>= setPermissions player . setOwnerExecutable True
      Speech.playWith player clip
      finished <- eventually (doesFileExist (clip <> ".done"))
      finished `shouldBe` True
      readFile (clip <> ".heard") >>= (`shouldBe` "")

    it "does not wait for the player to finish" $ do
      before <- getCurrentTime
      Speech.playWith "sleep" "2"
      after <- getCurrentTime
      (diffUTCTime after before < 1) `shouldBe` True

-- | Whether the condition came true within five seconds.
eventually :: IO Bool -> IO Bool
eventually check = go (100 :: Int)
  where
    go 0 = check
    go n = check >>= \ok -> if ok then pure True else threadDelay 50000 >> go (n - 1)

jsonStoreSpec :: Spec
jsonStoreSpec = describe "JsonStore" $ do

  it "round-trips a saved value" $ withTempDir $ \dir -> do
    let path = dir </> "state.json"
    JsonStore.saveJsonFile path ([1, 2, 3] :: [Int])
    loaded <- JsonStore.loadJsonFile [] path
    loaded `shouldBe` ([1, 2, 3] :: [Int])

  -- Regression: loadJsonFile used to be a lazy BL.readFile whose handle was
  -- still open and unforced when saveJsonFile truncated the very same path
  -- for writing, so the value being encoded was served from the file *after*
  -- truncation. Merging a new entry into a non-empty file silently dropped
  -- data -- exactly the pending-review retry path.
  it "does not lose existing entries when merging into the same file" $
    withTempDir $ \dir -> do
      let path = dir </> "pending.json"
      JsonStore.saveJsonFile path ([1, 2] :: [Int])
      existing <- JsonStore.loadJsonFile [] path
      JsonStore.saveJsonFile path (existing <> ([3] :: [Int]))
      loaded <- JsonStore.loadJsonFile [] path
      loaded `shouldBe` ([1, 2, 3] :: [Int])

  it "falls back on a missing file" $ withTempDir $ \dir ->
    JsonStore.loadJsonFile [7 :: Int] (dir </> "nope.json") >>= (`shouldBe` [7])

  it "falls back on a corrupt file" $ withTempDir $ \dir -> do
    let path = dir </> "corrupt.json"
    writeFile path "{not json"
    JsonStore.loadJsonFile [7 :: Int] path >>= (`shouldBe` [7])

  it "leaves no temp file behind after a successful write" $ withTempDir $ \dir -> do
    let path = dir </> "state.json"
    JsonStore.saveJsonFile path ([1] :: [Int])
    doesFileExist (path <> ".tmp") >>= (`shouldBe` False)

  it "keeps the previous contents readable across a rewrite" $ withTempDir $ \dir -> do
    let path = dir </> "state.json"
    JsonStore.saveJsonFile path ([1, 2] :: [Int])
    JsonStore.saveJsonFile path ([3, 4] :: [Int])
    JsonStore.loadJsonFile [] path >>= (`shouldBe` ([3, 4] :: [Int]))

  describe "saveJsonFileDurably" $ do
    it "round-trips like the ordinary save" $ withTempDir $ \dir -> do
      let path = dir </> "outbox.json"
      r <- JsonStore.saveJsonFileDurably path ([1, 2, 3] :: [Int])
      either (const False) (const True) r `shouldBe` True
      JsonStore.loadJsonFile [] path >>= (`shouldBe` ([1, 2, 3] :: [Int]))
      doesFileExist (path <> ".tmp") >>= (`shouldBe` False)

    -- The ordinary save swallows this. For the review outbox that would
    -- mean telling nobody that an answered review exists only in memory.
    it "reports a write that could not happen" $ withTempDir $ \dir -> do
      let blocker = dir </> "not-a-directory"
      writeFile blocker "x"
      r <- JsonStore.saveJsonFileDurably (blocker </> "outbox.json") ([1] :: [Int])
      either (const True) (const False) r `shouldBe` True

  it "creates missing parent directories" $ withTempDir $ \dir -> do
    let path = dir </> "nested" </> "deep" </> "state.json"
    JsonStore.saveJsonFile path ([1] :: [Int])
    JsonStore.loadJsonFile [] path >>= (`shouldBe` ([1] :: [Int]))

-- | What gets POSTed for a review, and when it names its own timestamp.
-- WaniKani validates 'created_at' against its own clock and rejects anything
-- ahead of it, so a client that is running fast must not supply one.
reviewSubmissionSpec :: Spec
reviewSubmissionSpec = describe "review submission" $ do

  let answeredAt = UTCTime (fromGregorian 2026 8 24) (secondsToDiffTime (17 * 3600 + 53 * 60 + 3))
      review cr  = M.lookup "review"
                     =<< (decode (encode (Api.reviewBody (Api.AssignmentId 42) 1 2 cr))
                            :: Maybe (M.Map T.Text (M.Map T.Text Value)))

  describe "reviewBody" $ do
    it "always carries the assignment and the wrong-answer counts" $
      fmap (M.lookup "assignment_id") (review Nothing) `shouldBe` Just (Just (Number 42))

    it "omits created_at when no time is given" $
      fmap (M.member "created_at") (review Nothing) `shouldBe` Just False

    it "sends created_at as ISO 8601 UTC when a time is given" $
      fmap (M.lookup "created_at") (review (Just answeredAt))
        `shouldBe` Just (Just (String "2026-08-24T17:53:03Z"))

  describe "retryStamp" $ do
    let pending  = Outbox.reviewEntry answeredAt (Api.AssignmentId 42) 0 0
        margin   = Outbox.clockSkewMargin
        at delta = Outbox.retryStamp (addUTCTime delta answeredAt) pending

    it "keeps the original answer time on a retry a run later" $
      at 3600 `shouldBe` Just answeredAt

    it "drops a timestamp that is barely in the past -- more likely a fast clock" $
      at (margin - 1) `shouldBe` Nothing

    it "drops a timestamp the clock has not even reached yet" $
      at (-30) `shouldBe` Nothing

    it "keeps one just past the margin" $
      at (margin + 1) `shouldBe` Just answeredAt

  describe "the outbox file" $ do
    let entry   = Outbox.reviewEntry answeredAt (Api.AssignmentId 42) 1 2
        bytes :: ToJSON a => a -> BS.ByteString
        bytes v = BS.toStrict (encode v)
        reread foreign' entries = Outbox.decodeOutbox (bytes (Outbox.encodeOutbox foreign' entries))

    it "reads back what it wrote" $
      reread [] [entry, entry { Outbox.eRefusals = 1 }]
        `shouldBe` Just ([entry, entry { Outbox.eRefusals = 1 }], [])

    it "says what kind each entry is" $
      fmap (M.lookup "kind")
        (decode (encode entry) :: Maybe (M.Map T.Text Value))
        `shouldBe` Just (Just (String "review"))

    -- The file a 1.3.0 session left behind: no kind, no refusal count.
    it "reads a file written by 1.3.0" $
      Outbox.decodeOutbox
        "[{\"assignment_id\":42,\"wrong_meaning\":1,\"wrong_reading\":2,\"created_at\":\"2026-08-24T17:53:03Z\"}]"
        `shouldBe` Just ([entry], [])

    it "reads back a lesson start" $ do
      let start = Outbox.startEntry answeredAt (Api.AssignmentId 7)
      reread [] [entry, start] `shouldBe` Just ([entry, start], [])
      Outbox.entryKind start `shouldBe` Outbox.StartKind

    it "keeps a review and a start of the same assignment apart" $
      Outbox.entryKey entry /= Outbox.entryKey (Outbox.startEntry answeredAt (Api.AssignmentId 42))
        `shouldBe` True

    it "treats an empty file as an empty outbox" $ do
      Outbox.decodeOutbox "" `shouldBe` Just ([], [])
      Outbox.decodeOutbox "[]\n" `shouldBe` Just ([], [])

    -- One entry this version cannot read used to cost every entry in the
    -- file: the whole list failed to decode, loaded as empty, and the next
    -- write replaced the file.
    describe "an entry it does not understand" $ do
      let future = "{\"kind\":\"lesson_start\",\"assignment_id\":7,\"created_at\":\"2026-08-24T17:53:03Z\"}"
          file   = "[" <> future <> "," <> bytes entry <> "]"
          Just (known, foreign') = Outbox.decodeOutbox file

      it "does not cost the entries it does understand" $
        known `shouldBe` [entry]
      it "is kept rather than read as something it is not" $
        length foreign' `shouldBe` 1
      it "survives the file being rewritten" $
        Outbox.encodeOutbox foreign' [] `shouldBe` foreign'
      it "is still there after the reviews around it were sent and new ones added" $
        fmap snd (reread foreign' [entry { Outbox.eAssignment = Api.AssignmentId 43 }])
          `shouldBe` Just foreign'

    it "starts empty when there is no file" $ withTempDir $ \dir ->
      Outbox.loadOutboxFrom (dir </> "pending_reviews.json")
        >>= (`shouldBe` Outbox.Loaded [] [] Nothing)

    -- Loading it as empty would have the first review of the session
    -- written over whatever it was.
    it "moves a file it cannot read out of the way instead of writing over it" $
      withTempDir $ \dir -> do
        let path = dir </> "pending_reviews.json"
        writeFile path "{not json"
        loaded <- Outbox.loadOutboxFrom path
        Outbox.ldEntries loaded `shouldBe` []
        doesFileExist path >>= (`shouldBe` False)
        case Outbox.ldSetAside loaded of
          Nothing    -> expectationFailure "the file was not moved aside"
          Just aside -> readFile aside >>= (`shouldBe` "{not json")

    it "refuses to call a file that is not an outbox an empty one" $ do
      Outbox.decodeOutbox "{not json" `shouldBe` Nothing
      Outbox.decodeOutbox "{\"assignment_id\":42}" `shouldBe` Nothing


-- | A kanji subject with this id and nothing else of interest.
unsafeSubject :: Int -> Api.Subject
unsafeSubject n = Api.Subject
  { Api.subjId = Api.SubjectId n, Api.subjType = Api.Kanji, Api.subjLevel = 1
  , Api.subjChars = Nothing, Api.subjMeanings = [], Api.subjAuxWhitelist = []
  , Api.subjAuxBlacklist = [], Api.subjUserSynonyms = [], Api.subjStudyMaterialId = Nothing
  , Api.subjReadings = [], Api.subjAudioUrls = [], Api.subjMeaningMnemonic = Nothing
  , Api.subjReadingMnemonic = Nothing, Api.subjComponentIds = [], Api.subjAmalgamationIds = []
  , Api.subjVisuallySimilarIds = [], Api.subjMeaningHint = Nothing, Api.subjReadingHint = Nothing
  , Api.subjContextSentences = [], Api.subjPartsOfSpeech = [], Api.subjLessonPosition = 0
  }
