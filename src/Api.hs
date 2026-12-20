{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Api
  ( SubjectId(..)
  , AssignmentId(..)
  , StudyMaterialId(..)

  , User(..)
  , UserEnvelope(..)
  , getUser

  , Summary(..)
  , ReviewBucket(..)
  , getSummary
  , reviewsAvailableNow
  , nextReviewBucket
  , reviewsPerHourNext24

  , requestBudgetPerMinute
  , admitRequest
  , RetryMode(..)
  , retryDelay
  , retryingWith
  , withThrottleListener

  , SrsStage(..)
  , srsStageLabel
  , srsStageNumLabel
  , SrsSystem(..)
  , getSrsSystem
  , ReviewStat(..)
  , getReviewStatistics
  , Progress(..)
  , getProgress
  , Assignment(..)
  , getAvailableAssignments
  , getAssignmentsBySubjectIds
  , getStillAvailableAssignmentIds
  , getLessonQueue
  , lessonOrder
  , getStillInLessonQueue
  , startAssignment
  , startBody
  , PagedEnvelope(..)

  , SubjectType(..)
  , Subject(..)
  , getSubjectsByIds
  , StudyMaterial(..)
  , getMeaningSynonyms
  , putMeaningSynonyms
  , ReviewResult(..)
  , createReview
  , reviewBody
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON(..), ToJSON(..), Object, Value, object, withObject, (.:), (.:?), (.!=), (.=))
import Data.Aeson.Types (Parser)
import qualified Data.Aeson.Key as Key
import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
  (NominalDiffTime, UTCTime(..), addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601ParseM, iso8601Show)

import qualified Data.ByteString.Char8 as BS8
import Network.HTTP.Req
import Util (isTransientFailure, trySync)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, newMVar, modifyMVar)
import Control.Exception (SomeException, bracket, throwIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Control.Retry (limitRetries)
import System.IO.Unsafe (unsafePerformIO)
import Text.URI (mkURI)

--------------------------------------------------------------------------------
-- IDs
--------------------------------------------------------------------------------

-- | WaniKani subject ID (radical, kanji, vocabulary, kana_vocabulary).
newtype SubjectId = SubjectId { unSubjectId :: Int }
  deriving (Eq, Ord)

-- | WaniKani assignment ID. Distinct from SubjectId so the type checker
-- catches accidental swaps when threading IDs through maps and API calls.
newtype AssignmentId = AssignmentId { unAssignmentId :: Int }
  deriving (Eq, Ord)

-- | WaniKani study-material ID -- the id of the record holding a subject's
-- meaning synonyms, distinct from the subject's own id. Needed to /update/
-- an existing record (PUT); a subject with no record yet is created (POST).
newtype StudyMaterialId = StudyMaterialId { unStudyMaterialId :: Int }
  deriving (Eq, Ord)

instance Show SubjectId       where show (SubjectId i)       = show i
instance Show AssignmentId    where show (AssignmentId i)    = show i
instance Show StudyMaterialId where show (StudyMaterialId i) = show i

instance ToJSON SubjectId      where toJSON (SubjectId i)        = toJSON i
instance ToJSON AssignmentId   where toJSON (AssignmentId i)     = toJSON i

instance FromJSON SubjectId       where parseJSON v = SubjectId       <$> parseJSON v
instance FromJSON AssignmentId    where parseJSON v = AssignmentId    <$> parseJSON v
instance FromJSON StudyMaterialId where parseJSON v = StudyMaterialId <$> parseJSON v

--------------------------------------------------------------------------------
-- Shared API options
--------------------------------------------------------------------------------

-- | Standard auth + revision headers, shared by all API calls.
apiOpts :: String -> Option scheme
apiOpts token =
  header "Authorization" ("Bearer " <> BS8.pack token)
  <> header "Wanikani-Revision" "20170710"

-- | How a call deals with a failure that may pass.
data RetryMode
  = Retrying
    -- ^ Try again a few times ('retryDelay'). For calls whose caller has
    -- nothing better to do with a blip than fail: the fetches a session
    -- starts with, the review schedule, the forecast sweep.
  | Once
    -- ^ One attempt. For the review delivery, where 'SubmitWorker' is the
    -- retry policy -- it keeps the review, backs off and probes -- and a
    -- second layer underneath would only hold its requests longer.
  deriving (Show, Eq)

-- | The wait before retry number @n@ (from 0): half a second, doubling, at
-- most 8s; 'Nothing' once the four retries are used up.
retryDelay :: Int -> Maybe NominalDiffTime
retryDelay n
  | n < 0 || n >= 4 = Nothing
  | otherwise       = Just (min 8 (0.5 * 2 ^ n))

-- | Run an action, trying again while it fails in a way that may pass.
--
-- @slot@ runs before /every/ attempt, which is the point of doing this here
-- rather than with @req@'s built-in retry: that one retries inside the
-- request, past the rate limiter, so a rate-limited burst answered each 429
-- with up to four more uncounted requests. It also never retried a failed
-- connection at all -- @req@ shows its exception judge the bare
-- @HttpException@ of http-client and wraps it in 'VanillaHttpException' only afterwards,
-- and the judge this module used to install matched the wrapped form, i.e.
-- nothing. So @req@ is now told to retry nothing ('plainHttpConfig') and
-- the policy lives here, where it is a plain function with tests.
retryingWith
  :: IO ()                       -- ^ wait for a request slot
  -> (NominalDiffTime -> IO ())  -- ^ sleep
  -> (Int -> Maybe NominalDiffTime)
  -> (SomeException -> Bool)     -- ^ is this failure worth another try?
  -> IO a
  -> IO a
retryingWith slot sleep delayFor transient act = go 0
  where
    go n = do
      slot
      r <- trySync act
      case r of
        Right a -> pure a
        Left e
          | transient e, Just d <- delayFor n -> sleep d >> go (n + 1)
          | otherwise                         -> throwIO e

-- | @req@ with its own retrying switched off; see 'retryingWith'. The
-- defaults are not "no retries": out of the box it retries a handful of
-- timeout statuses and exceptions on a policy of its own.
plainHttpConfig :: HttpConfig
plainHttpConfig = defaultHttpConfig
  { httpConfigRetryPolicy         = limitRetries 0
  , httpConfigRetryJudge          = \_ _ -> False
  , httpConfigRetryJudgeException = \_ _ -> False
  }

--------------------------------------------------------------------------------
-- Rate limiting
--------------------------------------------------------------------------------

-- | WaniKani allows 60 requests per rolling minute. Stay below that, since
-- exceeding it earns a 429, and a retry cannot outlast a 60-second window:
-- a big enough burst fails outright. Capping concurrency alone does not
-- help: 30 submissions fired 50-at-a-time is still 30 requests in one
-- second.
requestBudgetPerMinute :: Int
requestBudgetPerMinute = 50

-- | Decide whether a request may proceed, given the timestamps of the
-- requests already made (newest first) and the current time.
--
-- @Right window@ admits the request and returns the new window (pruned of
-- entries that have aged out, with @now@ recorded). @Left wait@ refuses it
-- and says how long until the oldest in-window request ages out. Split out
-- from the 'MVar' plumbing so the policy itself is directly testable.
--
-- This is a sliding window rather than a fixed rate, so a normal batch of
-- 30 submissions still goes out at full speed; only sustained traffic
-- beyond the budget is throttled.
admitRequest :: Int -> UTCTime -> [UTCTime] -> Either NominalDiffTime [UTCTime]
admitRequest budget now sent
  | length inWindow < budget = Right (now : inWindow)
  | otherwise                = Left (60 - diffUTCTime now oldest)
  where
    inWindow = takeWhile (\t -> diffUTCTime now t < 60) sent
    oldest   = last inWindow

-- | Timestamps of recent API requests, newest first. A process-wide global
-- because the limit is per WaniKani account and minaosou talks to exactly one,
-- from any number of concurrent submission threads.
{-# NOINLINE sentRequests #-}
sentRequests :: MVar [UTCTime]
sentRequests = unsafePerformIO (newMVar [])

-- | Told when the limiter starts holding a request back, and until when.
-- Once a batch outgrows the budget, every further request waits for the
-- oldest one to age out of the window -- up to a minute of no visible
-- progress -- so whoever is showing the user that batch wants to know.
-- Process-global for the same reason 'sentRequests' is.
{-# NOINLINE throttleListener #-}
throttleListener :: IORef (UTCTime -> IO ())
throttleListener = unsafePerformIO (newIORef (const (pure ())))

-- | Run an action with @onHold@ called, with the time the request will be
-- let through, each time a request inside it is held back by the limiter.
-- The previous listener is restored afterwards.
withThrottleListener :: (UTCTime -> IO ()) -> IO a -> IO a
withThrottleListener onHold act =
  bracket
    (atomicModifyIORef' throttleListener (\old -> (onHold, old)))
    (writeIORef throttleListener)
    (const act)

-- | Block until this request fits inside the budget.
awaitRequestSlot :: IO ()
awaitRequestSlot = do
  decision <- modifyMVar sentRequests $ \sent -> do
    now <- getCurrentTime
    pure $ case admitRequest requestBudgetPerMinute now sent of
      Right window -> (window, Nothing)
      Left wait    -> (sent,   Just (wait, addUTCTime wait now))
  case decision of
    Nothing   -> pure ()
    Just (wait, resumeAt) -> do
      onHold <- readIORef throttleListener
      onHold resumeAt
      -- Round up, and always sleep a little, so a near-zero wait can't spin.
      threadDelay (max 10000 (ceiling (realToFrac wait * 1e6 :: Double)))
      awaitRequestSlot

-- | Every WaniKani call goes through here: each attempt is rate limited
-- first, and a transient failure is retried.
runApi :: Req a -> IO a
runApi = runApiWith Retrying

runApiWith :: RetryMode -> Req a -> IO a
runApiWith mode action = case mode of
  Once     -> awaitRequestSlot >> attempt
  Retrying -> retryingWith awaitRequestSlot sleepFor retryDelay isTransientFailure attempt
  where
    attempt    = runReq plainHttpConfig action
    sleepFor d = threadDelay (ceiling (realToFrac d * 1e6 :: Double))

--------------------------------------------------------------------------------
-- User
--------------------------------------------------------------------------------

data User = User
  { userUsername         :: Text
  , userLevel            :: Int
  , userProfileUrl       :: Text
  , userLessonsBatchSize :: Maybe Int
    -- ^ The user's own lesson batch size, set on WaniKani
    -- (@preferences.lessons_batch_size@).
  , userMaxLevelGranted  :: Int
    -- ^ The highest level the subscription gives access to
    -- (@subscription.max_level_granted@): 3 on a free account, 60 otherwise.
    -- WaniKani refuses lessons above it.
  } deriving (Show, Eq)

instance FromJSON User where
  parseJSON = withObject "User" $ \o -> do
    prefs <- o .:? "preferences"
    sub   <- o .:? "subscription"
    User <$> o .: "username" <*> o .: "level" <*> o .: "profile_url"
         <*> maybe (pure Nothing) (.:? "lessons_batch_size") prefs
         <*> maybe (pure 60) (\x -> x .:? "max_level_granted" .!= 60) sub

newtype UserEnvelope = UserEnvelope { ueData :: User } deriving (Show, Eq)

instance FromJSON UserEnvelope where
  parseJSON = withObject "UserEnvelope" $ \o ->
    UserEnvelope <$> o .: "data"

getUser :: String -> IO User
getUser token = runApi $ do
  resp <- req
    GET
    (https "api.wanikani.com" /: "v2" /: "user")
    NoReqBody
    jsonResponse
    (apiOpts token)
  pure (ueData (responseBody resp :: UserEnvelope))

--------------------------------------------------------------------------------
-- Summary (reviews timeline)
--------------------------------------------------------------------------------

data Summary = Summary
  { summaryReviews :: [ReviewBucket]
  , summaryLessons :: [SubjectId]
    -- ^ The subjects available for lessons now.
  } deriving (Show, Eq)

data ReviewBucket = ReviewBucket
  { rbAvailableAt :: UTCTime
  , rbSubjectIds  :: [SubjectId]
  } deriving (Show, Eq)

newtype SummaryEnvelope = SummaryEnvelope { seData :: Summary } deriving (Show)

instance FromJSON SummaryEnvelope where
  parseJSON = withObject "SummaryEnvelope" $ \o ->
    SummaryEnvelope <$> o .: "data"

-- @lessons@ has the same shape as @reviews@: a list of buckets by time.
-- Everything in it is available now, so the buckets are simply joined.
instance FromJSON Summary where
  parseJSON = withObject "Summary" $ \o -> do
    lessons <- o .:? "lessons" .!= []
    Summary <$> o .: "reviews" <*> pure (concatMap rbSubjectIds lessons)

instance FromJSON ReviewBucket where
  parseJSON = withObject "ReviewBucket" $ \o -> do
    t <- o .: "available_at"
    at <- maybe (fail "invalid available_at") pure (iso8601ParseM t)
    ReviewBucket at <$> o .: "subject_ids"

getSummary :: String -> IO Summary
getSummary token = runApi $ do
  resp <- req
    GET
    (https "api.wanikani.com" /: "v2" /: "summary")
    NoReqBody
    jsonResponse
    (apiOpts token)
  let env = responseBody resp :: SummaryEnvelope
  pure (seData env)

reviewsAvailableNow :: UTCTime -> Summary -> Int
reviewsAvailableNow now s =
  sum [ length (rbSubjectIds b)
      | b <- summaryReviews s
      , rbAvailableAt b <= now
      ]

nextReviewBucket :: UTCTime -> Summary -> Maybe (UTCTime, Int)
nextReviewBucket now s =
  case sortOn rbAvailableAt
        [ b | b <- summaryReviews s
            , rbAvailableAt b > now
            , not (null (rbSubjectIds b))
        ] of
    (b:_) -> Just (rbAvailableAt b, length (rbSubjectIds b))
    []    -> Nothing

openAt :: UTCTime -> Summary -> Int
openAt t s =
  sum [ length (rbSubjectIds b)
      | b <- summaryReviews s
      , rbAvailableAt b <= t
      ]

newInWindow :: UTCTime -> UTCTime -> Summary -> Int
newInWindow start end s =
  sum [ length (rbSubjectIds b)
      | b <- summaryReviews s
      , rbAvailableAt b >  start
      , rbAvailableAt b <= end
      ]

-- Row 0: (now, openNow, openNow). Rows 1..: per hour new + cumulative open from now.
reviewsPerHourNext24 :: UTCTime -> Summary -> [(UTCTime, Int, Int)]
reviewsPerHourNext24 now s =
  let openNow = openAt now s

      mk :: Int -> (UTCTime, Int, Int)
      mk 0 = (now, openNow, openNow)
      mk i =
        let start = addUTCTime (fromIntegral ((i - 1) * 3600)) now
            end   = addUTCTime 3600 start
            newN  = newInWindow start end s
            openN = openNow + sum
                      [ newInWindow (addUTCTime (fromIntegral ((j - 1) * 3600)) now)
                                    (addUTCTime (fromIntegral (j * 3600)) now)
                                    s
                      | j <- [1..i]
                      ]
        in (end, newN, openN)

  in map mk ([0..23] :: [Int])

--------------------------------------------------------------------------------
-- Assignments (to get what's available now)
--------------------------------------------------------------------------------

data SrsStage = Initiate | Apprentice | Guru | Master | Enlightened | Burned
  deriving (Show, Eq)

srsStageLabel :: SrsStage -> String
srsStageLabel Initiate   = "Initiate"
srsStageLabel Apprentice = "Apprentice"
srsStageLabel Guru       = "Guru"
srsStageLabel Master     = "Master"
srsStageLabel Enlightened = "Enlightened"
srsStageLabel Burned     = "Burned"

srsStageFromInt :: Int -> SrsStage
srsStageFromInt 0         = Initiate
srsStageFromInt n | n <= 4 = Apprentice
srsStageFromInt n | n <= 6 = Guru
srsStageFromInt 7         = Master
srsStageFromInt 8         = Enlightened
srsStageFromInt _         = Burned

-- | The individual stage, not just its band: @5@ is "Guru 1", not "Guru".
-- WaniKani's SRS moves one numbered stage at a time, so a per-stage report
-- (see "Srs") needs to name them individually. The band names themselves
-- are not in the API -- only positions are -- hence the same literals
-- 'srsStageFromInt' already relies on.
srsStageNumLabel :: Int -> String
srsStageNumLabel n = case srsStageFromInt n of
  Apprentice -> "Apprentice " <> show n
  Guru       -> "Guru " <> show (n - 4)
  s          -> srsStageLabel s

data Assignment = Assignment
  { asId        :: AssignmentId
  , asSubjectId :: SubjectId
  , asSrsStage  :: SrsStage
  } deriving (Show, Eq)

data AssignmentData = AssignmentData
  { adId       :: AssignmentId
  , adSubject  :: SubjectId
  , adSrsStage :: Int
  , adLevel    :: Int
  } deriving (Show)

-- | A WaniKani "collection" response: the requested page of @data@, plus
-- @pages.next_url@ if more pages remain. WaniKani paginates at up to 500
-- items per page -- without following this, a request matching more than
-- one page's worth of results (e.g. >500 overdue reviews) would silently
-- return only the first page with no indication anything was cut off.
data PagedEnvelope a = PagedEnvelope
  { peData          :: [a]
  , peNextUrl       :: Maybe Text
  , peDataUpdatedAt :: Maybe UTCTime
    -- ^ The most recent update among the records in this collection.
    -- Feeding it back as @updated_after@ on the next run is WaniKani's
    -- documented way to ask only for what has changed since.
  } deriving (Show)

instance FromJSON a => FromJSON (PagedEnvelope a) where
  parseJSON = withObject "PagedEnvelope" $ \o -> do
    d       <- o .: "data"
    pages   <- o .:? "pages"
    next    <- maybe (pure Nothing) (.: "next_url") pages
    updated <- o .:? "data_updated_at"
    pure (PagedEnvelope d next (updated >>= iso8601ParseM))

instance FromJSON AssignmentData where
  parseJSON = withObject "AssignmentData" $ \o -> do
    i     <- o .: "id"
    d     <- o .: "data"
    s     <- d .: "subject_id"
    stage <- d .: "srs_stage"
    level <- d .:? "level" .!= 0
    pure (AssignmentData i s stage level)

toAssignment :: AssignmentData -> Assignment
toAssignment (AssignmentData i s stage _) =
  Assignment i s (srsStageFromInt stage)

getAvailableAssignments :: String -> UTCTime -> Int -> IO [Assignment]
getAvailableAssignments token now n = do
  let nowParam = T.pack (iso8601Show now)

  firstPage <- runApi $ do
    resp <- req
      GET
      (https "api.wanikani.com" /: "v2" /: "assignments")
      NoReqBody
      jsonResponse
      ( "available_before" =: nowParam
     <> "in_review"        =: True
     <> "hidden"           =: False
     <> apiOpts token )
    pure (responseBody resp :: PagedEnvelope AssignmentData)

  as <- collectPages token n firstPage
  pure (take n (map toAssignment as))

-- | Keep following @pages.next_url@ (see 'PagedEnvelope') until either the
-- requested count @n@ is reached or WaniKani reports no further pages.
collectPages :: FromJSON a => String -> Int -> PagedEnvelope a -> IO [a]
collectPages token n page
  | length (peData page) >= n = pure (peData page)
  | otherwise = case peNextUrl page of
      Nothing  -> pure (peData page)
      Just url -> do
        nextPage <- fetchPage token url
        rest <- collectPages token (n - length (peData page)) nextPage
        pure (peData page ++ rest)

-- | Fetch one collection page from an absolute URL (as found in
-- @pages.next_url@), reusing the same auth/revision headers as the initial
-- typed request.
fetchPage :: FromJSON a => String -> Text -> IO (PagedEnvelope a)
fetchPage token url = do
  uri <- mkURI url
  case useURI uri of
    Just (Right (u, opts)) -> runApi $ do
      resp <- req GET u NoReqBody jsonResponse (opts <> apiOpts token)
      pure (responseBody resp)
    _ -> fail ("minaosou: unexpected next_url, not an https URL: " <> T.unpack url)

-- | Fetch assignments for specific subjects (regardless of review
-- availability) -- used to show the current SRS stage for a fixed set of
-- subjects, e.g. leech-only practice sessions. Chunked like
-- 'getSubjectsByIds' to avoid huge URLs.
getAssignmentsBySubjectIds :: String -> [SubjectId] -> IO [Assignment]
getAssignmentsBySubjectIds token ids =
  map toAssignment
    <$> fetchBySubjectIdsChunked token (https "api.wanikani.com" /: "v2" /: "assignments") "subject_ids" ids

-- | Which of the given assignment ids are still due for review right now
-- (same "available" filter as 'getAvailableAssignments'). Used to detect a
-- create-review POST that actually reached WaniKani despite the client
-- seeing a connection failure on the /response/ -- resubmitting that one
-- would just be rejected by WaniKani forever, since an assignment stops
-- being "available" the moment a review is recorded for it.
getStillAvailableAssignmentIds :: String -> UTCTime -> [AssignmentId] -> IO (Set AssignmentId)
getStillAvailableAssignmentIds _ _ [] = pure Set.empty
getStillAvailableAssignmentIds token now ids = do
  let nowParam = T.pack (iso8601Show now)
      -- Asked by the review delivery right after a POST was rejected; the
      -- worker handles a failure here itself (the review stays queued).
      fetchAssignmentIdsChunk idsChunk = runApiWith Once $ do
        let idsParam = T.intercalate "," (map (T.pack . show . unAssignmentId) idsChunk)
        resp <- req
          GET
          (https "api.wanikani.com" /: "v2" /: "assignments")
          NoReqBody
          jsonResponse
          ( "ids"              =: idsParam
         <> "available_before" =: nowParam
         <> "in_review"        =: True
         <> "hidden"           =: False
         <> apiOpts token )
        pure (map toAssignment (peData (responseBody resp :: PagedEnvelope AssignmentData)))
  results <- mapM fetchAssignmentIdsChunk (chunkN 100 ids)
  pure (Set.fromList (map asId (concat results)))

-- | Everything waiting in the lesson queue, each with its level.
--
-- All of it, not a batch: which items come first depends on their
-- subjects' @lesson_position@ as well as their level, and that is only known
-- once the subjects are fetched (see 'lessonOrder').
getLessonQueue :: String -> IO [(Assignment, Int)]
getLessonQueue token = do
  firstPage <- runApi $ do
    resp <- req
      GET
      (https "api.wanikani.com" /: "v2" /: "assignments")
      NoReqBody
      jsonResponse
      ( "immediately_available_for_lessons" =: True
     <> "hidden"                            =: False
     <> apiOpts token )
    pure (responseBody resp :: PagedEnvelope AssignmentData)
  as <- collectPages token maxBound firstPage
  pure [ (toAssignment a, adLevel a) | a <- as ]

-- | The order WaniKani gives lessons in: by level, then by the subject's
-- place among its level's lessons. (Its @lessons_presentation_order@
-- preference is deprecated and always says this.)
lessonOrder :: [Subject] -> [Subject]
lessonOrder = sortOn (\s -> (subjLevel s, subjLessonPosition s, subjId s))

-- | Which of these assignments are still waiting in the lesson queue. Asked
-- by the delivery after a start was rejected, to tell "already started" from
-- a real refusal; it handles a failure here itself.
getStillInLessonQueue :: String -> [AssignmentId] -> IO (Set AssignmentId)
getStillInLessonQueue _ [] = pure Set.empty
getStillInLessonQueue token ids = do
  let fetchChunkIds idsChunk = runApiWith Once $ do
        let idsParam = T.intercalate "," (map (T.pack . show . unAssignmentId) idsChunk)
        resp <- req
          GET
          (https "api.wanikani.com" /: "v2" /: "assignments")
          NoReqBody
          jsonResponse
          ( "ids"                               =: idsParam
         <> "immediately_available_for_lessons" =: True
         <> apiOpts token )
        pure (map toAssignment (peData (responseBody resp :: PagedEnvelope AssignmentData)))
  results <- mapM fetchChunkIds (chunkN 100 ids)
  pure (Set.fromList (map asId (concat results)))

-- | The PUT body for starting an assignment. Like 'reviewBody', a start made
-- right away names no time and lets WaniKani stamp it.
startBody :: Maybe UTCTime -> Value
startBody startedAt =
  object [ "assignment" .= object [ "started_at" .= iso8601Show t | Just t <- [startedAt] ] ]

-- | Move an assignment from the lesson queue into reviews: the lesson is
-- done. One attempt; the delivery is its retry policy.
startAssignment :: String -> AssignmentId -> Maybe UTCTime -> IO ()
startAssignment token assignmentId startedAt =
  runApiWith Once $ do
    _ <- req
      PUT
      (https "api.wanikani.com" /: "v2" /: "assignments" /: T.pack (show (unAssignmentId assignmentId)) /: "start")
      (ReqBodyJson (startBody startedAt))
      ignoreResponse
      (apiOpts token)
    pure ()

--------------------------------------------------------------------------------
-- Spaced repetition system (the stage ladder itself)
--------------------------------------------------------------------------------

-- | The shape of the SRS an item climbs: where a freshly-learned item
-- starts, which position counts as passed, which as burned, and how long
-- each position waits before its review comes due.
--
-- Fetched rather than hard-coded so a projection built on it (see "Srs")
-- stays right if WaniKani retunes an interval, and so the accelerated early
-- levels are not silently modelled with the standard timings.
data SrsSystem = SrsSystem
  { srsName          :: Text
  , srsStartingStage :: Int
  , srsPassingStage  :: Int
  , srsBurningStage  :: Int
  , srsStageSeconds  :: M.Map Int Int
    -- ^ Stage position to its interval in seconds. Positions with no
    -- interval (the lesson stage, and burned) are absent.
  } deriving (Show, Eq)

instance FromJSON SrsSystem where
  parseJSON = withObject "SrsSystem" $ \o -> do
    d      <- o .: "data"
    nm     <- d .: "name"
    start  <- d .: "starting_stage_position"
    pass   <- d .: "passing_stage_position"
    burn   <- d .: "burning_stage_position"
    stages <- d .: "stages"
    secs   <- mapM parseStage (stages :: [Object])
    pure SrsSystem
      { srsName          = nm
      , srsStartingStage = start
      , srsPassingStage  = pass
      , srsBurningStage  = burn
      , srsStageSeconds  = M.fromList (catMaybes secs)
      }
    where
      parseStage s = do
        pos <- s .: "position"
        ivl <- s .:? "interval"
        pure (fmap ((,) pos) ivl)

-- | The account's SRS. WaniKani exposes a collection (a legacy system
-- survives alongside the current one), ordered by id; the first is the one
-- new subjects use, and the difference between them does not reach far
-- enough to matter for a workload projection.
getSrsSystem :: String -> IO (Maybe SrsSystem)
getSrsSystem token = runApi $ do
  resp <- req
    GET
    (https "api.wanikani.com" /: "v2" /: "spaced_repetition_systems")
    NoReqBody
    jsonResponse
    (apiOpts token)
  pure $ case peData (responseBody resp :: PagedEnvelope SrsSystem) of
    (s:_) -> Just s
    []    -> Nothing

--------------------------------------------------------------------------------
-- Review history
--------------------------------------------------------------------------------

-- | A subject's lifetime answer record.
--
-- WaniKani only completes a review once the item has been answered right,
-- and records exactly one "correct" per completed review -- so
-- @meaning_correct@ /is/ the number of reviews the item has had, and the
-- incorrect counters are the misses along the way. (Verified against the
-- API: every item that burned without a single miss has @meaning_correct@
-- of exactly 8, one per stage.)
data ReviewStat = ReviewStat
  { rsSubjectId    :: SubjectId
  , rsReviews      :: Int
  , rsMeaningWrong :: Int
  , rsReadingWrong :: Int
  , rsHasReading   :: Bool
    -- ^ Whether the item is ever asked for a reading. Radicals are not, but
    -- WaniKani still mirrors their meaning counts into the reading fields
    -- with zero misses, which would silently flatter a reading-accuracy
    -- figure that counted them.
  } deriving (Show, Eq)

instance FromJSON ReviewStat where
  parseJSON = withObject "ReviewStat" $ \o -> do
    d      <- o .: "data"
    sid    <- d .: "subject_id"
    sType  <- d .: "subject_type"
    mc     <- d .: "meaning_correct"
    mi     <- d .: "meaning_incorrect"
    ri     <- d .: "reading_incorrect"
    st     <- parseSubjectType sType
    pure ReviewStat
      { rsSubjectId    = sid
      , rsReviews      = mc
      , rsMeaningWrong = mi
      , rsReadingWrong = ri
      , rsHasReading   = st /= Radical
      }

-- | How far along the ladder a subject is, and when it got there. The
-- timestamps are what make a projection checkable: they say how long items
-- really took, against which a model can only predict.
data Progress = Progress
  { pgSubjectId :: SubjectId
  , pgSrsStage  :: Int
  , pgStartedAt :: Maybe UTCTime
    -- ^ When the lesson was done, i.e. when the item entered the ladder.
  , pgBurnedAt  :: Maybe UTCTime
  } deriving (Show, Eq)

instance FromJSON Progress where
  parseJSON = withObject "Progress" $ \o -> do
    d       <- o .: "data"
    sid     <- d .: "subject_id"
    stage   <- d .: "srs_stage"
    started <- d .:? "started_at"
    burned  <- d .:? "burned_at"
    pure (Progress sid stage (started >>= iso8601ParseM) (burned >>= iso8601ParseM))

-- | Review statistics, one record per subject ever reviewed. With a
-- watermark, only the records that changed since it.
getReviewStatistics
  :: String -> Maybe UTCTime -> (Int -> IO ()) -> IO ([ReviewStat], Maybe UTCTime)
getReviewStatistics token =
  collectAll token (https "api.wanikani.com" /: "v2" /: "review_statistics") mempty

-- | Assignments, hidden subjects excluded (WaniKani retires the occasional
-- item; its history should not weigh on a forecast). With a watermark, only
-- the ones that changed since it.
getProgress
  :: String -> Maybe UTCTime -> (Int -> IO ()) -> IO ([Progress], Maybe UTCTime)
getProgress token =
  collectAll token (https "api.wanikani.com" /: "v2" /: "assignments") ("hidden" =: False)

-- | Follow a collection to its last page, reporting the running total as it
-- goes, and return the watermark to resume from next time.
--
-- These are the only calls in minaosou whose cost grows with how long the
-- user has been studying: a full sweep of an established account is a
-- dozen-odd pages /per endpoint/, enough that a few runs in quick succession
-- would breach WaniKani's 60-requests-per-minute budget on their own. Hence
-- both the progress reporting and the @updated_after@ watermark -- a repeat
-- run should cost a request or two, not thirty.
collectAll
  :: FromJSON a
  => String -> Url 'Https -> Option 'Https
  -> Maybe UTCTime -> (Int -> IO ()) -> IO ([a], Maybe UTCTime)
collectAll token endpoint params since progress = do
  firstPage <- runApi $ do
    resp <- req GET endpoint NoReqBody jsonResponse
              (params <> sinceParam <> apiOpts token)
    pure (responseBody resp)
  go [peData firstPage] (length (peData firstPage)) firstPage
  where
    sinceParam =
      maybe mempty (\t -> "updated_after" =: T.pack (iso8601Show t)) since

    go chunks n page = do
      progress n
      case peNextUrl page of
        -- An incremental fetch that matched nothing reports no watermark of
        -- its own; keep the one we asked from rather than resetting to a
        -- full sweep next time.
        Nothing  -> pure (concat (reverse chunks), peDataUpdatedAt page <|> since)
        Just url -> do
          next <- fetchPage token url
          go (peData next : chunks) (n + length (peData next)) next

--------------------------------------------------------------------------------
-- Subjects (to show prompts + accepted answers)
--------------------------------------------------------------------------------

data SubjectType = Radical | Kanji | Vocabulary | KanaVocabulary
  deriving (Show, Eq)

data Subject = Subject
  { subjId               :: SubjectId
  , subjType             :: SubjectType
  , subjLevel            :: Int
  , subjChars            :: Maybe Text
  , subjMeanings         :: [Text]       -- primary accepted meanings (what we display)
  , subjAuxWhitelist     :: [Text]
    -- ^ Extra meanings WaniKani accepts in its own reviews
    -- (@auxiliary_meanings@ of type @whitelist@) but does not display as the
    -- canonical answer, e.g. "Evade" for 避 (Dodge/Avoid) or "6" for 六.
    -- Without these, minaosou rejects answers WaniKani would have accepted and
    -- then reports them back as incorrect, lowering the SRS stage.
  , subjAuxBlacklist     :: [Text]
    -- ^ Meanings WaniKani explicitly refuses (@auxiliary_meanings@ of type
    -- @blacklist@), even when they would otherwise look acceptable.
  , subjUserSynonyms     :: [Text]
    -- ^ The user's own meaning synonyms for this subject. Not part of the
    -- subject endpoint's payload -- filled in from @study_materials@ (see
    -- 'getMeaningSynonyms') after the subject is fetched, and empty until
    -- then.
  , subjStudyMaterialId  :: Maybe StudyMaterialId
    -- ^ The id of this subject's @study_materials@ record, if one exists.
    -- Also filled in from @study_materials@ after fetching. Needed to update
    -- (PUT) the record when adding a synonym; 'Nothing' means the record must
    -- be created (POST) first. See 'putMeaningSynonyms'.
  , subjReadings         :: [Text]       -- accepted readings (kana/romaji depending on type)
  , subjAudioUrls        :: [Text]       -- pronunciation audio URLs (vocab only)
  , subjMeaningMnemonic  :: Maybe Text
  , subjReadingMnemonic  :: Maybe Text
  , subjComponentIds     :: [SubjectId]  -- radicals for kanji; kanji for vocab
  , subjAmalgamationIds  :: [SubjectId]  -- vocab for kanji; kanji for radical
  , subjVisuallySimilarIds :: [SubjectId] -- visually similar kanji (kanji only)
  , subjMeaningHint      :: Maybe Text
  , subjReadingHint      :: Maybe Text
    -- ^ The extra hints shown with a mnemonic in lessons (kanji only).
  , subjContextSentences :: [(Text, Text)]
    -- ^ Example sentences, Japanese and English (vocabulary only).
  , subjPartsOfSpeech    :: [Text]
  , subjLessonPosition   :: Int
    -- ^ Where WaniKani puts the subject among the lessons of its level.
  } deriving (Show, Eq)

-- | A context sentence: @{"ja": ..., "en": ...}@.
newtype ContextSentence = ContextSentence (Text, Text)

instance FromJSON ContextSentence where
  parseJSON = withObject "ContextSentence" $ \o ->
    curry ContextSentence <$> o .: "ja" <*> o .: "en"

newtype PronAudio = PronAudio { paUrl :: Text }

instance FromJSON PronAudio where
  parseJSON = withObject "PronAudio" $ \o -> PronAudio <$> o .: "url"

-- | One entry of a subject's @auxiliary_meanings@: a meaning plus whether
-- WaniKani accepts it (@whitelist@) or refuses it (@blacklist@).
data AuxMeaning = AuxMeaning
  { amMeaning :: Text
  , amType    :: Text
  } deriving (Show, Eq)

instance FromJSON AuxMeaning where
  parseJSON = withObject "AuxMeaning" $ \o ->
    AuxMeaning <$> o .: "meaning" <*> o .: "type"

instance FromJSON Subject where
  parseJSON = withObject "Subject" $ \o -> do
    sid <- o .: "id"
    obj <- o .: "object"
    st  <- parseSubjectType obj
    d   <- o .: "data"

    lvl   <- d .:  "level"
    chars <- d .:? "characters"

    meanings <- d .: "meanings" >>= parseAccepted "meaning"
    aux      <- d .:? "auxiliary_meanings" .!= []
    let auxOfType ty = [ amMeaning a | a <- aux, amType a == ty ]
    readings <- case st of
      Radical -> pure []
      _       -> d .:? "readings" >>= maybe (pure []) (parseAccepted "reading")

    let fetchAudio = maybe [] (map paUrl) <$> (d .:? "pronunciation_audios")
    audioUrls <- case st of
      Vocabulary     -> fetchAudio
      KanaVocabulary -> fetchAudio
      _              -> pure []

    mmnem   <- d .:? "meaning_mnemonic"
    rmnem   <- case st of
      Radical -> pure Nothing
      _       -> d .:? "reading_mnemonic"
    compIds <- case st of
      Radical -> pure []
      _       -> fromMaybe [] <$> (d .:? "component_subject_ids")
    amalgIds <- fromMaybe [] <$> (d .:? "amalgamation_subject_ids")
    simIds   <- case st of
      Kanji -> fromMaybe [] <$> (d .:? "visually_similar_subject_ids")
      _     -> pure []
    meaningHint <- d .:? "meaning_hint"
    readingHint <- d .:? "reading_hint"
    sentences   <- d .:? "context_sentences" .!= []
    speech      <- d .:? "parts_of_speech" .!= []
    position    <- d .:? "lesson_position" .!= 0

    pure Subject
      { subjId              = sid
      , subjType            = st
      , subjLevel           = lvl
      , subjChars           = chars
      , subjMeanings        = meanings
      , subjAuxWhitelist    = auxOfType "whitelist"
      , subjAuxBlacklist    = auxOfType "blacklist"
      , subjUserSynonyms    = []
      , subjStudyMaterialId = Nothing
      , subjReadings        = readings
      , subjAudioUrls       = audioUrls
      , subjMeaningMnemonic = mmnem
      , subjReadingMnemonic = rmnem
      , subjComponentIds    = compIds
      , subjAmalgamationIds = amalgIds
      , subjVisuallySimilarIds = simIds
      , subjMeaningHint      = meaningHint
      , subjReadingHint      = readingHint
      , subjContextSentences = [ p | ContextSentence p <- sentences ]
      , subjPartsOfSpeech    = speech
      , subjLessonPosition   = position
      }

parseSubjectType :: Text -> Parser SubjectType
parseSubjectType t =
  case t of
    "radical"         -> pure Radical
    "kanji"           -> pure Kanji
    "vocabulary"      -> pure Vocabulary
    "kana_vocabulary" -> pure KanaVocabulary
    _                 -> fail ("Unknown subject type: " <> T.unpack t)

-- Parse accepted answers from a list of objects like:
-- { "meaning": "...", "accepted_answer": true, ... }
parseAccepted :: Text -> [AesonObj] -> Parser [Text]
parseAccepted field xs =
  fmap catMaybes $ mapM (acceptedFrom field) xs

type AesonObj = Object

acceptedFrom :: Text -> AesonObj -> Parser (Maybe Text)
acceptedFrom field o = do
  acc <- o .: "accepted_answer"
  if acc
    then Just <$> o .: Key.fromText field
    else pure Nothing


-- Fetch subjects by IDs; chunk to avoid huge URLs.
getSubjectsByIds :: String -> [SubjectId] -> IO [Subject]
getSubjectsByIds token = fetchBySubjectIdsChunked token (https "api.wanikani.com" /: "v2" /: "subjects") "ids"

--------------------------------------------------------------------------------
-- Study materials (the user's own meaning synonyms)
--------------------------------------------------------------------------------

-- | A @study_materials@ record: the user's personal notes and synonyms for
-- one subject. Only the meaning synonyms are of interest here -- they are
-- answers the user deliberately told WaniKani to accept, so minaosou must
-- accept them too.
data StudyMaterial = StudyMaterial
  { smId              :: StudyMaterialId
  , smSubjectId       :: SubjectId
  , smMeaningSynonyms :: [Text]
  } deriving (Show, Eq)

instance FromJSON StudyMaterial where
  parseJSON = withObject "StudyMaterial" $ \o -> do
    d <- o .: "data"
    StudyMaterial
      <$> o .:  "id"
      <*> d .:  "subject_id"
      <*> d .:? "meaning_synonyms" .!= []

-- | Every study-material record the user has, keyed by subject. One call per
-- session; the collection is small (one record per subject the user has ever
-- annotated) but is paginated like every other WaniKani collection. Records
-- are kept even with no synonyms yet -- their id is still needed to update
-- (rather than re-create) the record when a synonym is later added. There is
-- at most one record per subject, so the keys never collide.
getMeaningSynonyms :: String -> IO (M.Map SubjectId StudyMaterial)
getMeaningSynonyms token = do
  firstPage <- runApi $ do
    resp <- req
      GET
      (https "api.wanikani.com" /: "v2" /: "study_materials")
      NoReqBody
      jsonResponse
      (apiOpts token)
    pure (responseBody resp :: PagedEnvelope StudyMaterial)
  materials <- collectPages token maxBound firstPage
  pure $ M.fromList [ (smSubjectId sm, sm) | sm <- materials ]

-- | Set a subject's meaning synonyms to @synonyms@ (the /complete/ new list --
-- WaniKani replaces the array, it does not append). Updates the existing
-- record when a 'StudyMaterialId' is given (PUT), otherwise creates one
-- (POST). Returns the record as WaniKani stored it, so the caller can read
-- back the canonical synonyms and the id of a freshly-created record.
putMeaningSynonyms :: String -> Maybe StudyMaterialId -> SubjectId -> [Text] -> IO StudyMaterial
putMeaningSynonyms token mSmId subjId synonyms = runApi $ do
  let endpoint = https "api.wanikani.com" /: "v2" /: "study_materials"
  resp <- case mSmId of
    Just smId' ->
      let body = object [ "study_material" .= object [ "meaning_synonyms" .= synonyms ] ]
      in req PUT (endpoint /: T.pack (show (unStudyMaterialId smId')))
             (ReqBodyJson body) jsonResponse (apiOpts token)
    Nothing ->
      let body = object
            [ "study_material" .= object
                [ "subject_id"       .= unSubjectId subjId
                , "meaning_synonyms" .= synonyms
                ]
            ]
      in req POST endpoint (ReqBodyJson body) jsonResponse (apiOpts token)
  pure (responseBody resp :: StudyMaterial)

-- | Fetch a resource keyed by subject id, chunked into groups of 100 to
-- avoid overlong URLs. Shared by 'getSubjectsByIds' and
-- 'getAssignmentsBySubjectIds', which differ only in the endpoint and the
-- query parameter name carrying the id list. Each chunk requests exactly
-- 100 specific ids, so (unlike 'getAvailableAssignments') the response
-- always fits in a single page.
fetchBySubjectIdsChunked :: FromJSON a => String -> Url 'Https -> Text -> [SubjectId] -> IO [a]
fetchBySubjectIdsChunked token endpoint paramName ids =
  fmap concat $ mapM (fetchChunk token endpoint paramName) (chunkN 100 ids)

fetchChunk :: FromJSON a => String -> Url 'Https -> Text -> [SubjectId] -> IO [a]
fetchChunk token endpoint paramName idsChunk = runApi $ do
  let idsParam = T.intercalate "," (map (T.pack . show . unSubjectId) idsChunk)

  resp <- req
    GET
    endpoint
    NoReqBody
    jsonResponse
    ( paramName =: idsParam <> apiOpts token )

  pure (peData (responseBody resp))

chunkN :: Int -> [a] -> [[a]]
chunkN n0 = go
  where
    n = max 1 n0
    go [] = []
    go xs =
      let (a, b) = splitAt n xs
      in a : go b

-- | Outcome of a review POST as reported by WaniKani. We trust their
-- ending_srs_stage rather than computing it locally so the displayed
-- result can never drift from what is actually persisted.
data ReviewResult = ReviewResult
  { rrEndingSrsStage    :: SrsStage
  , rrEndingSrsStageNum :: Int
  } deriving (Show, Eq)

newtype ReviewEnvelope = ReviewEnvelope { reEnding :: Int } deriving (Show)

instance FromJSON ReviewEnvelope where
  parseJSON = withObject "ReviewEnvelope" $ \o -> do
    d <- o .: "data"
    ReviewEnvelope <$> d .: "ending_srs_stage"

-- | The POST body for a review.
--
-- 'created_at' is omitted when 'Nothing', which is not the same as sending
-- the current time: WaniKani then stamps the review from *its own* clock.
-- That matters because it validates the field against that clock and rejects
-- anything in the future outright --
--
-- > {"error":"created_at must be in the acceptable time range","code":422}
--
-- -- so a client running even a few seconds fast fails every review it
-- submits. Observed on 2026-08-24: a machine ~10s ahead after 20 hours
-- without an NTP exchange had all 26 reviews of a batch rejected, and the
-- identical payload was accepted once the clock was corrected. A fresh
-- submission happens now by definition and has nothing to gain from naming
-- its own timestamp, so it doesn't.
--
-- A resubmitted one is the exception and does pass a time: it was answered
-- in an earlier session, and WaniKani schedules the next review from
-- 'created_at', so dropping it would move the whole schedule forward to the
-- retry. See 'PendingReviews.retryCreatedAt'.
reviewBody :: AssignmentId -> Int -> Int -> Maybe UTCTime -> Value
reviewBody assignmentId wrongMeaning wrongReading createdAt =
  object
    [ "review" .= object
        ( [ "assignment_id"             .= unAssignmentId assignmentId
          , "incorrect_meaning_answers" .= wrongMeaning
          , "incorrect_reading_answers" .= wrongReading
          ]
          <> [ "created_at" .= iso8601Show t | Just t <- [createdAt] ]
        )
    ]

createReview :: String -> AssignmentId -> Int -> Int -> Maybe UTCTime -> IO ReviewResult
createReview token assignmentId wrongMeaning wrongReading createdAt =
  runApiWith Once $ do
    let body = reviewBody assignmentId wrongMeaning wrongReading createdAt

    resp <- req
      POST
      (https "api.wanikani.com" /: "v2" /: "reviews")
      (ReqBodyJson body)
      jsonResponse
      (apiOpts token)

    let endingNum = reEnding (responseBody resp :: ReviewEnvelope)
    pure ReviewResult
      { rrEndingSrsStage    = srsStageFromInt endingNum
      , rrEndingSrsStageNum = endingNum
      }
