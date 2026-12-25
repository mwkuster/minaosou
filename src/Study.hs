{-# LANGUAGE ScopedTypeVariables #-}

-- | What a study session needs from outside the TUI: reviews that WaniKani
-- asked for, the lessons it has waiting, and practice on tracked leeches.
--
-- 'prepare' fetches a batch of an 'Activity' and returns it as a
-- 'Prepared': what the session shows, what it can do (submit, add a
-- synonym, look at the delivery), and what to record once it has been
-- left. The three activities share everything that is the same ('Env',
-- 'loadBatch', the session's data and settings) and differ only in where a
-- batch comes from and what its answers lead to.
module Study
  ( -- * Settings
    Settings(..)
  , reviewSettings
  , homeSettings
  , practiceSettings
  , lessonSettings
  , allItems
  , batchLimit
  , batchWritten

    -- * Running
  , Env(..)
  , newEnv
  , withSettings
  , withDelivery
  , Activity(..)
  , Prepared(..)
  , prepare

    -- * Reporting (pure)
  , SubmitTally(..)
  , submitTally
  , submitSummary
  , chooseLessons
  , lessonBatchSize
  , practiceRound
  , afterPracticeRound
  , referencedIds
  , fmtSub
  , fmtLeechPractice
  , fmtStart
  , subjLabel
  , applyStudyMaterials
  ) where

import qualified Api
import qualified Cli
import qualified Config
import qualified History
import qualified Outbox
import qualified SubmitWorker
import qualified Tui
import Util (shortErr)

import Control.Applicative ((<|>))
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, when)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (intercalate, nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Set as Set
import qualified Data.Text as T
import Data.Time (TimeZone, UTCTime, getCurrentTime, getCurrentTimeZone)
import System.IO (hFlush, hPutStrLn, stderr, stdout)

--------------------------------------------------------------------------------
-- Settings
--------------------------------------------------------------------------------

-- | How sessions are to be run, with every default already applied.
data Settings = Settings
  { sBatchSize     :: Int
    -- ^ Items per batch; 'allItems' for "all there are".
  , sRequeueAfter  :: Int
  , sAudioPlayer   :: Maybe String
  , sAudioAutoplay :: Bool
  , sDelivery      :: Tui.Delivery
  , sLessonBatch   :: Maybe Int
    -- ^ Lessons per batch. 'Nothing' takes the batch size set on WaniKani.
  , sTtsCommand    :: Maybe String
  } deriving (Show, Eq)

-- | Settings for @minaosou study@: the command line over the config file
-- over the defaults.
reviewSettings :: Config.MinaosouConfig -> Cli.StudyOpts -> Settings
reviewSettings cfg opts = (practiceSettings cfg)
  { sBatchSize    = configuredBatch (Cli.studyBatchSize opts <|> Config.cfgBatchSize cfg)
  , sRequeueAfter = fromMaybe Config.defaultRequeueAfter
                      (Cli.studyRequeueAfter opts <|> Config.cfgRequeueAfter cfg)
  -- On unless the config file turns it off: since 2.0 each review goes out
  -- as its item is completed, which is what lets leaving a session part-way
  -- keep what was done.
  , sDelivery     = if Cli.studySubmitAsYouGo opts
                         || fromMaybe Config.defaultSubmitAsYouGo (Config.cfgSubmitAsYouGo cfg)
                      then Tui.AsCompleted
                      else Tui.AtEnd
  }

-- | Settings for a run that starts on Home, where every activity can be
-- chosen and there is no command line to overrule the config file.
homeSettings :: Config.MinaosouConfig -> Settings
homeSettings cfg = reviewSettings cfg Cli.noStudyOpts

-- | Settings for @minaosou lessons@: the command line over the config file
-- over the batch size set on WaniKani (applied when the batch is fetched).
lessonSettings :: Config.MinaosouConfig -> Cli.LessonsOpts -> Settings
lessonSettings cfg opts = (practiceSettings cfg)
  { sLessonBatch = Cli.lessonsCount opts <|> Config.cfgLessonBatchSize cfg }

-- | Settings for @minaosou leeches --study@, which has no options of its
-- own: the config file over the defaults.
practiceSettings :: Config.MinaosouConfig -> Settings
practiceSettings cfg = Settings
  { sBatchSize     = configuredBatch (Config.cfgBatchSize cfg)
  , sRequeueAfter  = fromMaybe Config.defaultRequeueAfter (Config.cfgRequeueAfter cfg)
  , sAudioPlayer   = Config.cfgAudioPlayer cfg
  , sAudioAutoplay = fromMaybe Config.defaultAudioAutoplay (Config.cfgAudioAutoplay cfg)
  , sDelivery      = Tui.AtEnd
  , sLessonBatch   = Config.cfgLessonBatchSize cfg
  , sTtsCommand    = Config.cfgTtsCommand cfg
  }

configuredBatch :: Maybe Int -> Int
configuredBatch = batchLimit . fromMaybe Config.defaultBatchSize

-- | "All there are", as a number of items to take.
allItems :: Int
allItems = maxBound

-- | A batch size as people write it, where 0 means "all there are", as the
-- number of items to take; and back. These two are the only places that
-- know how "all" is spelled on either side.
batchLimit :: Int -> Int
batchLimit 0 = allItems
batchLimit n = n

batchWritten :: Int -> Int
batchWritten n = if n == allItems then 0 else n

--------------------------------------------------------------------------------
-- Environment
--------------------------------------------------------------------------------

-- | What every session of a run shares.
data Env = Env
  { envToken     :: String
  , envSettings  :: Settings
  , envUser      :: Api.User
  , envTZ        :: TimeZone
  , envMaterials :: IORef (M.Map Api.SubjectId Api.StudyMaterial)
    -- ^ The user's study materials, which is where their meaning synonyms
    -- live. Fetched once, and kept current as synonyms are added: the next
    -- batch has to see a synonym added during this one. It decides what is
    -- accepted, and adding a second synonym sends WaniKani the complete
    -- list, so a stale copy would wipe out the first.
  , envSubjects  :: IORef (M.Map Api.SubjectId Api.Subject)
    -- ^ Every subject fetched so far this run. Subjects are reference data
    -- that does not change within a run, and the same kanji and radicals
    -- turn up around batch after batch; each is fetched once. Kept without
    -- the user's synonyms, which 'subjectsFor' adds as they stand.
  , envPractice  :: IORef (Maybe [Api.SubjectId])
    -- ^ The leeches still to practise this run, worst first; 'Nothing'
    -- until practice is first started.
  }

newEnv :: String -> Settings -> IO Env
newEnv token settings =
  Env token settings
    <$> Api.getUser token
    <*> getCurrentTimeZone
    <*> (Api.getMeaningSynonyms token >>= newIORef)
    <*> newIORef M.empty
    <*> newIORef Nothing

-- | These subjects, fetched only if this run has not seen them yet, with
-- the user's current synonyms. Ids WaniKani does not know are left out.
subjectsFor :: Env -> [Api.SubjectId] -> IO [Api.Subject]
subjectsFor env ids = do
  known <- readIORef (envSubjects env)
  let missing = nub [ i | i <- ids, not (i `M.member` known) ]
  fetched <- if null missing then pure [] else Api.getSubjectsByIds (envToken env) missing
  cache <- atomicModifyIORef' (envSubjects env) $ \m ->
    let m' = M.union m (M.fromList [ (Api.subjId x, x) | x <- fetched ]) in (m', m')
  materials <- readIORef (envMaterials env)
  pure (applyStudyMaterials materials (mapMaybe (`M.lookup` cache) ids))

-- | The same run with changed settings (from the Settings screen).
withSettings :: Settings -> Env -> Env
withSettings settings env = env { envSettings = settings }

--------------------------------------------------------------------------------
-- Preparing a session
--------------------------------------------------------------------------------

-- | What a session can be about.
data Activity = ReviewsActivity | LessonsActivity | PracticeActivity
  deriving (Show, Eq)

-- | A session ready to be shown: what it is about, what it can do, and what
-- to do with its outcome once it has been left.
data Prepared = Prepared
  { pConfig :: Tui.StudyConfig
  , pData   :: Tui.SessionData
  , pIO     :: Tui.SessionIO
  , pFinish :: Tui.SessionOutcome -> IO ()
  }

-- | The next batch of this activity, ready to be shown; 'Nothing' when
-- there is nothing to do. Makes network requests: run it off the UI thread.
prepare :: Env -> SubmitWorker.Worker -> Activity -> IO (Maybe Prepared)
prepare env worker activity = case activity of
  ReviewsActivity -> fmap reviews <$> prepareReviewBatch env worker
  LessonsActivity -> fmap lessons <$> prepareLessonBatch env worker
  PracticeActivity -> preparePractice env
  where
    reviews batch = Prepared
      { pConfig = studyConfig env (Tui.Reviews (sDelivery (envSettings env)))
      , pData   = sessionData env batch
      , pIO     = sessionIO reviewFlow env worker batch
      , pFinish = recordReviewSession batch
      }
    lessons batch = Prepared
      { pConfig = studyConfig env Tui.Lessons
      , pData   = sessionData env batch
      , pIO     = sessionIO lessonFlow env worker batch
      , pFinish = const (pure ())
      }

-- | Add a meaning synonym on WaniKani, and remember it.
addSynonym :: Env -> Api.SubjectId -> Maybe Api.StudyMaterialId -> [T.Text] -> IO Api.StudyMaterial
addSynonym env subjectId materialId synonyms = do
  sm <- Api.putMeaningSynonyms (envToken env) materialId subjectId synonyms
  modifyIORef' (envMaterials env) (M.insert subjectId sm)
  pure sm

refreshSummary :: Env -> IO (UTCTime, Api.Summary)
refreshSummary env = (,) <$> getCurrentTime <*> Api.getSummary (envToken env)

--------------------------------------------------------------------------------
-- Batches
--------------------------------------------------------------------------------

-- | The items of one session and everything known about them.
data Batch = Batch
  { bSubjects  :: [Api.Subject]
  , bContext   :: M.Map Api.SubjectId Api.Subject
  , bSubjToAsg :: M.Map Api.SubjectId Api.Assignment
  , bAsgToInfo :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  , bHistory   :: M.Map Api.SubjectId History.LeechEntry
    -- ^ The leech history as it stood when the batch was put together.
  }

-- | Fetch what a session on these subjects needs.
loadBatch :: Env -> [Api.SubjectId] -> [Api.Assignment] -> IO Batch
loadBatch env subjectIds assignments =
  subjectsFor env subjectIds >>= \subjects -> loadBatchOf env subjects assignments

-- | 'loadBatch' for subjects already fetched -- by 'subjectsFor', which is
-- what gives them the user's synonyms.
loadBatchOf :: Env -> [Api.Subject] -> [Api.Assignment] -> IO Batch
loadBatchOf env subjects assignments = do
  context   <- fetchSubjectContext env subjects
  history   <- History.loadHistory
  let subjToAsg = M.fromList [ (Api.asSubjectId a, a) | a <- assignments ]
  pure Batch
    { bSubjects  = subjects
    , bContext   = context
    , bSubjToAsg = subjToAsg
    , bAsgToInfo = M.fromList
        [ (Api.asId asg, (subj, asg))
        | subj <- subjects
        , Just asg <- [M.lookup (Api.subjId subj) subjToAsg]
        ]
    , bHistory   = history
    }

studyConfig :: Env -> Tui.SessionKind -> Tui.StudyConfig
studyConfig env kind = Tui.StudyConfig
  { Tui.scRequeueAfter  = sRequeueAfter settings
  , Tui.scAudioPlayer   = sAudioPlayer settings
  , Tui.scTtsCommand    = sTtsCommand settings
  , Tui.scAudioAutoplay = sAudioAutoplay settings
  , Tui.scKind          = kind
  }
  where settings = envSettings env

sessionData :: Env -> Batch -> Tui.SessionData
sessionData env batch = Tui.SessionData
  { Tui.sdUser        = envUser env
  , Tui.sdTZ          = envTZ env
  , Tui.sdSubjects    = bSubjects batch
  , Tui.sdAllSubjects = bContext batch
  , Tui.sdSubjToAsg   = bSubjToAsg batch
  , Tui.sdPriorWrong  = History.historyCounts (bHistory batch)
  }

--------------------------------------------------------------------------------
-- Reviews
--------------------------------------------------------------------------------

-- | Run an action with the review delivery going in the background: the
-- outbox loaded, a worker started on what it held, and on the way out a
-- word about anything still unsent.
withDelivery :: Env -> (SubmitWorker.Worker -> IO a) -> IO a
withDelivery env act = do
  -- Reviews an earlier run answered but did not get to WaniKani. The worker
  -- starts with them queued, so they go out in the background while this
  -- session is already under way.
  loaded <- Outbox.loadOutbox
  reportOutboxLoad loaded
  SubmitWorker.withWorker (workerDeps (envToken env) loaded) (Outbox.ldEntries loaded) $ \worker ->
    -- Whichever request the limiter holds back -- one of the worker's or the
    -- status refresh after a batch -- the worker's snapshot is where the TUI
    -- reads the countdown from.
    Api.withThrottleListener (SubmitWorker.noteThrottled worker) $
      -- Also on the way out of a failure (say, the next batch could not be
      -- fetched): that is exactly when someone needs telling that their
      -- unsent reviews are safe.
      act worker `finally` farewell worker

workerDeps :: String -> Outbox.Loaded -> SubmitWorker.Deps
workerDeps token loaded = SubmitWorker.Deps
  { SubmitWorker.dSend = \e stamp -> case Outbox.eWhat e of
      Outbox.Review wrongMeaning wrongReading ->
        SubmitWorker.Reviewed <$>
          Api.createReview token (Outbox.eAssignment e) wrongMeaning wrongReading stamp
      Outbox.Start ->
        SubmitWorker.Started <$ Api.startAssignment token (Outbox.eAssignment e) stamp
  -- "Is it still waiting for this?" -- for a review, still due; for a start,
  -- still in the lesson queue. A 422 on an entry no longer waiting means an
  -- earlier attempt got through.
  , SubmitWorker.dStillOpen = \kind ids -> case kind of
      Outbox.ReviewKind -> do
        now <- getCurrentTime
        Api.getStillAvailableAssignmentIds token now ids
      Outbox.StartKind -> Api.getStillInLessonQueue token ids
  -- Entries this version cannot read ride along on every write.
  , SubmitWorker.dPersist  = Outbox.saveOutbox (Outbox.ldForeign loaded)
  , SubmitWorker.dNow      = getCurrentTime
  , SubmitWorker.dBackoff  = SubmitWorker.defaultBackoff
  , SubmitWorker.dWaveSize = SubmitWorker.defaultWaveSize
  }

-- | The next batch of reviews, or 'Nothing' when none are due.
prepareReviewBatch :: Env -> SubmitWorker.Worker -> IO (Maybe Batch)
prepareReviewBatch env worker = do
  SubmitWorker.beginBatch worker
  due <- dueAssignments env worker
  if null due
    then pure Nothing
    else Just <$> loadBatch env (map Api.asSubjectId due) due

-- | The assignments due for review, up to a batch's worth, without those
-- that already have a review in the outbox.
--
-- Such an assignment stays "available" on WaniKani until its review lands.
-- It is left out, so nothing already answered is asked again. The outbox is
-- read /before/ asking what is due: a review delivered in between is then
-- merely left out of this batch, never asked twice.
dueAssignments :: Env -> SubmitWorker.Worker -> IO [Api.Assignment]
dueAssignments env worker = do
  inOutbox <- SubmitWorker.outboxIds worker Outbox.ReviewKind
  now      <- getCurrentTime
  due      <- Api.getAvailableAssignments (envToken env) now (sBatchSize (envSettings env))
  pure (filter (\a -> not (Api.asId a `Set.member` inOutbox)) due)

-- | What differs between handing over reviews and handing over lessons: the
-- kind of outbox entry, the word for what happened, and how to tell whether
-- there is more to do.
data Flow = Flow
  { flKind  :: Outbox.Kind
  , flEntry :: UTCTime -> Tui.Submission -> Outbox.Entry
  , flVerb  :: String
    -- ^ "Submitted" / "Started"
  , flMore  :: Env -> SubmitWorker.Worker -> UTCTime -> IO (String, Bool)
    -- ^ After a batch: what is left to say, and whether there is a next
    -- batch.
  }

reviewFlow :: Flow
reviewFlow = Flow
  { flKind  = Outbox.ReviewKind
  , flEntry = toEntry
  , flVerb  = "Submitted"
  , flMore  = \env worker now -> do
      summary <- Api.getSummary (envToken env)
      due     <- dueAssignments env worker
      pure (". Reviews available now: " <> show (Api.reviewsAvailableNow now summary), not (null due))
  }

lessonFlow :: Flow
lessonFlow = Flow
  { flKind  = Outbox.StartKind
  , flEntry = \at s -> Outbox.startEntry at (Tui.subAssignmentId s)
  , flVerb  = "Started"
  , flMore  = \env worker _ -> do
      waiting <- waitingLessons env worker
      pure (". Lessons waiting: " <> show (length waiting), not (null waiting))
  }

sessionIO :: Flow -> Env -> SubmitWorker.Worker -> Batch -> Tui.SessionIO
sessionIO flow env worker batch = Tui.SessionIO
  { Tui.sioSync = Tui.SyncHooks
      { Tui.shEnqueue = \sub -> do
          answeredAt <- getCurrentTime
          SubmitWorker.enqueue worker [flEntry flow answeredAt sub]
      , Tui.shRetryNow = SubmitWorker.retryNow worker
      , Tui.shPoll     = pollSync (flKind flow) worker (bAsgToInfo batch)
      }
  , Tui.sioRefreshSummary = refreshSummary env
  , Tui.sioSubmitBatch    = submitBatch flow env worker batch
  , Tui.sioAddSynonym     = addSynonym env
  }

-- | Submit a batch: reviews, or lesson starts.
--
-- Runs in a thread the TUI forked, with no other safety net, so nothing may
-- escape it: an exception here would otherwise end the submission without a
-- word on screen. The entries themselves are past harm by then -- 'enqueue'
-- has them on disk before anything else happens.
submitBatch
  :: Flow -> Env -> SubmitWorker.Worker -> Batch
  -> (Tui.SubmitStep -> IO ()) -> [Tui.Submission] -> IO Tui.SubmitResult
submitBatch flow env worker batch report subs = do
  r <- try (submitBatchCore flow env worker batch report subs)
  case r of
    Right result -> pure result
    Left (e :: SomeException) ->
      pure Tui.SubmitResult
        { Tui.srMessage = "Submit failed unexpectedly: " <> shortErr e
        , Tui.srHasMore = False
        , Tui.srDetails = []
        , Tui.srPending = 0
        }

-- | Hand every entry of the batch to the worker and wait for what becomes
-- of them. Handed over as they were completed, most are long delivered by
-- now and 'enqueue' skips them; otherwise this is where they are first
-- handed over. Either way it is the same path, and the same guarantees.
submitBatchCore
  :: Flow -> Env -> SubmitWorker.Worker -> Batch
  -> (Tui.SubmitStep -> IO ()) -> [Tui.Submission] -> IO Tui.SubmitResult
submitBatchCore flow env worker batch report subs = do
  ts <- getCurrentTime
  SubmitWorker.enqueue worker (map (flEntry flow ts) subs)
  let keyOf s = (flKind flow, Tui.subAssignmentId s)
  outcomes <- SubmitWorker.awaitSettled worker (map keyOf subs) (report Tui.ReviewPosted)
  let outcomeOf s = M.lookup (keyOf s) outcomes
      details     = [ (Tui.subAssignmentId s, lineFor (flKind flow) (bAsgToInfo batch) s (outcomeOf s)) | s <- subs ]
      tally       = submitTally (map outcomeOf subs)
      submitMsg   = submitSummary (flVerb flow) tally
      result msg hasMore = Tui.SubmitResult
        { Tui.srMessage = msg
        , Tui.srHasMore = hasMore
        , Tui.srDetails = details
        , Tui.srPending = stPending tally
        }
  if stPending tally > 0
    -- The link is down; asking what else there is now would only wait out
    -- the same failure. The TUI asks for this result again once the rest is
    -- through.
    then pure (result submitMsg False)
    else do
      now <- getCurrentTime
      -- The entries above are already sent; don't let a network blip on
      -- this trailing status check throw away those per-item results.
      status <- try (flMore flow env worker now)
      pure $ case status of
        Right (more, hasMore) -> result (submitMsg <> more) hasMore
        Left (e :: SomeException) ->
          result (submitMsg <> ". (could not check what is left: " <> shortErr e <> ")") False

-- | Write a session's misses into the leech history. 'Nothing' means no
-- review of the batch was handed over, and nothing is recorded.
recordReviewSession :: Batch -> Tui.SessionOutcome -> IO ()
recordReviewSession batch outcome =
  forM_ (Tui.soWrongCounts outcome) $ \counts -> do
    now <- getCurrentTime
    History.saveHistory (History.mergeSession now counts (bHistory batch))

-- | A review as the outbox stores it. The time is when it was handed over,
-- which a later retry passes on as @created_at@ ('Outbox.retryStamp'); a
-- first attempt made right away names no time at all.
toEntry :: UTCTime -> Tui.Submission -> Outbox.Entry
toEntry ts s =
  Outbox.reviewEntry ts (Tui.subAssignmentId s) (Tui.subWrongMeaning s) (Tui.subWrongReading s)

-- | What the TUI shows of the delivery: the worker's state, and the
-- Done-screen line of each review of this batch that has an outcome. One
-- that does not belong to the batch on screen (left over from an earlier
-- run) only shows up in the counts.
pollSync
  :: Outbox.Kind
  -> SubmitWorker.Worker
  -> M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> IO (SubmitWorker.Snapshot, M.Map Api.AssignmentId String)
pollSync kind worker asgToInfo = do
  snap     <- SubmitWorker.snapshot worker
  outcomes <- SubmitWorker.outcomes worker
  pure ( snap
       , M.fromList
           [ (aid, lineFor kind asgToInfo (submissionOf e) (Just outcome))
           | ((k, aid), (e, outcome)) <- M.toList outcomes
           , k == kind
           , aid `M.member` asgToInfo
           ]
       )
  where
    submissionOf e = case Outbox.eWhat e of
      Outbox.Review wm wr -> Tui.Submission (Outbox.eAssignment e) wm wr
      Outbox.Start        -> Tui.Submission (Outbox.eAssignment e) 0 0

-- | A Done-screen line for an entry of this kind.
lineFor
  :: Outbox.Kind
  -> M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> Tui.Submission -> Maybe SubmitWorker.Outcome -> String
lineFor Outbox.ReviewKind = fmtSub
lineFor Outbox.StartKind  = fmtStart

-- | Say so when the outbox was not found the way it was left: reviews still
-- to be sent, entries from a newer version, or a file that had to be moved
-- out of the way.
reportOutboxLoad :: Outbox.Loaded -> IO ()
reportOutboxLoad loaded = do
  let entries = Outbox.ldEntries loaded
  when (not (null entries)) $
    putStrLn $ "Sending " <> show (length entries)
            <> " item(s) an earlier session could not get to WaniKani."
  when (not (null (Outbox.ldForeign loaded))) $
    hPutStrLn stderr $ "Note: the outbox holds " <> show (length (Outbox.ldForeign loaded))
                    <> " entry(ies) this version of minaosou does not understand. They are left in place."
  forM_ (Outbox.ldSetAside loaded) $ \aside ->
    hPutStrLn stderr $ "Warning: the outbox file could not be read and has been moved to " <> aside
                    <> ". Reviews it held have not been sent."

-- | Before the program exits: give reviews that are on their way a moment
-- to arrive, then say what is left. Anything left is in the outbox file and
-- goes out at the start of the next run.
farewell :: SubmitWorker.Worker -> IO ()
farewell worker = do
  before <- SubmitWorker.snapshot worker
  when (SubmitWorker.snQueued before > 0 && SubmitWorker.snLink before == SubmitWorker.Online) $ do
    putStrLn ("Sending " <> show (SubmitWorker.snQueued before) <> " remaining item(s) to WaniKani…")
    hFlush stdout
  after <- SubmitWorker.drain worker farewellSeconds
  path  <- Outbox.outboxPath
  when (SubmitWorker.snQueued after > 0) $
    putStrLn $ show (SubmitWorker.snQueued after)
            <> " item(s) could not be sent to WaniKani yet. They are saved in " <> path
            <> " and will be sent the next time you run minaosou."
  when (SubmitWorker.snRefused after > 0) $
    putStrLn $ show (SubmitWorker.snRefused after)
            <> " item(s) were refused by WaniKani. They are kept in " <> path
            <> " for another try next run."
  when (SubmitWorker.snDropped after > 0) $
    putStrLn $ show (SubmitWorker.snDropped after)
            <> " item(s) were refused by WaniKani a second time and have been dropped."
            <> " They will come up again."
  forM_ (SubmitWorker.snDiskError after) $ \err ->
    hPutStrLn stderr ("Warning: could not write " <> path <> ": " <> err)

-- | How long 'farewell' waits. Long enough for requests already in flight,
-- short enough that quitting still feels like quitting.
farewellSeconds :: Double
farewellSeconds = 15

--------------------------------------------------------------------------------
-- Lessons
--------------------------------------------------------------------------------

-- | The lessons WaniKani has waiting, minus those already learned and
-- waiting in the outbox to be started, and above what the subscription
-- grants. Each with its level.
waitingLessons :: Env -> SubmitWorker.Worker -> IO [(Api.Assignment, Int)]
waitingLessons env worker = do
  inOutbox <- SubmitWorker.outboxIds worker Outbox.StartKind
  queue    <- Api.getLessonQueue (envToken env)
  let cap = min (Api.userLevel (envUser env)) (Api.userMaxLevelGranted (envUser env))
  pure [ (a, lvl) | (a, lvl) <- queue
                  , not (Api.asId a `Set.member` inOutbox)
                  , lvl == 0 || lvl <= cap ]

-- | The next batch of lessons, in WaniKani's order, or 'Nothing' when none
-- are waiting.
prepareLessonBatch :: Env -> SubmitWorker.Worker -> IO (Maybe Batch)
prepareLessonBatch env worker = do
  SubmitWorker.beginBatch worker
  waiting <- waitingLessons env worker
  let size = lessonBatchSize env
      -- Only the levels that can contribute to this batch need their
      -- subjects fetched to be put in order.
      candidates = takeLevelsFor size waiting
  if null candidates
    then pure Nothing
    else do
      subjects <- subjectsFor env (map (Api.asSubjectId . fst) candidates)
      let chosen = chooseLessons size subjects
          chosenIds = Set.fromList (map Api.subjId chosen)
      Just <$> loadBatchOf env chosen
                 [ a | (a, _) <- candidates, Api.asSubjectId a `Set.member` chosenIds ]

lessonBatchSize :: Env -> Int
lessonBatchSize env =
  max 1 (fromMaybe defaultLessonBatch
           (sLessonBatch (envSettings env) <|> Api.userLessonsBatchSize (envUser env)))

-- | WaniKani's own default.
defaultLessonBatch :: Int
defaultLessonBatch = 5

-- | Every waiting lesson at the levels the first @n@ of them reach.
takeLevelsFor :: Int -> [(Api.Assignment, Int)] -> [(Api.Assignment, Int)]
takeLevelsFor n waiting = case drop (n - 1) (sortOn snd waiting) of
  []             -> waiting
  ((_, top) : _) -> [ w | w@(_, lvl) <- waiting, lvl <= top ]

-- | The first @n@ subjects in the order WaniKani teaches them.
chooseLessons :: Int -> [Api.Subject] -> [Api.Subject]
chooseLessons n = take n . Api.lessonOrder

--------------------------------------------------------------------------------
-- Leech practice
--------------------------------------------------------------------------------

-- | The next round of leech practice, worst first, a batch at a time.
--
-- Unlike reviews, the items come straight from the leech history rather
-- than from what WaniKani says is due, and nothing is submitted: finishing
-- a round only records it locally, so that a clean answer can let a leech
-- drop off the list (see 'History.applyPracticeSession').
--
-- Preparing a round leaves the queue where it is. The queue only moves on
-- when a round is finished ('afterPracticeRound'), so a round that was
-- prepared and never shown -- Esc on the loading screen -- or shown and
-- abandoned is simply the next round again.
preparePractice :: Env -> IO (Maybe Prepared)
preparePractice env = do
  queued <- readIORef (envPractice env)
  queue <- case queued of
    Just ids -> pure ids
    Nothing  -> do
      history <- History.loadHistory
      pure (map History.leSubjectId
              (sortOn (negate . History.leechWeight) (M.elems (History.activeLeeches history))))
  let (batchIds, moreToCome) = practiceRound (sBatchSize (envSettings env)) queue
  if null batchIds
    then writeIORef (envPractice env) Nothing >> pure Nothing
    else do
      writeIORef (envPractice env) (Just queue)
      assignments <- Api.getAssignmentsBySubjectIds (envToken env) batchIds
      batch <- loadBatch env batchIds assignments
      pure $ Just Prepared
        { pConfig = studyConfig env Tui.LeechPractice
        , pData   = sessionData env batch
        , pIO     = practiceIO env batch moreToCome
        , pFinish = \outcome -> do
            now <- getCurrentTime
            -- 'Nothing' means the practice round was abandoned before
            -- finishing; leave the leech history untouched rather than
            -- retiring subjects that were never fully answered.
            forM_ (Tui.soWrongCounts outcome) $ \counts ->
              History.saveHistory
                (History.applyPracticeSession now batchIds counts (bHistory batch))
            modifyIORef' (envPractice env)
              (afterPracticeRound (isJust (Tui.soWrongCounts outcome)) batchIds)
        }

-- | The next round from the queue of leeches still to practise: its items,
-- and whether more follow it.
practiceRound :: Int -> [Api.SubjectId] -> ([Api.SubjectId], Bool)
practiceRound size queue = (batch, not (null rest))
  where (batch, rest) = splitAt size queue

-- | The queue once a round has been left. The items of a finished round
-- leave it; an abandoned round stays at the front, to come back first. A
-- queue with nothing left is forgotten, so that the next practice starts
-- again from the leech history as it then stands.
afterPracticeRound :: Bool -> [Api.SubjectId] -> Maybe [Api.SubjectId] -> Maybe [Api.SubjectId]
afterPracticeRound finished batchIds queue
  | not finished = queue
  | otherwise    = case filter (`notElem` batchIds) <$> queue of
      Just [] -> Nothing
      rest    -> rest

practiceIO :: Env -> Batch -> Bool -> Tui.SessionIO
practiceIO env batch moreToCome = Tui.SessionIO
  { Tui.sioSync           = Tui.noSync
  , Tui.sioRefreshSummary = refreshSummary env
  , Tui.sioSubmitBatch    = \_ subs ->
      pure Tui.SubmitResult
        { Tui.srMessage = "Practice recorded locally (not submitted to WaniKani)."
        , Tui.srHasMore = moreToCome
        , Tui.srDetails = [ (Tui.subAssignmentId s, fmtLeechPractice (bAsgToInfo batch) s) | s <- subs ]
        , Tui.srPending = 0
        }
  , Tui.sioAddSynonym     = addSynonym env
  }

--------------------------------------------------------------------------------
-- Subjects
--------------------------------------------------------------------------------

-- | Fill in each subject's user synonyms and study-material id from the
-- user's study materials.
applyStudyMaterials :: M.Map Api.SubjectId Api.StudyMaterial -> [Api.Subject] -> [Api.Subject]
applyStudyMaterials sms = map patch
  where
    patch s = case M.lookup (Api.subjId s) sms of
      Just sm -> s { Api.subjUserSynonyms    = Api.smMeaningSynonyms sm
                   , Api.subjStudyMaterialId = Just (Api.smId sm)
                   }
      Nothing -> s

-- | Fetch the extra subjects referenced by a batch of subjects being
-- studied -- component kanji/radicals, the radicals of those component
-- kanji, vocabulary that uses a kanji, and visually-similar kanji -- and
-- build a lookup map covering both the batch itself and everything
-- referenced from it. Used to render the Ctrl-a overlay and wrong-answer
-- hints.
--
-- Two fetches at most: everything the batch names itself in one, and then
-- the one level deeper that is only known once that has arrived.
fetchSubjectContext :: Env -> [Api.Subject] -> IO (M.Map Api.SubjectId Api.Subject)
fetchSubjectContext env subjects = do
  referenced <- subjectsFor env (referencedIds subjects)
  -- The radicals each component kanji is itself built from, so the Ctrl-a
  -- overlay can show a vocabulary's component kanji together with their
  -- radical composition. Radicals repeat heavily across kanji, so most of
  -- these are known already.
  let known        = Set.fromList (map Api.subjId (subjects ++ referenced))
      componentIds = Set.fromList (concatMap Api.subjComponentIds subjects)
      radicalIds   = nub
        [ rid
        | c <- referenced
        , Api.subjId c `Set.member` componentIds
        , Api.subjType c == Api.Kanji
        , rid <- Api.subjComponentIds c
        , not (rid `Set.member` known)
        ]
  radicals <- subjectsFor env radicalIds
  pure $ M.fromList
    [ (Api.subjId s, s) | s <- subjects ++ referenced ++ radicals ]

-- | The subjects a batch names itself: what each item is built from, and
-- for a kanji the vocabulary that uses it and the kanji that look like it.
referencedIds :: [Api.Subject] -> [Api.SubjectId]
referencedIds subjects = nub $
     concatMap Api.subjComponentIds subjects
  ++ [ rid
     | s <- subjects
     , Api.subjType s == Api.Kanji
     , rid <- Api.subjAmalgamationIds s ++ Api.subjVisuallySimilarIds s
     ]

--------------------------------------------------------------------------------
-- Reporting
--------------------------------------------------------------------------------

-- | How a batch's reviews fared, for the one-line summary.
data SubmitTally = SubmitTally
  { stDelivered :: Int
  , stAlready   :: Int  -- ^ WaniKani had them from an earlier attempt
  , stRefused   :: Int
  , stDropped   :: Int  -- ^ refused once too often; the item will be asked again
  , stPending   :: Int  -- ^ no outcome yet: saved, still being retried
  } deriving (Show, Eq)

submitTally :: [Maybe SubmitWorker.Outcome] -> SubmitTally
submitTally os = SubmitTally
  { stDelivered = length [ () | Just (SubmitWorker.Delivered _) <- os ]
  , stAlready   = length [ () | Just SubmitWorker.AlreadyRecorded <- os ]
  , stRefused   = length [ () | Just (SubmitWorker.Refused _) <- os ]
  , stDropped   = length [ () | Just (SubmitWorker.Dropped _) <- os ]
  , stPending   = length [ () | Nothing <- os ]
  }

-- | e.g. @Submitted 18 (2 not sent yet -- saved, retrying)@.
submitSummary :: String -> SubmitTally -> String
submitSummary verb tally =
  verb <> " " <> show (stDelivered tally)
  <> (if null notes then "" else " (" <> intercalate ", " notes <> ")")
  where
    notes =
         [ show (stAlready tally) <> " already recorded on WaniKani" | stAlready tally > 0 ]
      ++ [ show (stRefused tally) <> " refused, kept for next run"   | stRefused tally > 0 ]
      ++ [ show (stDropped tally) <> " refused again and dropped"    | stDropped tally > 0 ]
      ++ [ show (stPending tally) <> " not sent yet -- saved, retrying" | stPending tally > 0 ]

-- | "name  status" for a submission, e.g. "字 (word)  incorrect (m:1 r:0)".
-- Shared base for 'fmtSub' (appends the resulting WaniKani SRS stage) and
-- 'fmtLeechPractice' (a practice round has no WaniKani submission, so
-- nothing to append).
fmtSubBase :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment) -> Tui.Submission -> String
fmtSubBase asgToInfo s =
  let wrongTotal = Tui.subWrongMeaning s + Tui.subWrongReading s
      name =
        case M.lookup (Tui.subAssignmentId s) asgToInfo of
          Just (subj, _) -> subjLabel subj
          Nothing        -> "assignment #" <> show (Tui.subAssignmentId s)
      status
        | wrongTotal == 0 = "correct"
        | otherwise       = "incorrect"
                         <> " (m:" <> show (Tui.subWrongMeaning s)
                         <> " r:" <> show (Tui.subWrongReading s) <> ")"
  in name <> "  " <> status

fmtSub
  :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> Tui.Submission
  -> Maybe SubmitWorker.Outcome
  -> String
fmtSub asgToInfo s outcome =
  fmtSubBase asgToInfo s <> suffix
  where
    suffix = case outcome of
      Just (SubmitWorker.Delivered (SubmitWorker.Reviewed rr)) ->
        " → " <> Api.srsStageLabel (Api.rrEndingSrsStage rr)
      Just (SubmitWorker.Delivered SubmitWorker.Started) -> " → started"
      Just SubmitWorker.AlreadyRecorded -> " (already recorded on WaniKani)"
      Just (SubmitWorker.Refused e)     -> " (refused: " <> e <> ")"
      Just (SubmitWorker.Dropped e)     -> " (refused again and dropped, will be asked again: " <> e <> ")"
      Nothing                           -> " (not sent yet)"

-- | A lesson's line: the item, and whether it is now in reviews. A lesson
-- quiz's misses are not reported -- they cost nothing.
fmtStart
  :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> Tui.Submission
  -> Maybe SubmitWorker.Outcome
  -> String
fmtStart asgToInfo s outcome = name <> "  " <> status
  where
    name = case M.lookup (Tui.subAssignmentId s) asgToInfo of
      Just (subj, _) -> subjLabel subj
      Nothing        -> "assignment #" <> show (Tui.subAssignmentId s)
    status = case outcome of
      Just (SubmitWorker.Delivered _)   -> "started → Apprentice"
      Just SubmitWorker.AlreadyRecorded -> "already started on WaniKani"
      Just (SubmitWorker.Refused e)     -> "refused: " <> e
      Just (SubmitWorker.Dropped e)     -> "refused again and dropped: " <> e
      Nothing                           -> "learned, not sent yet"

-- | Like 'fmtSub', for a leech-only practice round: no WaniKani submission
-- happened, so there is no ending SRS stage to report.
fmtLeechPractice
  :: M.Map Api.AssignmentId (Api.Subject, Api.Assignment)
  -> Tui.Submission
  -> String
fmtLeechPractice = fmtSubBase

subjLabel :: Api.Subject -> String
subjLabel subj =
  let chars = case Api.subjChars subj of
                Just c | not (T.null (T.strip c)) -> T.unpack c
                _ -> ""
      meaning = case Api.subjMeanings subj of
                  (m:_) -> T.unpack m
                  []    -> "?"
  in if null chars then meaning else chars <> " (" <> meaning <> ")"
