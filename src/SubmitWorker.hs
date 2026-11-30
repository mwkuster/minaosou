{-# LANGUAGE ScopedTypeVariables #-}

-- | Background delivery of reviews to WaniKani.
--
-- Every review that is to be sent goes through here, whether it was handed
-- over the moment its item was completed (@submit_as_you_go@) or all at once
-- at the end of the batch. The rule that makes it safe to send in the
-- background is the order of operations:
--
--   1. the review is written to the outbox file ('PendingReviews'),
--   2. it is POSTed,
--   3. it is removed from the outbox once WaniKani has acknowledged it.
--
-- Whatever goes wrong between 1 and 3 -- the network, a rejected request,
-- the process being killed -- the answer is still on disk, and the next run
-- starts by loading that file into a new worker. A review can therefore be
-- sent twice (acknowledgement lost, then retried), never zero times; and
-- WaniKani turns the second one away itself, since recording a review moves
-- the assignment out of the review queue (see 'decide').
--
-- Nothing is pushed to whoever is watching: the state is there to be read
-- ('snapshot', 'outcomes') whenever the UI next redraws. A worker that called
-- back into the UI would have to be right about which thread it is on and
-- whether anyone is still listening; one that only answers questions cannot
-- block, or be blocked by, the screen.
--
-- Everything that touches the outside world comes in through 'Deps', so the
-- whole retry behaviour is exercised by the test suite against a fake
-- WaniKani that fails on demand.
module SubmitWorker
  ( -- * Running a worker
    Deps(..)
  , Worker
  , withWorker
  , defaultBackoff
  , defaultWaveSize

    -- * Handing over reviews
  , enqueue
  , retryNow
  , beginBatch
  , outboxIds

    -- * Observing
  , Link(..)
  , Snapshot(..)
  , emptySnapshot
  , Outcome(..)
  , snapshot
  , outcomes
  , noteThrottled
  , awaitSettled
  , drain

    -- * Policy (pure)
  , Verdict(..)
  , classify
  , Action(..)
  , decide
  ) where

import qualified Api
import PendingReviews (PendingReview(..), retryCreatedAt)
import Util (httpStatus, shortErr, trySync)

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket)
import Control.Monad (forM_, replicateM_, unless, void, when)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime)

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

-- | The outside world, as the worker sees it.
data Deps = Deps
  { dPost :: PendingReview -> Maybe UTCTime -> IO Api.ReviewResult
    -- ^ POST one review with the given @created_at@; throws on failure.
  , dStillAvailable :: [Api.AssignmentId] -> IO (Set Api.AssignmentId)
    -- ^ Which of these assignments WaniKani still lists as due; may throw.
  , dPersist :: [PendingReview] -> IO (Either String ())
    -- ^ Replace the outbox file with this list.
  , dNow :: IO UTCTime
  , dBackoff :: Int -> NominalDiffTime
    -- ^ How long to stay away after the n-th consecutive failed attempt
    -- (counted from 0).
  , dWaveSize :: Int
    -- ^ How many reviews are in flight at once while the link is up.
  }

-- | 2s, 4s, 8s … capped at a minute. The cap is what an offline session
-- costs in requests: one probe a minute.
defaultBackoff :: Int -> NominalDiffTime
defaultBackoff n = fromIntegral (min 60 (2 * 2 ^ min 5 (max 0 n) :: Int))

-- | Enough that an end-of-session batch of 30 goes out in a few round
-- trips, few enough that one bad moment on the network fails a handful of
-- requests rather than the whole batch at once.
defaultWaveSize :: Int
defaultWaveSize = 8

-- | Whether reviews are getting through.
data Link
  = Online
  | Offline UTCTime String
    -- ^ The last attempt failed for a reason that may pass (no connection, a
    -- 5xx, a rate limit). One review is tried again at the given time.
  | Halted String
    -- ^ WaniKani refused the credentials. Retrying on a timer cannot help,
    -- so nothing is sent until 'retryNow'.
  deriving (Show, Eq)

-- | What became of one review.
data Outcome
  = Delivered Api.ReviewResult
  | AlreadyRecorded
    -- ^ WaniKani had it already: an earlier attempt got through and only its
    -- acknowledgement was lost.
  | Refused String
    -- ^ WaniKani rejected this particular review. It stays in the outbox --
    -- an answered review is never thrown away -- but is not tried again
    -- until 'retryNow' or the next run.
  deriving (Show, Eq)

-- | The worker's state at a glance, for a status line.
data Snapshot = Snapshot
  { snQueued    :: Int            -- ^ waiting to be sent, retried automatically
  , snRefused   :: Int            -- ^ in the outbox but set aside (see 'Refused')
  , snSent      :: Int            -- ^ confirmed by WaniKani since 'beginBatch'
  , snLink      :: Link
  , snResumeAt  :: Maybe UTCTime  -- ^ the rate limiter is holding requests until then
  , snDiskError :: Maybe String   -- ^ the outbox file could not be written
  } deriving (Show, Eq)

emptySnapshot :: Snapshot
emptySnapshot = Snapshot 0 0 0 Online Nothing Nothing

data Worker = Worker
  { wDeps     :: Deps
  , wOutbox   :: TVar [PendingReview]
    -- ^ Mirrors the outbox file, oldest first.
  , wResults  :: TVar (M.Map Api.AssignmentId (PendingReview, Outcome))
  , wRefused  :: TVar (M.Map Api.AssignmentId String)
  , wUnstamped :: TVar (Set Api.AssignmentId)
    -- ^ Reviews whose @created_at@ WaniKani would not accept; sent without.
  , wLink     :: TVar Link
  , wFailures :: TVar Int
  , wNudge    :: TVar Bool
  , wSent     :: TVar Int
  , wResumeAt :: TVar (Maybe UTCTime)
  , wDiskErr  :: TVar (Maybe String)
  , wDiskLock :: MVar ()
    -- ^ Serialises writes of the outbox file, each of which writes the
    -- outbox as it is at that moment -- so the last write always wins with
    -- the latest state.
  }

--------------------------------------------------------------------------------
-- Policy
--------------------------------------------------------------------------------

-- | What a POST's result means for the review, before anything else is known.
data Verdict
  = VDelivered Api.ReviewResult
  | VTransient String  -- ^ nothing wrong with the review; try again later
  | VRejected String   -- ^ HTTP 422: ambiguous, see 'decide'
  | VRefused String    -- ^ another 4xx about this request
  | VFatal String      -- ^ the token is not accepted
  deriving (Show, Eq)

classify :: Either SomeException Api.ReviewResult -> Verdict
classify (Right r) = VDelivered r
classify (Left e)  = case httpStatus e of
  Just 422 -> VRejected msg
  Just c
    | c == 401 || c == 403             -> VFatal msg
    | c == 408 || c == 429 || c >= 500 -> VTransient msg
    | c >= 400                         -> VRefused msg
  -- No status at all: the connection failed, timed out, or the body was not
  -- what was expected. That includes the case where the review /was/
  -- recorded and only the answer got lost, which the retry sorts out.
  _ -> VTransient msg
  where msg = shortErr e

data Action
  = Settle Outcome
  | RetryUnstamped  -- ^ send again at once, letting WaniKani stamp the time
  | Hold String     -- ^ leave queued; the link is down
  | SetAside String -- ^ leave in the outbox, stop retrying this session
  | Halt String
  deriving (Show, Eq)

-- | What to do with one review after its POST.
--
-- The interesting case is 422. WaniKani answers "created_at must be in the
-- acceptable time range" both when the timestamp is ahead of its clock and
-- when it is before the assignment's @available_at@ -- and recording a
-- review moves @available_at@ forward, so the same error is how a duplicate
-- is turned away. The two are told apart by asking whether the assignment is
-- still due: if not, the review is in. If it is, and a timestamp was sent,
-- the timestamp is the suspect and the review goes again without one.
decide
  :: Maybe (Set Api.AssignmentId)
     -- ^ the assignments still due, or 'Nothing' if that could not be asked
  -> Bool
     -- ^ whether this attempt named a @created_at@
  -> Api.AssignmentId
  -> Verdict
  -> Action
decide _ _ _ (VDelivered r)  = Settle (Delivered r)
decide _ _ _ (VTransient e)  = Hold e
decide _ _ _ (VRefused e)    = SetAside e
decide _ _ _ (VFatal e)      = Halt e
decide still stamped aid (VRejected e) = case still of
  Nothing -> Hold e
  Just due
    | not (aid `Set.member` due) -> Settle AlreadyRecorded
    | stamped                    -> RetryUnstamped
    | otherwise                  -> SetAside e

--------------------------------------------------------------------------------
-- Lifecycle
--------------------------------------------------------------------------------

-- | Run an action with a worker delivering in the background, starting with
-- whatever the outbox already held. The worker thread is stopped when the
-- action ends; anything it had not delivered is on disk.
withWorker :: Deps -> [PendingReview] -> (Worker -> IO a) -> IO a
withWorker deps initial act = do
  w <- Worker deps
         <$> newTVarIO initial
         <*> newTVarIO M.empty
         <*> newTVarIO M.empty
         <*> newTVarIO Set.empty
         <*> newTVarIO Online
         <*> newTVarIO 0
         <*> newTVarIO False
         <*> newTVarIO 0
         <*> newTVarIO Nothing
         <*> newTVarIO Nothing
         <*> newMVar ()
  bracket (forkIO (dispatcher w)) killThread (const (act w))

snapshot :: Worker -> IO Snapshot
snapshot = atomically . snapshotSTM

-- | What has become of the reviews handed over since 'beginBatch', each with
-- the review it is about. A review that is still queued has no entry.
outcomes :: Worker -> IO (M.Map Api.AssignmentId (PendingReview, Outcome))
outcomes = readTVarIO . wResults

snapshotSTM :: Worker -> STM Snapshot
snapshotSTM w = do
  outbox  <- readTVar (wOutbox w)
  refused <- readTVar (wRefused w)
  let nRefused = length (filter ((`M.member` refused) . prAssignmentId) outbox)
  Snapshot (length outbox - nRefused) nRefused
    <$> readTVar (wSent w)
    <*> readTVar (wLink w)
    <*> readTVar (wResumeAt w)
    <*> readTVar (wDiskErr w)

-- | Forget the outcomes of the batch before. Assignment ids come round again
-- (the same item is due hours later), so an outcome must not outlive the
-- batch it belongs to, or a later review of the same item would look
-- already sent.
beginBatch :: Worker -> IO ()
beginBatch w = atomically $ writeTVar (wResults w) M.empty >> writeTVar (wSent w) 0

-- | The assignments with a review still in the outbox. Read this /before/
-- asking WaniKani what is due: such an assignment is still listed there, and
-- must not be asked again.
outboxIds :: Worker -> IO (Set Api.AssignmentId)
outboxIds w = Set.fromList . map prAssignmentId <$> readTVarIO (wOutbox w)

-- | Record that the rate limiter is holding requests back until then.
noteThrottled :: Worker -> UTCTime -> IO ()
noteThrottled w t = atomically $ modifyTVar' (wResumeAt w) (Just . maybe t (max t))

--------------------------------------------------------------------------------
-- Handing over reviews
--------------------------------------------------------------------------------

-- | Hand reviews over for delivery. They are on disk when this returns.
--
-- Idempotent per batch: a review for an assignment that is already queued,
-- or already confirmed since 'beginBatch', is ignored -- which is what lets
-- the end-of-batch submission hand over every review again without sorting
-- out which ones went out earlier.
enqueue :: Worker -> [PendingReview] -> IO ()
enqueue w prs =
  withMVar (wDiskLock w) $ \_ -> do
    (outbox, fresh) <- atomically $ do
      outbox  <- readTVar (wOutbox w)
      results <- readTVar (wResults w)
      let queued = Set.fromList (map prAssignmentId outbox)
          done a = case snd <$> M.lookup a results of
                     Just (Delivered _)   -> True
                     Just AlreadyRecorded -> True
                     _                    -> False
          keep (seen, acc) p
            | a `Set.member` seen || done a = (seen, acc)
            | otherwise                     = (Set.insert a seen, p : acc)
            where a = prAssignmentId p
      pure (outbox, reverse (snd (foldl keep (queued, []) prs)))
    unless (null fresh) $ do
      -- Disk first. Only then does the dispatcher get to see them.
      writeOutbox w (outbox ++ fresh)
      atomically $ modifyTVar' (wOutbox w) (++ fresh)

-- | Try now rather than when the backoff says: clears a 'Halted' or
-- 'Offline' link and gives set-aside reviews another go.
retryNow :: Worker -> IO ()
retryNow w = atomically (writeTVar (wNudge w) True)

-- | Write the outbox as it now stands.
persist :: Worker -> IO ()
persist w = withMVar (wDiskLock w) $ \_ -> readTVarIO (wOutbox w) >>= writeOutbox w

-- | Callers hold 'wDiskLock'.
writeOutbox :: Worker -> [PendingReview] -> IO ()
writeOutbox w prs = do
  r <- trySync (dPersist (wDeps w) prs)
  atomically . writeTVar (wDiskErr w) $ case r of
    Right (Right ()) -> Nothing
    Right (Left err) -> Just err
    Left e           -> Just (shortErr e)

--------------------------------------------------------------------------------
-- Dispatcher
--------------------------------------------------------------------------------

dispatcher :: Worker -> IO ()
dispatcher w = loop
  where
    loop = do
      r <- trySync step
      case r of
        Right () -> pure ()
        -- Nothing in 'step' is expected to throw. If something does, back
        -- off like any other failure rather than die silently and leave the
        -- outbox unattended for the rest of the session.
        Left e -> goOffline w (shortErr e)
      loop

    step = do
      link <- readTVarIO (wLink w)
      case link of
        Online -> do
          wave <- atomically $ do
            nudged <- readTVar (wNudge w)
            when nudged $ writeTVar (wNudge w) False >> writeTVar (wRefused w) M.empty
            ready <- dispatchable w
            when (null ready) retry
            pure (take (max 1 (dWaveSize (wDeps w))) ready)
          runWave w wave
        Offline at _ -> do
          now <- dNow (wDeps w)
          due <- timerAfter (realToFrac (diffUTCTime at now))
          atomically $ do
            nudged <- readTVar (wNudge w)
            fired  <- readTVar due
            unless (nudged || fired) retry
            when nudged $ writeTVar (wNudge w) False >> writeTVar (wRefused w) M.empty
          (ready, failures) <- atomically ((,) <$> dispatchable w <*> readTVar (wFailures w))
          case ready of
            [] -> atomically (writeTVar (wLink w) Online)
            -- One probe, not a wave: while the link is down there is no
            -- point failing eight requests to learn what one would say.
            -- Which review probes moves along with each failure, so that
            -- one WaniKani keeps choking on cannot stand in front of the
            -- rest of the outbox for ever.
            _  -> runWave w [ready !! (failures `mod` length ready)]
        Halted _ ->
          atomically $ do
            readTVar (wNudge w) >>= check
            writeTVar (wNudge w) False
            writeTVar (wRefused w) M.empty
            writeTVar (wLink w) Online
            writeTVar (wFailures w) 0

-- | Reviews that may be sent now: in the outbox and not set aside.
dispatchable :: Worker -> STM [PendingReview]
dispatchable w = do
  outbox  <- readTVar (wOutbox w)
  refused <- readTVar (wRefused w)
  pure (filter (not . (`M.member` refused) . prAssignmentId) outbox)

-- | A 'TVar' that turns 'True' after the given number of seconds. (Not
-- 'registerDelay', which needs the threaded runtime the test suite is not
-- built with.)
timerAfter :: Double -> IO (TVar Bool)
timerAfter secs = do
  tv <- newTVarIO (secs <= 0)
  when (secs > 0) . void . forkIO $ do
    threadDelay (ceiling (secs * 1e6))
    atomically (writeTVar tv True)
  pure tv

goOffline :: Worker -> String -> IO ()
goOffline w err = do
  now <- dNow (wDeps w)
  atomically $ do
    n <- readTVar (wFailures w)
    writeTVar (wFailures w) (n + 1)
    writeTVar (wLink w) (Offline (addUTCTime (dBackoff (wDeps w) n) now) err)

-- | Send a set of reviews at once and act on what comes back.
runWave :: Worker -> [PendingReview] -> IO ()
runWave w wave = do
  let deps = wDeps w
  now       <- dNow deps
  unstamped <- readTVarIO (wUnstamped w)
  let stampFor p
        | prAssignmentId p `Set.member` unstamped = Nothing
        | otherwise                               = retryCreatedAt now p
  posted <- mapConcurrently
              (\p -> do
                 let ts = stampFor p
                 r <- trySync (dPost deps p ts)
                 pure (p, isJust ts, classify r))
              wave
  -- One availability question for every 422 in the wave. It is a network
  -- call made right after others failed, so it may well fail too -- in which
  -- case those reviews simply stay queued.
  let rejected = [ prAssignmentId p | (p, _, VRejected _) <- posted ]
  still <- if null rejected
             then pure Nothing
             else either (const Nothing) Just <$> trySync (dStillAvailable deps rejected)
  let actions = [ (p, decide still stamped (prAssignmentId p) v) | (p, stamped, v) <- posted ]
      settled = [ (p, o) | (p, Settle o) <- actions ]
      holds   = [ e | (_, Hold e) <- actions ]
      halts   = [ e | (_, Halt e) <- actions ]

  atomically $ do
    forM_ actions $ \(p, action) -> do
      let aid = prAssignmentId p
      case action of
        Settle o -> do
          modifyTVar' (wOutbox w) (filter ((/= aid) . prAssignmentId))
          modifyTVar' (wResults w) (M.insert aid (p, o))
          modifyTVar' (wUnstamped w) (Set.delete aid)
          modifyTVar' (wSent w) (+ 1)
        RetryUnstamped -> modifyTVar' (wUnstamped w) (Set.insert aid)
        SetAside e -> do
          modifyTVar' (wRefused w) (M.insert aid e)
          modifyTVar' (wResults w) (M.insert aid (p, Refused e))
        Hold _ -> pure ()
        Halt _ -> pure ()
    -- The limiter's hold is over once requests are coming back.
    writeTVar (wResumeAt w) Nothing

  case (halts, holds) of
    (e : _, _) -> atomically (writeTVar (wLink w) (Halted e))
    (_, e : _) -> goOffline w e
    _          -> atomically (writeTVar (wLink w) Online >> writeTVar (wFailures w) 0)

  -- Acknowledged reviews leave the file only now, after the fact: dying
  -- between the POST and this write resends a review WaniKani already has,
  -- which it turns away, rather than losing one it does not.
  unless (null settled) (persist w)

--------------------------------------------------------------------------------
-- Waiting
--------------------------------------------------------------------------------

-- | Wait until each of these assignments' reviews has an outcome, or until
-- it is clear that the rest are not going out for now (the link is down).
-- Returns the outcomes there are; an assignment missing from the map is
-- still queued. @onSettled@ is called once per review as outcomes arrive.
awaitSettled :: Worker -> [Api.AssignmentId] -> IO () -> IO (M.Map Api.AssignmentId Outcome)
awaitSettled w aids onSettled = go 0
  where
    wanted = Set.fromList aids
    go seen = do
      (mine, finished) <- atomically $ do
        results <- readTVar (wResults w)
        link    <- readTVar (wLink w)
        let mine     = snd <$> M.restrictKeys results wanted
            finished = M.size mine == Set.size wanted || link /= Online
        when (M.size mine == seen && not finished) retry
        pure (mine, finished)
      replicateM_ (M.size mine - seen) onSettled
      if finished then pure mine else go (M.size mine)

-- | Give the worker up to this many seconds to empty the outbox, for the
-- moment before the program exits. Returns early once nothing more can be
-- expected -- the outbox is empty, or the link is down.
drain :: Worker -> Double -> IO Snapshot
drain w secs = do
  timeout <- timerAfter secs
  atomically $ do
    s     <- snapshotSTM w
    fired <- readTVar timeout
    unless (fired || snQueued s == 0 || snLink s /= Online) retry
    pure s
