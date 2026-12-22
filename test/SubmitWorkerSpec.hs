{-# LANGUAGE OverloadedStrings #-}

-- | The background review delivery, driven against a fake WaniKani that
-- fails on demand. This is the code that decides whether an answered review
-- can be lost, so the cases here are the failures it has to survive: no
-- network, a lost acknowledgement, a rejected timestamp, bad credentials, a
-- full disk, and the process dying with a request in flight.
module SubmitWorkerSpec (spec) where

import Test.Hspec

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM
import Control.Exception (SomeException, throwIO, toException)
import Control.Monad (unless)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Time (UTCTime(..), addUTCTime, fromGregorian, secondsToDiffTime)
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Client.Internal as HCI
import Network.HTTP.Types (Status(..), http11)

import qualified Api
import Outbox (Entry(..), Key, Kind(..), reviewEntry, startEntry)
import SubmitWorker

--------------------------------------------------------------------------------
-- A fake WaniKani
--------------------------------------------------------------------------------

data Reply = Accept | Fail SomeException

data Fake = Fake
  { fReply     :: TVar (Api.AssignmentId -> Maybe UTCTime -> Reply)
    -- ^ what a POST gets back, by assignment and the @created_at@ it named
  , fPosts     :: TVar [(Api.AssignmentId, Maybe UTCTime)]  -- ^ oldest first
  , fOnDiskAtPost :: TVar [Bool]
    -- ^ for each POST, whether its review was in the outbox file by then
  , fDisk      :: TVar [Entry]
  , fDiskFails :: TVar Bool
  , fDue       :: TVar (Maybe (Set Api.AssignmentId))
    -- ^ what the availability check answers; 'Nothing' makes it fail
  , fClock     :: TVar UTCTime
  }

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 11 30) (secondsToDiffTime 43200)

newFake :: IO Fake
newFake =
  Fake <$> newTVarIO (always Accept)
       <*> newTVarIO []
       <*> newTVarIO []
       <*> newTVarIO []
       <*> newTVarIO False
       <*> newTVarIO (Just Set.empty)
       <*> newTVarIO t0

depsFor :: Fake -> Deps
depsFor f = Deps
  { dSend = \p ts -> do
      reply <- atomically $ do
        disk <- readTVar (fDisk f)
        modifyTVar' (fOnDiskAtPost f) (++ [eAssignment p `elem` map eAssignment disk])
        modifyTVar' (fPosts f) (++ [(eAssignment p, ts)])
        (\reply -> reply (eAssignment p) ts) <$> readTVar (fReply f)
      case reply of
        Accept -> pure (Reviewed guru)
        Fail e -> throwIO e
  , dStillOpen = \_kind ids -> do
      due <- readTVarIO (fDue f)
      case due of
        Nothing -> throwIO offlineErr
        Just s  -> pure (Set.intersection s (Set.fromList ids))
  , dPersist = \prs -> do
      fails <- readTVarIO (fDiskFails f)
      if fails
        then pure (Left "No space left on device")
        else Right <$> atomically (writeTVar (fDisk f) prs)
  , dNow      = readTVarIO (fClock f)
  -- Short enough that a test of the retry does not have to wait for it.
  , dBackoff  = const 0.02
  , dWaveSize = 4
  }

always :: Reply -> Api.AssignmentId -> Maybe UTCTime -> Reply
always r _ _ = r

byId :: (Api.AssignmentId -> Reply) -> Api.AssignmentId -> Maybe UTCTime -> Reply
byId f a _ = f a

guru :: Api.ReviewResult
guru = Api.ReviewResult Api.Guru 5

aid :: Int -> Api.AssignmentId
aid = Api.AssignmentId

key :: Int -> Key
key n = (ReviewKind, aid n)

-- | A review answered at the fake clock's start.
review :: Int -> Entry
review n = reviewEntry t0 (aid n) 0 1

httpErr :: Int -> BS.ByteString -> SomeException
httpErr code msg =
  toException $ HC.HttpExceptionRequest HC.defaultRequest $
    HC.StatusCodeException
      (HCI.Response (Status code msg) http11 [] ()
         (HC.createCookieJar []) (HCI.ResponseClose (pure ()))
         HC.defaultRequest [])
      ""

offlineErr :: SomeException
offlineErr = toException (HC.HttpExceptionRequest HC.defaultRequest HC.ConnectionTimeout)

-- | Wait for something the worker does in the background, failing the test
-- rather than hanging if it never happens.
eventually :: String -> IO Bool -> IO ()
eventually what cond = go (2500 :: Int)
  where
    go 0 = expectationFailure ("never happened: " <> what)
    go n = do
      ok <- cond
      unless ok (threadDelay 2000 >> go (n - 1))

-- | Long enough for the worker to have acted if it was going to.
settle :: IO ()
settle = threadDelay 80000

postsOf :: Fake -> Api.AssignmentId -> IO [Maybe UTCTime]
postsOf f a = map snd . filter ((== a) . fst) <$> readTVarIO (fPosts f)

diskIds :: Fake -> IO [Api.AssignmentId]
diskIds f = map eAssignment <$> readTVarIO (fDisk f)

--------------------------------------------------------------------------------
-- Spec
--------------------------------------------------------------------------------

spec :: Spec
spec = describe "SubmitWorker" $ do

  describe "classify" $ do
    let verdictOf = classify . Left
        isTransient v = case v of { VTransient _ -> True; _ -> False }
    it "passes a recorded review through" $
      classify (Right (Reviewed guru)) `shouldBe` VDelivered (Reviewed guru)
    it "treats a failed connection as passing" $
      verdictOf offlineErr `shouldSatisfy` isTransient
    it "treats a rate limit as passing" $
      verdictOf (httpErr 429 "Too Many Requests") `shouldSatisfy` isTransient
    it "treats a server error as passing" $
      verdictOf (httpErr 503 "Service Unavailable") `shouldSatisfy` isTransient
    it "singles out 422, which needs a second look" $
      verdictOf (httpErr 422 "Unprocessable Entity")
        `shouldBe` VRejected "HTTP 422 Unprocessable Entity"
    it "stops on rejected credentials" $
      verdictOf (httpErr 401 "Unauthorized") `shouldBe` VFatal "HTTP 401 Unauthorized"
    it "sets aside a review WaniKani will not take" $
      verdictOf (httpErr 404 "Not Found") `shouldBe` VRefused "HTTP 404 Not Found"

  describe "decide" $ do
    let due    = Just (Set.fromList [aid 1])
        notDue = Just Set.empty
        r      = VRejected "HTTP 422"
        again  = (review 1) { eRefusals = 1 }
    it "counts a 422 as recorded once the assignment is no longer due" $
      decide notDue True (review 1) r `shouldBe` Settle AlreadyRecorded
    it "blames the timestamp when the assignment is still due" $
      decide due True (review 1) r `shouldBe` RetryUnstamped
    it "sets the review aside when there was no timestamp to blame" $
      decide due False (review 1) r `shouldBe` SetAside "HTTP 422"
    it "keeps the review queued when it cannot ask" $
      decide Nothing True (review 1) r `shouldBe` Hold "HTTP 422"
    it "never settles a review on a failure alone" $
      decide notDue True (review 1) (VTransient "ConnectionTimeout")
        `shouldBe` Hold "ConnectionTimeout"
    -- Kept for ever, a review WaniKani will never take keeps its item out
    -- of every batch, so the item could never be reviewed again.
    it "gives up on a review at its second refusal" $ do
      decide due False again r `shouldBe` Drop "HTTP 422"
      decide Nothing False again (VRefused "HTTP 404 Not Found") `shouldBe` Drop "HTTP 404 Not Found"
    it "still gives a refused review its retry without the timestamp first" $
      decide due True again r `shouldBe` RetryUnstamped
    it "does not count a link failure as a refusal" $
      decide due False again (VTransient "ConnectionTimeout") `shouldBe` Hold "ConnectionTimeout"

  describe "delivery" $ do
    it "delivers a review and clears it from the outbox" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        out <- awaitSettled w [key 1] (pure ())
        out `shouldBe` M.fromList [(key 1, Delivered (Reviewed guru))]
        eventually "outbox emptied" (null <$> diskIds f)
        s <- snapshot w
        (snQueued s, snSent s, snLink s) `shouldBe` (0, 1, Online)

    it "has every review on disk before it is sent" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w (map review [1 .. 10])
        _ <- awaitSettled w (map key [1 .. 10]) (pure ())
        onDisk <- readTVarIO (fOnDiskAtPost f)
        length onDisk `shouldBe` 10
        onDisk `shouldSatisfy` and

    it "names no time for a review sent straight away" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        _ <- awaitSettled w [key 1] (pure ())
        postsOf f (aid 1) >>= (`shouldBe` [Nothing])

    it "reports each outcome as it arrives" $ do
      f <- newFake
      seen <- newTVarIO (0 :: Int)
      withWorker (depsFor f) [] $ \w -> do
        enqueue w (map review [1 .. 6])
        _ <- awaitSettled w (map key [1 .. 6]) (atomically (modifyTVar' seen (+ 1)))
        readTVarIO seen >>= (`shouldBe` 6)

    it "sends what an earlier run left in the outbox" $ do
      f <- newFake
      atomically (writeTVar (fDisk f) [review 7])
      withWorker (depsFor f) [review 7] $ \w -> do
        eventually "leftover delivered" ((== 1) . snSent <$> snapshot w)
        eventually "outbox emptied" (null <$> diskIds f)

  describe "without a connection" $ do
    it "keeps reviews in the outbox and sends them once it is back" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail offlineErr)))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w (map review [1 .. 5])
        eventually "link reported down" (isOffline . snLink <$> snapshot w)
        diskIds f >>= (`shouldBe` map aid [1 .. 5])
        (snQueued <$> snapshot w) >>= (`shouldBe` 5)

        atomically (writeTVar (fReply f) (always Accept))
        eventually "all delivered" ((== 5) . snSent <$> snapshot w)
        eventually "outbox emptied" (null <$> diskIds f)
        (snLink <$> snapshot w) >>= (`shouldBe` Online)

    it "probes with one review rather than failing a wave at a time" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail offlineErr)))
      seen <- newTVarIO (0 :: Int, 0 :: Int)   -- in flight now, most at once
      let deps = (depsFor f)
            { dSend = \p ts -> do
                atomically (modifyTVar' seen (\(n, m) -> (n + 1, max m (n + 1))))
                threadDelay 3000
                atomically (modifyTVar' seen (\(n, m) -> (n - 1, m)))
                dSend (depsFor f) p ts
            }
      withWorker deps [] $ \w -> do
        enqueue w [review 1]
        eventually "link reported down" (isOffline . snLink <$> snapshot w)
        atomically (modifyTVar' seen (\(n, _) -> (n, 0)))
        enqueue w (map review [2 .. 6])
        before <- length <$> readTVarIO (fPosts f)
        eventually "several probes went out" ((>= before + 4) . length <$> readTVarIO (fPosts f))
        (snd <$> readTVarIO seen) >>= (`shouldBe` 1)

    -- Head-of-line blocking: if the probe were always the oldest review,
    -- one that WaniKani keeps failing on would keep everything behind it
    -- from ever being tried.
    it "does not let one failing review keep the others from going out" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (byId (\a -> if a == aid 1 then Fail (httpErr 500 "Internal Server Error") else Accept)))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        eventually "link reported down" (isOffline . snLink <$> snapshot w)
        enqueue w [review 2, review 3]
        eventually "the others delivered" ((== 2) . snSent <$> snapshot w)
        diskIds f >>= (`shouldBe` [aid 1])

    it "stops waiting for the batch instead of blocking on a dead link" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (byId (\a -> if a == aid 1 then Accept else Fail offlineErr)))
      withWorker (depsFor f) [] $ \w -> do
        -- One wave of one, so review 1 is through before the link fails.
        enqueue w [review 1]
        _ <- awaitSettled w [key 1] (pure ())
        enqueue w [review 2, review 3]
        out <- awaitSettled w (map key [1, 2, 3]) (pure ())
        M.keys out `shouldBe` [key 1]

    it "passes on the answer time when the retry comes much later" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail offlineErr)))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        eventually "link reported down" (isOffline . snLink <$> snapshot w)
        atomically $ do
          modifyTVar' (fClock f) (addUTCTime 600)
          writeTVar (fReply f) (always Accept)
        eventually "delivered" ((== 1) . snSent <$> snapshot w)
        stamps <- postsOf f (aid 1)
        take 1 stamps `shouldBe` [Nothing]
        drop (length stamps - 1) stamps `shouldBe` [Just t0]

    it "can be told not to wait for the timer" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail offlineErr)))
      let slow = (depsFor f) { dBackoff = const 3600 }
      withWorker slow [] $ \w -> do
        enqueue w [review 1]
        eventually "link reported down" (isOffline . snLink <$> snapshot w)
        atomically (writeTVar (fReply f) (always Accept))
        settle
        (snSent <$> snapshot w) >>= (`shouldBe` 0)
        retryNow w
        eventually "delivered after the nudge" ((== 1) . snSent <$> snapshot w)

  describe "a rejected review (422)" $ do
    it "is dropped as recorded when WaniKani no longer lists it as due" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail (httpErr 422 "Unprocessable Entity"))))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        out <- awaitSettled w [key 1] (pure ())
        out `shouldBe` M.fromList [(key 1, AlreadyRecorded)]
        eventually "outbox emptied" (null <$> diskIds f)

    it "is sent again without its timestamp when it is still due" $ do
      f <- newFake
      atomically $ do
        writeTVar (fDue f) (Just (Set.fromList [aid 1]))
        -- Answered long enough ago that the first attempt names the time.
        modifyTVar' (fClock f) (addUTCTime 600)
        -- WaniKani takes it only when it may stamp the time itself.
        writeTVar (fReply f) $ \_ ts -> case ts of
          Just _  -> Fail (httpErr 422 "Unprocessable Entity")
          Nothing -> Accept
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        out <- awaitSettled w [key 1] (pure ())
        out `shouldBe` M.fromList [(key 1, Delivered (Reviewed guru))]
        postsOf f (aid 1) >>= (`shouldBe` [Just t0, Nothing])

    it "is set aside, not lost, when there is nothing left to change" $ do
      f <- newFake
      atomically $ do
        writeTVar (fDue f) (Just (Set.fromList [aid 1]))
        writeTVar (fReply f) (always (Fail (httpErr 422 "Unprocessable Entity")))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        out <- awaitSettled w [key 1] (pure ())
        out `shouldBe` M.fromList [(key 1, Refused "HTTP 422 Unprocessable Entity")]
        s <- snapshot w
        (snQueued s, snRefused s) `shouldBe` (0, 1)
        diskIds f >>= (`shouldBe` [aid 1])
        -- The refusal is counted in the file: the attempt that decides
        -- whether to give up is usually a run away.
        (map eRefusals <$> readTVarIO (fDisk f)) >>= (`shouldBe` [1])
        -- And it is left alone: no hammering WaniKani with a request it
        -- has already said no to.
        n <- length <$> postsOf f (aid 1)
        settle
        (length <$> postsOf f (aid 1)) >>= (`shouldBe` n)

    it "is dropped, and says so, when it is refused a second time" $ do
      f <- newFake
      atomically $ do
        writeTVar (fDue f) (Just (Set.fromList [aid 1]))
        writeTVar (fReply f) (always (Fail (httpErr 422 "Unprocessable Entity")))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        _ <- awaitSettled w [key 1] (pure ())
        retryNow w
        eventually "dropped" ((== 1) . snDropped <$> snapshot w)
        (M.lookup (key 1) <$> outcomes w)
          >>= (`shouldBe` Just ((review 1) { eRefusals = 1 }, Dropped "HTTP 422 Unprocessable Entity"))
        -- Out of the file and out of the way: the item can be asked again.
        diskIds f >>= (`shouldBe` [])
        outboxIds w ReviewKind >>= (`shouldBe` Set.empty)
        s <- snapshot w
        (snQueued s, snRefused s) `shouldBe` (0, 0)

    it "drops a review the run before had already seen refused" $ do
      f <- newFake
      let leftover = (review 1) { eRefusals = 1 }
      atomically $ do
        writeTVar (fDisk f) [leftover]
        writeTVar (fDue f) (Just (Set.fromList [aid 1]))
        writeTVar (fReply f) (always (Fail (httpErr 422 "Unprocessable Entity")))
      withWorker (depsFor f) [leftover] $ \w -> do
        eventually "dropped" ((== 1) . snDropped <$> snapshot w)
        diskIds f >>= (`shouldBe` [])

    it "does not hold up the reviews behind one that was set aside" $ do
      f <- newFake
      atomically $ do
        writeTVar (fDue f) (Just (Set.fromList [aid 1]))
        writeTVar (fReply f) (byId (\a -> if a == aid 1 then Fail (httpErr 422 "Unprocessable Entity") else Accept))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1, review 2]
        out <- awaitSettled w [key 1, key 2] (pure ())
        M.lookup (key 2) out `shouldBe` Just (Delivered (Reviewed guru))
        diskIds f >>= (`shouldBe` [aid 1])

    it "stays queued when it cannot find out which it is" $ do
      f <- newFake
      atomically $ do
        writeTVar (fDue f) Nothing
        writeTVar (fReply f) (always (Fail (httpErr 422 "Unprocessable Entity")))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        eventually "link reported down" (isOffline . snLink <$> snapshot w)
        diskIds f >>= (`shouldBe` [aid 1])
        (snQueued <$> snapshot w) >>= (`shouldBe` 1)

  describe "a lesson start" $ do
    it "is sent and confirmed like a review" $ do
      f <- newFake
      let deps = (depsFor f) { dSend = \p ts -> dSend (depsFor f) p ts >> pure Started }
      withWorker deps [] $ \w -> do
        enqueue w [startEntry t0 (aid 5)]
        out <- awaitSettled w [(StartKind, aid 5)] (pure ())
        out `shouldBe` M.fromList [((StartKind, aid 5), Delivered Started)]
        eventually "outbox emptied" (null <$> diskIds f)

    -- A 422 is resolved by asking whether WaniKani is still waiting for
    -- the entry -- for a start, whether the item is still in the lesson
    -- queue, not whether it is due for review.
    it "asks the lesson queue, not the review queue, after a 422" $ do
      f <- newFake
      asked <- newTVarIO []
      atomically (writeTVar (fReply f) (always (Fail (httpErr 422 "Unprocessable Entity"))))
      let deps = (depsFor f)
            { dStillOpen = \kind ids -> atomically (modifyTVar' asked (++ [kind])) >> (ids `seq` pure Set.empty) }
      withWorker deps [] $ \w -> do
        enqueue w [startEntry t0 (aid 5)]
        out <- awaitSettled w [(StartKind, aid 5)] (pure ())
        out `shouldBe` M.fromList [((StartKind, aid 5), AlreadyRecorded)]
        readTVarIO asked >>= (`shouldBe` [StartKind])

    it "does not stand in for a review of the same assignment" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [startEntry t0 (aid 5)]
        _ <- awaitSettled w [(StartKind, aid 5)] (pure ())
        enqueue w [review 5]
        _ <- awaitSettled w [key 5] (pure ())
        (length <$> postsOf f (aid 5)) >>= (`shouldBe` 2)

  describe "rejected credentials" $ do
    it "stops sending until asked to try again" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail (httpErr 401 "Unauthorized"))))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1, review 2]
        eventually "halted" ((== Halted "HTTP 401 Unauthorized") . snLink <$> snapshot w)
        n <- length <$> readTVarIO (fPosts f)
        settle
        (length <$> readTVarIO (fPosts f)) >>= (`shouldBe` n)
        diskIds f >>= (`shouldBe` [aid 1, aid 2])

        atomically (writeTVar (fReply f) (always Accept))
        retryNow w
        eventually "both delivered" ((== 2) . snSent <$> snapshot w)

  describe "handing over" $ do
    it "sends a review handed over twice only once" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1, review 1]
        _ <- awaitSettled w [key 1] (pure ())
        -- The end-of-batch submission hands over everything again.
        enqueue w [review 1]
        settle
        (length <$> postsOf f (aid 1)) >>= (`shouldBe` 1)
        diskIds f >>= (`shouldBe` [])

    it "takes the same assignment again in a later batch" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        _ <- awaitSettled w [key 1] (pure ())
        beginBatch w
        enqueue w [review 1]
        _ <- awaitSettled w [key 1] (pure ())
        (length <$> postsOf f (aid 1)) >>= (`shouldBe` 2)

    it "lists what is still in the outbox, set-aside reviews included" $ do
      f <- newFake
      atomically $ do
        writeTVar (fDue f) (Just (Set.fromList [aid 1]))
        writeTVar (fReply f) (byId (\a -> if a == aid 1 then Fail (httpErr 422 "Unprocessable Entity") else Accept))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1, review 2]
        _ <- awaitSettled w [key 1, key 2] (pure ())
        outboxIds w ReviewKind >>= (`shouldBe` Set.fromList [aid 1])

  describe "when things go wrong around it" $ do
    it "says so when the outbox cannot be written, and still sends" $ do
      f <- newFake
      atomically (writeTVar (fDiskFails f) True)
      hold <- newEmptyMVar
      let deps = (depsFor f) { dSend = \p ts -> takeMVar hold >> dSend (depsFor f) p ts }
      withWorker deps [] $ \w -> do
        enqueue w [review 1]
        (snDiskError <$> snapshot w) >>= (`shouldBe` Just "No space left on device")
        putMVar hold ()
        eventually "delivered anyway" ((== 1) . snSent <$> snapshot w)

    it "leaves the review on disk when it is stopped mid-request" $ do
      f <- newFake
      never <- newEmptyMVar
      let stuck = (depsFor f) { dSend = \_ _ -> takeMVar never }
      withWorker stuck [] $ \w -> do
        enqueue w [review 1]
        settle
      diskIds f >>= (`shouldBe` [aid 1])
      -- The next run picks it up from the file.
      leftovers <- readTVarIO (fDisk f)
      withWorker (depsFor f) leftovers $ \w ->
        eventually "delivered by the next run" ((== 1) . snSent <$> snapshot w)
      diskIds f >>= (`shouldBe` [])

    it "keeps each outcome together with the review it is about" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        _ <- awaitSettled w [key 1] (pure ())
        outcomes w >>= (`shouldBe` M.fromList [(key 1, (review 1, Delivered (Reviewed guru)))])

  describe "drain" $ do
    it "returns once the outbox is empty" $ do
      f <- newFake
      withWorker (depsFor f) [] $ \w -> do
        enqueue w (map review [1 .. 9])
        s <- drain w 5
        snQueued s `shouldBe` 0
        diskIds f >>= (`shouldBe` [])

    -- Regression: the last confirmed entry leaves the queue a moment before
    -- the file is rewritten. drain returned in between, so a program exiting
    -- right after it could leave a delivered review in the file.
    it "waits for the file as well as for the queue" $ do
      f <- newFake
      let slowDisk = (depsFor f)
            { dPersist = \prs -> threadDelay 100000 >> dPersist (depsFor f) prs }
      withWorker slowDisk [] $ \w -> do
        enqueue w [review 1]
        s <- drain w 5
        snQueued s `shouldBe` 0
        diskIds f >>= (`shouldBe` [])

    it "does not wait on a link that is down" $ do
      f <- newFake
      atomically (writeTVar (fReply f) (always (Fail offlineErr)))
      withWorker (depsFor f) [] $ \w -> do
        enqueue w [review 1]
        s <- drain w 30
        snQueued s `shouldBe` 1
        snLink s `shouldSatisfy` isOffline

    it "gives up after its time when a request simply hangs" $ do
      f <- newFake
      never <- newEmptyMVar
      let stuck = (depsFor f) { dSend = \_ _ -> takeMVar never }
      withWorker stuck [] $ \w -> do
        enqueue w [review 1]
        s <- drain w 0.05
        snQueued s `shouldBe` 1

  describe "defaultBackoff" $ do
    it "starts short" $ defaultBackoff 0 `shouldBe` 2
    it "doubles" $ map defaultBackoff [1, 2, 3] `shouldBe` [4, 8, 16]
    it "never waits more than a minute" $
      map defaultBackoff [5, 6, 50] `shouldBe` [60, 60, 60]

  where
    isOffline l = case l of { Offline _ _ -> True; _ -> False }

