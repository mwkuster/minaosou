{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The on-disk outbox: what a session has done that WaniKani has not yet
-- confirmed recording.
--
-- An entry is written here /before/ it is sent and removed once WaniKani
-- acknowledges it ('SubmitWorker' is the only writer), so whatever interrupts
-- the sending -- a network outage, the process being killed, the machine
-- losing power -- leaves it on disk for the next run to send.
--
-- The file is still called @pending_reviews.json@. It holds two kinds of
-- entry: reviews, and lessons to be started. An entry says what kind it is,
-- and the file is read one entry at a time, so an older minaosou reading a
-- newer file leaves alone what it does not understand -- 1.4.0 carries a
-- lesson start through untouched -- instead of discarding it.
module Outbox
  ( -- * Entries
    Entry(..)
  , What(..)
  , Kind(..)
  , Key
  , entryKind
  , entryKey
  , reviewEntry
  , startEntry

    -- * The file
  , outboxPath
  , Loaded(..)
  , loadOutbox
  , loadOutboxFrom
  , saveOutbox
  , decodeOutbox
  , encodeOutbox

    -- * Timestamps on a retry
  , retryStamp
  , clockSkewMargin
  ) where

import qualified Api
import JsonStore (configFilePath, saveJsonFileDurably)

import Control.Exception (IOException, try)
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value, decodeStrict', object, withObject
  , (.:), (.:?), (.!=), (.=) )
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isSpace)
import Data.Either (partitionEithers)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (doesFileExist, renameFile)

--------------------------------------------------------------------------------
-- Entries
--------------------------------------------------------------------------------

-- | What there is to tell WaniKani.
data What
  = Review { wWrongMeaning :: Int, wWrongReading :: Int }
    -- ^ An item was reviewed, with this many wrong answers on the way.
  | Start
    -- ^ An item's lesson was done: move it from the lesson queue into
    -- reviews. Mistakes in a lesson quiz cost nothing, so there are no
    -- counts to carry.
  deriving (Show, Eq)

-- | The kinds of entry, as a value: the part of 'What' that says which
-- request it is, without the payload.
data Kind = ReviewKind | StartKind
  deriving (Show, Eq, Ord)

data Entry = Entry
  { eAssignment :: Api.AssignmentId
  , eAt         :: UTCTime
    -- ^ When it was handed over. A retry much later passes this on as the
    -- time it really happened; see 'retryStamp'.
  , eWhat       :: What
  , eRefusals   :: Int
    -- ^ How many times WaniKani has turned this entry down outright. Kept in
    -- the file, because the attempts that count are a run apart.
  } deriving (Show, Eq)

-- | An assignment can have one entry of each kind waiting, and no more: it
-- is due for review once at a time.
type Key = (Kind, Api.AssignmentId)

entryKind :: Entry -> Kind
entryKind e = case eWhat e of
  Review{} -> ReviewKind
  Start    -> StartKind

entryKey :: Entry -> Key
entryKey e = (entryKind e, eAssignment e)

reviewEntry :: UTCTime -> Api.AssignmentId -> Int -> Int -> Entry
reviewEntry at aid wrongMeaning wrongReading =
  Entry aid at (Review wrongMeaning wrongReading) 0

startEntry :: UTCTime -> Api.AssignmentId -> Entry
startEntry at aid = Entry aid at Start 0

-- The field names are the ones 1.3.0 wrote (@created_at@ for what is now
-- 'eAt'), so its files load here and, as long as they hold only reviews,
-- this one's load there. @kind@ and @refusals@ are optional on the way in
-- for the same reason.
instance ToJSON Entry where
  toJSON e = object $
    [ "kind"          .= kindName (entryKind e)
    , "assignment_id" .= eAssignment e
    , "created_at"    .= eAt e
    , "refusals"      .= eRefusals e
    ] ++ case eWhat e of
      Review wm wr -> [ "wrong_meaning" .= wm, "wrong_reading" .= wr ]
      Start        -> []

instance FromJSON Entry where
  parseJSON = withObject "Entry" $ \o -> do
    kind <- o .:? "kind" .!= kindName ReviewKind
    what <- if | kind == kindName ReviewKind ->
                   Review <$> o .: "wrong_meaning" <*> o .: "wrong_reading"
               | kind == kindName StartKind -> pure Start
               | otherwise -> fail ("unknown kind of outbox entry: " <> show kind)
    Entry <$> o .: "assignment_id" <*> o .: "created_at" <*> pure what
          <*> o .:? "refusals" .!= 0

kindName :: Kind -> Text
kindName ReviewKind = "review"
kindName StartKind  = "start"

--------------------------------------------------------------------------------
-- The file
--------------------------------------------------------------------------------

outboxPath :: IO FilePath
outboxPath = configFilePath "pending_reviews.json"

-- | What was found on disk.
data Loaded = Loaded
  { ldEntries  :: [Entry]
  , ldForeign  :: [Value]
    -- ^ Entries this version cannot read. They are not ours to drop: every
    -- rewrite of the file carries them along ('saveOutbox').
  , ldSetAside :: Maybe FilePath
    -- ^ The file was there but was not an outbox at all, and has been moved
    -- to this path so that the next write does not destroy it.
  } deriving (Show, Eq)

-- | Read the outbox. Never fails, and never treats a file it cannot make
-- sense of as an empty one to be written over: that file is moved aside.
loadOutbox :: IO Loaded
loadOutbox = outboxPath >>= loadOutboxFrom

loadOutboxFrom :: FilePath -> IO Loaded
loadOutboxFrom path = do
  exists <- doesFileExist path
  if not exists
    then pure (Loaded [] [] Nothing)
    else do
      content <- try (BS.readFile path)
      case either (\(_ :: IOException) -> Nothing) decodeOutbox content of
        Just (entries, foreign') -> pure (Loaded entries foreign' Nothing)
        Nothing -> do
          stamp <- formatTime defaultTimeLocale "%Y%m%d-%H%M%S" <$> getCurrentTime
          let aside = path <> ".unreadable-" <> stamp
          moved <- try (renameFile path aside)
          pure (Loaded [] [] (either (\(_ :: IOException) -> Nothing) (const (Just aside)) moved))

-- | The entries in a file's contents, and those that are not understood.
-- 'Nothing' if it is not a list of entries at all. An empty file is an empty
-- outbox.
decodeOutbox :: BS.ByteString -> Maybe ([Entry], [Value])
decodeOutbox content
  | BS8.all isSpace content = Just ([], [])
  | otherwise = do
      values <- decodeStrict' content :: Maybe [Value]
      let classify v = maybe (Right v) Left (parseMaybe parseJSON v)
      pure (partitionEithers (map classify values))

encodeOutbox :: [Value] -> [Entry] -> [Value]
encodeOutbox foreign' entries = map toJSON entries ++ foreign'

-- | Replace the outbox file: synced to disk, and reporting a failure rather
-- than hiding it. See 'JsonStore.saveJsonFileDurably'.
saveOutbox :: [Value] -> [Entry] -> IO (Either String ())
saveOutbox foreign' entries = do
  path <- outboxPath
  either (Left . show) Right <$> saveJsonFileDurably path (encodeOutbox foreign' entries)

--------------------------------------------------------------------------------
-- Timestamps on a retry
--------------------------------------------------------------------------------

-- | How far in the past an entry's time has to be before it is safe to send.
-- WaniKani rejects a timestamp ahead of its own clock, so a local clock
-- running fast can poison the value we saved (see 'Api.reviewBody'). A
-- minute is far more than any plausible drift between two NTP-disciplined
-- machines, and far less than the gap between a session that could not send
-- and the run that retries.
clockSkewMargin :: NominalDiffTime
clockSkewMargin = 60

-- | The timestamp to send an entry with, or 'Nothing' to let WaniKani stamp
-- it from its own clock.
--
-- The stored time is what we want -- that is when it happened, and WaniKani
-- schedules the next review from it -- but only while it is safely in the
-- past. A timestamp that is barely older than now, or ahead of it, is more
-- likely to be a fast clock than a real time, and sending it would fail the
-- request. Deferring to the server's clock costs at most the delay between
-- the two attempts.
retryStamp :: UTCTime -> Entry -> Maybe UTCTime
retryStamp now e
  | diffUTCTime now (eAt e) > clockSkewMargin = Just (eAt e)
  | otherwise                                 = Nothing
