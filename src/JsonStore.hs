{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Shared persistence for minaosou's small JSON state files in the XDG config
-- directory (@leeches.json@, @pending_reviews.json@). Both follow the same
-- rules: never crash a study session over local state, and never lose state
-- that was already on disk.
module JsonStore
  ( configFilePath
  , loadJsonFile
  , saveJsonFile
  , saveJsonFileDurably
  ) where

import Control.Exception (IOException, catch, try)
import Control.Monad (void)
import Data.Aeson (FromJSON, ToJSON, decodeStrict', encode)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import System.Directory
  ( XdgDirectory(XdgConfig)
  , createDirectoryIfMissing
  , getXdgDirectory
  , renameFile
  )
import System.FilePath ((</>), takeDirectory)
#ifdef HAS_POSIX
import Control.Exception (finally, onException)
import System.IO (IOMode(WriteMode), hClose, hFlush, openBinaryFile)
import System.Posix.IO (closeFd, handleToFd)
import System.Posix.Unistd (fileSynchronise)
#endif

-- | Path to a state file in minaosou's XDG config directory.
configFilePath :: FilePath -> IO FilePath
configFilePath name = do
  base <- getXdgDirectory XdgConfig "minaosou"
  pure (base </> name)

-- | Read and decode a JSON state file, soft-failing to @fallback@ on a
-- missing, unreadable, or corrupt file (matching 'Config.loadConfig'\'s
-- convention -- local state must never crash a session).
--
-- The read is deliberately __strict__. With a lazy 'BL.readFile' the file
-- handle stays open and unread until the decoded value is forced, and these
-- files get rewritten in place moments later -- so a lazy read that had not
-- been forced yet would be served from the file /after/ it had already been
-- truncated for writing, silently yielding empty or partial data. That
-- exact interaction lost pending reviews: merging a new failure into a
-- non-empty @pending_reviews.json@ dropped entries instead of appending.
loadJsonFile :: FromJSON a => a -> FilePath -> IO a
loadJsonFile fallback path = do
  content <- BS.readFile path `catch` \(_ :: IOException) -> pure BS.empty
  pure (maybe fallback id (decodeStrict' content))

-- | Encode and write a JSON state file. Best-effort: a failure here must
-- never crash the caller.
--
-- The write goes to a sibling temp file which is then renamed over the
-- target, so the previous contents survive intact unless the new ones were
-- written in full. Writing in place would truncate the file on open, i.e.
-- destroy the old state before knowing the new state can be written.
saveJsonFile :: ToJSON a => FilePath -> a -> IO ()
saveJsonFile path value = void (writeAtomically BL.writeFile path value)

-- | Like 'saveJsonFile', but for state that must not be lost: the bytes are
-- forced to disk before the rename, and a failure is /returned/ rather than
-- swallowed, so the caller can tell the user their data is only in memory.
--
-- This is what the review outbox uses. An answered review is written here
-- before it is sent, which only protects it if the write has really
-- happened -- a file still sitting in the page cache does not survive a
-- power cut, and a full disk must not pass for a saved review.
saveJsonFileDurably :: ToJSON a => FilePath -> a -> IO (Either IOException ())
saveJsonFileDurably = writeAtomically writeSynced

writeAtomically
  :: ToJSON a
  => (FilePath -> BL.ByteString -> IO ()) -> FilePath -> a -> IO (Either IOException ())
writeAtomically write path value = try $ do
  createDirectoryIfMissing True (takeDirectory path)
  let tmp = path <> ".tmp"
  write tmp (encode value)
  renameFile tmp path

-- | Write a file and @fsync@ it. Where there is no @fsync@ to call, this is
-- an ordinary write.
writeSynced :: FilePath -> BL.ByteString -> IO ()
#ifdef HAS_POSIX
writeSynced path bytes = do
  h <- openBinaryFile path WriteMode
  (BL.hPut h bytes >> hFlush h) `onException` hClose h
  -- 'handleToFd' takes the descriptor over from the handle, which is closed
  -- by it; the descriptor is ours to close.
  fd <- handleToFd h
  fileSynchronise fd `finally` closeFd fd
#else
writeSynced = BL.writeFile
#endif
