{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Reading text aloud through a command the user configures
-- (@tts_command@): minaosou hands the command the text on its standard
-- input, and the command writes audio to its standard output, which is
-- played with @audio_player@. Which engine does the speaking is the
-- command's business -- a script calling VOICEVOX, voicebox, a local
-- model; see @contrib/tts/@.
--
-- Each spoken text is kept in a cache, so a slow engine is waited for once
-- per sentence and a replay is instant. The cache key includes the command,
-- so changing engine or voice does not replay the old one's recordings.
module Speech
  ( speechCacheDir
  , cacheKey
  , synthesizeCached
  , speak
  , playWith
  ) where

import Control.Concurrent.Async (concurrently)
import Control.Exception (IOException, throwIO, try)
import Control.Monad (unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word64)
import Data.Bits (xor)
import Numeric (showHex)
import System.Directory
  ( XdgDirectory(XdgCache), createDirectoryIfMissing, doesFileExist
  , getXdgDirectory, renameFile )
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO (hClose, hSetBinaryMode)
import System.Process
  ( CreateProcess(..), StdStream(..), createProcess, shell, spawnProcess, waitForProcess )

speechCacheDir :: IO FilePath
speechCacheDir = getXdgDirectory XdgCache ("minaosou" </> "speech")

-- | The file name a text's recording is kept under, for this command.
-- FNV-1a over the command and the text; a collision would replay the wrong
-- sentence, which at 64 bits over a few thousand sentences is not a worry.
cacheKey :: String -> Text -> String
cacheKey command text = pad (showHex (fnv (BS.unpack bytes)) "") <> ".audio"
  where
    bytes = TE.encodeUtf8 (T.pack command) <> BS.singleton 0 <> TE.encodeUtf8 text
    fnv :: [Word8] -> Word64
    fnv = foldl (\h b -> (h `xor` fromIntegral b) * 1099511628211) 14695981039346656037
    pad s = replicate (16 - length s) '0' <> s

-- | The recording of this text: from the cache, or made with the command and
-- then cached. Throws, with the command's own complaint, if it fails or
-- produces nothing.
synthesizeCached :: FilePath -> String -> Text -> IO FilePath
synthesizeCached dir command text = do
  createDirectoryIfMissing True dir
  let path = dir </> cacheKey command text
  cached <- doesFileExist path
  unless cached $ do
    (audio, code, err) <- runSynthesizer command text
    case code of
      ExitFailure n -> failWith ("exited with " <> show n) err
      ExitSuccess
        | BS.null audio -> failWith "produced no audio" err
        | otherwise -> do
            -- Into place in one step, so an interrupted run never leaves a
            -- half-written recording to be replayed from then on.
            let tmp = path <> ".tmp"
            BS.writeFile tmp audio
            renameFile tmp path
  pure path
  where
    failWith what err =
      throwIO (userError ("tts_command " <> what <> firstLine err))
    firstLine err = case filter (not . all isSpace) (lines (BS8.unpack err)) of
      (l : _) -> ": " <> take 200 l
      []      -> ""

-- | Run the command with the text on its standard input; its output and
-- error output are read at the same time, so neither can fill up and stall
-- it.
runSynthesizer :: String -> Text -> IO (BS.ByteString, ExitCode, BS.ByteString)
runSynthesizer command text = do
  (Just hin, Just hout, Just herr, ph) <-
    createProcess (shell command) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe }
  mapM_ (`hSetBinaryMode` True) [hin, hout, herr]
  void . try @IOException $ BS.hPut hin (TE.encodeUtf8 text)
  void . try @IOException $ hClose hin
  (out, err) <- concurrently (BS.hGetContents hout) (BS.hGetContents herr)
  code <- waitForProcess ph
  pure (out, code, err)

-- | Make (or find) the recording of a text and play it with the player
-- command. Returns once playback has started.
speak :: String -> String -> Text -> IO ()
speak player command text = do
  dir  <- speechCacheDir
  path <- synthesizeCached dir command text
  playWith player path

-- | Start the audio player command on a file or a URL, which goes last on
-- its command line, and do not wait for it to finish.
playWith :: String -> String -> IO ()
playWith player target = void (spawnProcess exe (args ++ [target]))
  where
    (exe, args) = case words player of
      []       -> ("mpv", [])
      (w : ws) -> (w, ws)
