{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module Config
  ( MinaosouConfig(..)
  , loadConfig
  , parseConfig
  , initConfig
  , defaultBatchSize
  , defaultRequeueAfter
  , defaultSubmitAsYouGo
  , defaultAudioAutoplay
  , setConfigValues
  , saveConfigValues
  , configPath
  ) where

import Control.Exception (IOException, catch, try)
import Data.Char (isSpace, toLower)
import System.Directory
  ( XdgDirectory(XdgConfig)
  , createDirectoryIfMissing
  , doesFileExist
  , getXdgDirectory
  , renameFile
  )
import System.FilePath ((</>), takeDirectory)
import System.IO (hFlush, readFile', stdout)
#ifdef HAS_POSIX
import Data.Bits ((.|.))
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode)
#else
import System.Directory
  ( Permissions(readable, writable), emptyPermissions, setPermissions )
#endif

-- | Shared default values, used both in Main and in the init wizard.
defaultBatchSize :: Int
defaultBatchSize = 10

defaultRequeueAfter :: Int
defaultRequeueAfter = 7

-- | Each review goes out as its item is completed, unless the file says
-- otherwise (since 2.0).
defaultSubmitAsYouGo :: Bool
defaultSubmitAsYouGo = True

defaultAudioAutoplay :: Bool
defaultAudioAutoplay = False

data MinaosouConfig = MinaosouConfig
  { cfgToken :: Maybe String
  , cfgBatchSize :: Maybe Int
  , cfgRequeueAfter :: Maybe Int
  , cfgAudioPlayer :: Maybe String
  , cfgAudioAutoplay :: Maybe Bool
  , cfgSubmitAsYouGo :: Maybe Bool
  , cfgLessonBatchSize :: Maybe Int
  , cfgTtsCommand :: Maybe String
    -- ^ Reads a lesson's example sentences aloud; unset, they are not.
  } deriving (Show, Eq)

-- Loads ~/.config/minaosou/config (via XDG)
--
-- The read is strict ('readFile''). With lazy 'readFile' the handle stays
-- open until the parsed values are forced, and 'lookupKey' stops at the
-- first match rather than consuming to EOF -- so the handle was still open
-- (and the file still locked) when 'writeConfigInteractive' tried to write
-- the same path, making @minaosou init@ fail outright with
-- @withFile: resource busy (file is locked)@ whenever a config already
-- existed.
loadConfig :: IO MinaosouConfig
loadConfig = do
  base <- getXdgDirectory XdgConfig "minaosou"
  let path = base </> "config"
  content <- readFile' path `catch` \(_ :: IOException) -> pure ""
  pure $ parseConfig content

parseConfig :: String -> MinaosouConfig
parseConfig s =
  MinaosouConfig
    { cfgToken        = lookupKey "token"        ls
    , cfgBatchSize    = lookupInt "batch_size"   ls
    , cfgRequeueAfter = lookupInt "requeue_after" ls
    , cfgAudioPlayer  = lookupKey "audio_player" ls
    , cfgAudioAutoplay = lookupBool "audio_autoplay" ls
    , cfgSubmitAsYouGo = lookupBool "submit_as_you_go" ls
    , cfgLessonBatchSize = lookupInt "lesson_batch_size" ls
    , cfgTtsCommand = lookupKey "tts_command" ls
    }
  where ls = lines s

lookupKey :: String -> [String] -> Maybe String
lookupKey key ls =
  -- The @c : _@ pattern does the work of two guards at once: it drops blank
  -- lines (an empty trim result simply doesn't match) and names the first
  -- character, so the comment check needs no partial 'head'.
  case [ val | line <- ls
             , line'@(c : _) <- [trim line]
             , c /= '#'
             , (k, rest) <- [break (=='=') line']
             , trim k == key
             , let val = trim (drop 1 rest)
             , not (null val)
             ] of
    (v:_) -> Just v
    []    -> Nothing

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

configPath :: IO FilePath
configPath = do
  base <- getXdgDirectory XdgConfig "minaosou"
  pure (base </> "config")

-- | Change some keys in a config file's text, and nothing else: comments,
-- blank lines, other keys and their order stay as they were. A key that is
-- there gets its value replaced in place; one that is not is added at the
-- end; 'Nothing' removes the key.
setConfigValues :: [(String, Maybe String)] -> String -> String
setConfigValues changes content =
  unlines (concatMap rewrite (lines content) ++ added)
  where
    keyOf line = case trim line of
      t@(c : _) | c /= '#', (k, '=' : _) <- break (== '=') t -> Just (trim k)
      _ -> Nothing
    present = [ k | Just k <- map keyOf (lines content) ]
    rewrite line = case keyOf line >>= \k -> (,) k <$> lookup k changes of
      Just (k, Just v) -> [k <> "=" <> v]
      Just (_, Nothing) -> []
      Nothing -> [line]
    added = [ k <> "=" <> v | (k, Just v) <- changes, k `notElem` present ]

-- | Write changed keys into the config file (see 'setConfigValues'), with
-- the same owner-only permissions as @minaosou init@ gives it.
saveConfigValues :: [(String, Maybe String)] -> IO (Either String ())
saveConfigValues changes = do
  path <- configPath
  existing <- readFile' path `catch` \(_ :: IOException) -> pure ""
  r <- try (do createDirectoryIfMissing True (takeDirectory path)
               writeConfigFile path (setConfigValues changes existing))
  pure (either (\(e :: IOException) -> Left (show e)) Right r)

-- | Interactively create (or overwrite) ~/.config/minaosou/config.
-- Prompts for each value; pressing Enter accepts the shown default.
initConfig :: IO ()
initConfig = do
  base <- getXdgDirectory XdgConfig "minaosou"
  let path = base </> "config"

  existing   <- loadConfig
  fileExists <- doesFileExist path

  if fileExists
    then do
      putStrLn ("Config file already exists at: " <> path)
      putStr "Overwrite? [y/N] "
      hFlush stdout
      answer <- getLine
      if map toLower answer `elem` ["y", "yes"]
        then writeConfigInteractive base path existing
        else putStrLn "Aborted."
    else do
      putStrLn ("Creating config at: " <> path)
      writeConfigInteractive base path existing

writeConfigInteractive :: FilePath -> FilePath -> MinaosouConfig -> IO ()
writeConfigInteractive dir path existing = do
  token      <- promptToken (cfgToken existing)
  batchSize  <- prompt "Batch size (0 = all available)" (Just (maybe (show defaultBatchSize)  show (cfgBatchSize existing)))
  requeueAft <- prompt "Requeue after (positions)" (Just (maybe (show defaultRequeueAfter) show (cfgRequeueAfter existing)))
  audioPlay  <- prompt "Audio player command (leave empty to disable)" (cfgAudioPlayer existing)
  autoplay   <- prompt "Auto-play reading audio on first appearance of a vocab reading question? [y/N]"
                  (Just (if cfgAudioAutoplay existing == Just True then "y" else "n"))
  lessonBatch <- prompt "Lessons per batch (leave empty to use your WaniKani setting)"
                  (show <$> cfgLessonBatchSize existing)
  tts        <- prompt "Command to read example sentences aloud (leave empty to disable)" (cfgTtsCommand existing)
  asYouGo    <- prompt "Send each review to WaniKani as soon as its item is completed, instead of at the end of the batch? [Y/n]"
                  (Just (if cfgSubmitAsYouGo existing == Just False then "n" else "y"))

  let lineFor key val = key <> "=" <> val
      yes answer = map toLower answer `elem` ["y", "yes"]
      autoplayOn = yes autoplay
      content = unlines $ concat
        [ [lineFor "token"        token]
        , [lineFor "batch_size"    batchSize  | not (null batchSize)]
        , [lineFor "requeue_after" requeueAft | not (null requeueAft)]
        , [lineFor "audio_player"  audioPlay  | not (null audioPlay)]
        , [lineFor "audio_autoplay" "true"    | autoplayOn]
        , [lineFor "submit_as_you_go" "false" | not (yes asYouGo)]
        , [lineFor "lesson_batch_size" lessonBatch | not (null lessonBatch)]
        , [lineFor "tts_command" tts | not (null tts)]
        ]

  createDirectoryIfMissing True dir
  writeConfigFile path content
  putStrLn ("Config written to: " <> path)

-- | Write the config with owner-only permissions. It holds a live API
-- token, so it must not be world-readable -- and the restricted mode is set
-- on a temp file that is then renamed into place, so the real config never
-- exists on disk in a readable-by-everyone state, not even briefly.
writeConfigFile :: FilePath -> String -> IO ()
writeConfigFile path content = do
  let tmp = path <> ".tmp"
  writeFile tmp content
  restrictToOwner tmp
  renameFile tmp path

-- | Make a file readable and writable by its owner only.
--
-- 'setPermissions' is not enough on POSIX: it only modifies the /owner/
-- mode bits and leaves group and other exactly as the umask left them, so
-- it cannot take away the world-readability a default 022 umask gives a
-- freshly written file. It is still the best available fallback where
-- 'setFileMode' does not exist.
restrictToOwner :: FilePath -> IO ()
#ifdef HAS_POSIX
restrictToOwner path = setFileMode path (ownerReadMode .|. ownerWriteMode)
#else
restrictToOwner path =
  setPermissions path (emptyPermissions { readable = True, writable = True })
#endif

-- | Prompt for the API token. Unlike other fields, an existing token is
-- never echoed back (a secret shouldn't be shown on screen unnecessarily) --
-- pressing Enter just keeps it as-is. If there's no existing token to fall
-- back on, an empty answer would silently write an unusable config, so
-- re-prompt instead of accepting it.
promptToken :: Maybe String -> IO String
promptToken existing = do
  let hint = case existing of
               Just _  -> " [keep existing]"
               Nothing -> ""
  putStr ("WaniKani API token (required)" <> hint <> ": ")
  hFlush stdout
  input <- getLine
  case (trim input, existing) of
    ("", Just t)  -> pure t
    ("", Nothing) -> do
      putStrLn "A token is required."
      promptToken existing
    (v, _)        -> pure v

-- | Prompt the user for a value. Shows the default in brackets; Enter accepts it.
prompt :: String -> Maybe String -> IO String
prompt label mDefault = do
  let defStr = maybe "" (\d -> " [" <> d <> "]") mDefault
  putStr (label <> defStr <> ": ")
  hFlush stdout
  input <- getLine
  pure $ case (trim input, mDefault) of
    ("", Just d) -> d
    ("", Nothing) -> ""
    (v,  _)      -> v

lookupInt :: String -> [String] -> Maybe Int
lookupInt key ls =
  case lookupKey key ls of
    Just v  -> case reads v of
                 [(n, "")] -> Just n
                 _         -> Nothing
    Nothing -> Nothing

lookupBool :: String -> [String] -> Maybe Bool
lookupBool key ls =
  case map toLower <$> lookupKey key ls of
    Just v | v `elem` ["true", "1", "yes"] -> Just True
           | v `elem` ["false", "0", "no"] -> Just False
    _ -> Nothing
