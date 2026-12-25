{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Util
  ( strPadLeft
  , strPadRight
  , padRightWidth
  , groupDigits
  , median
  , shortErr
  , isRateLimit
  , httpStatus
  , isTransientFailure
  , trySync
  , displayWidth
  , wrapTextWidth
  , Loadable(..)
  , isLoading
  ) where

import Control.Exception
  ( SomeAsyncException
  , SomeException
  , displayException
  , fromException
  , throwIO
  , try
  )
import qualified Data.ByteString.Char8 as BS8
import Data.List (intercalate)
import Data.Text (Text)
import qualified Data.Text as T
import Graphics.Text.Width (safeWcwidth)
import qualified Network.HTTP.Client as HC
import qualified Network.HTTP.Req as Req
import Network.HTTP.Types (statusCode, statusMessage)

-- | Something that is fetched in the background, and where the fetching
-- stands. A screen shows whichever of these it finds.
data Loadable a
  = NotLoaded
  | Loading Text    -- ^ under way, with what is known of the progress (may be empty)
  | Loaded a
  | LoadFailed Text
  deriving (Show, Eq)

isLoading :: Loadable a -> Bool
isLoading (Loading _) = True
isLoading _           = False

-- | Pad a String on the left with spaces to at least n characters (right-aligns text).
strPadLeft :: Int -> String -> String
strPadLeft n s = replicate (max 0 (n - length s)) ' ' <> s

-- | Pad a String on the right with spaces to at least n characters (left-aligns text).
strPadRight :: Int -> String -> String
strPadRight n s = s <> replicate (max 0 (n - length s)) ' '

-- | Like 'strPadRight', but to a /display/ width: a kanji or kana takes two
-- terminal cells, so padding by character count leaves every column after
-- it one cell further right per wide character.
padRightWidth :: Int -> String -> String
padRightWidth n s = s <> replicate (max 0 (n - displayWidth (T.pack s))) ' '

-- | Thousands separators, so a five- or six-figure review count can be read
-- at a glance rather than counted digit by digit.
groupDigits :: Int -> String
groupDigits n
  | n < 0     = '-' : groupDigits (negate n)
  | otherwise = reverse (intercalate "," (chunksOf3 (reverse (show n))))
  where
    chunksOf3 [] = []
    chunksOf3 s  = let (a, b) = splitAt 3 s in a : chunksOf3 b

-- | Median of an already-sorted list, averaging the middle pair when the
-- count is even. 'Nothing' for an empty one, since there is no sensible
-- answer to report and a zero would read as a real measurement.
median :: [Double] -> Maybe Double
median [] = Nothing
median xs
  | odd n     = Just (xs !! mid)
  | otherwise = Just ((xs !! (mid - 1) + xs !! mid) / 2)
  where
    n   = length xs
    mid = n `div` 2

-- | Terminal display width of text: East-Asian wide characters (kanji, kana)
-- count as 2 cells, control characters as 0 -- matching how vty actually
-- renders them. Brick's built-in 'txtWrap' instead measures by 'T.length'
-- (one per code point), so a wrapped line containing CJK is under-measured
-- and overflows its pane, and the terminal clips the right edge -- the
-- classic "the line break is off by one (per wide char)" symptom.
displayWidth :: Text -> Int
displayWidth = T.foldl' (\acc c -> acc + safeWcwidth c) 0

-- | Greedy word-wrap to a maximum /display/ width (wide-char aware), for use
-- where Brick's 'txtWrap' would miscount CJK. Existing newlines are kept as
-- hard breaks (and blank lines preserved). A line that already fits is
-- returned verbatim, so deliberate alignment spacing on short lines is
-- untouched.
--
-- Lines break at spaces, and also between Japanese characters, which have
-- no spaces between words: a Japanese sentence used to be one unbreakable
-- "word" and ran off the edge of the screen. The usual rules for where a
-- Japanese line may not break are kept: closing punctuation (。、」！ …),
-- small kana and the long-vowel mark stay with what precedes them, and an
-- opening bracket stays with what follows. Anything still wider than the
-- limit on its own (a long URL) is cut at the limit rather than overflowing.
wrapTextWidth :: Int -> Text -> [Text]
wrapTextWidth limit = concatMap wrapParagraph . T.splitOn "\n"
  where
    w = max 1 limit
    wrapParagraph para
      | displayWidth para <= w = [para]
      | otherwise = case concatMap (hardSplit w) (concatMap (pieces w) (spacedWords para)) of
          []     -> [""]
          (x:xs) -> fill (snd x) xs
    fill cur [] = [cur]
    fill cur ((spaced, y) : ys)
      | displayWidth joined <= w = fill joined ys
      | otherwise                = cur : fill y ys
      where joined = cur <> (if spaced then " " else "") <> y

-- | The space-separated words of a paragraph, each with whether a space came
-- before it.
spacedWords :: Text -> [(Bool, Text)]
spacedWords para = zip (False : repeat True) (T.words para)

-- | A word as the pieces a line may break between. A word that fits on a
-- line stays whole -- so a short Japanese word inside English prose is not
-- split -- and only a wider one (a Japanese sentence, which has no spaces)
-- is broken between its characters.
pieces :: Int -> (Bool, Text) -> [(Bool, Text)]
pieces w (spaced, word)
  | displayWidth word <= w = [(spaced, word)]
  | otherwise = case go [] (T.unpack word) of
      []              -> []
      ((_, p) : rest) -> (spaced, p) : rest
  where
    go cur [] = [ (False, T.pack (reverse cur)) | not (null cur) ]
    go [] (c : cs) = go [c] cs
    go cur@(prev : _) (c : cs)
      | canBreakBetween prev c = (False, T.pack (reverse cur)) : go [c] cs
      | otherwise              = go (c : cur) cs

-- | Whether a line may break between these two adjacent characters (no
-- space between them): only next to a wide character, and not before
-- closing punctuation or after an opening bracket.
canBreakBetween :: Char -> Char -> Bool
canBreakBetween a b =
  (wide a || wide b) && not (b `elem` noBreakBefore) && not (a `elem` noBreakAfter)
  where wide ch = safeWcwidth ch > 1

noBreakBefore, noBreakAfter :: String
noBreakBefore = "。、，．・：；！？）」』】〉》〕｝ー々ゝゞヽヾぁぃぅぇぉっゃゅょゎァィゥェォッャュョヮヵヶ…‥〜!?.,:;)]}"
noBreakAfter  = "「『（【〈《〔｛([{"

-- | A piece too wide for any line, cut into pieces that fit.
hardSplit :: Int -> (Bool, Text) -> [(Bool, Text)]
hardSplit w (spaced, t)
  | displayWidth t <= w = [(spaced, t)]
  | otherwise = (spaced, chunk) : hardSplit w (False, rest)
  where
    (chunk, rest) = takeWidth (T.unpack t)
    takeWidth = go 0 []
      where
        go _ acc [] = (T.pack (reverse acc), T.empty)
        go n acc (c : cs)
          | n + safeWcwidth c > w, not (null acc) = (T.pack (reverse acc), T.pack (c : cs))
          | otherwise = go (n + safeWcwidth c) (c : acc) cs

-- | One-line, human-readable summary of an exception, short enough to drop
-- into a TUI line or a log entry.
--
-- HTTP exceptions get explicit handling rather than a plain
-- 'displayException'. 'HC.HttpException'\'s 'Show' instance dumps the entire
-- 'HC.Request' record -- fifteen-odd lines of host/port/header boilerplate --
-- /before/ the 'HC.HttpExceptionContent' that says what actually went wrong.
-- Summarising by taking the first line (as this used to) therefore rendered
-- every network failure alike as the same constant, information-free string
-- @"VanillaHttpException (HttpExceptionRequest Request {"@, which made a 429
-- rate-limit indistinguishable from a dropped connection or a 422 rejection
-- in both the Done-screen details and the logs.
shortErr :: SomeException -> String
shortErr = truncateTo 200 . unwords . words . describe
  where
    truncateTo n s
      | length s > n = take (n - 3) s <> "..."
      | otherwise    = s

describe :: SomeException -> String
describe e
  | Just (Req.VanillaHttpException hc) <- fromException e = describeHttp hc
  | Just (Req.JsonHttpException msg)   <- fromException e = "malformed JSON in response: " <> msg
  | Just hc                            <- fromException e = describeHttp hc
  | otherwise                                             = displayException e

-- | Whether an exception is WaniKani refusing the request because the
-- account's request budget is spent (HTTP 429), as opposed to anything the
-- caller could fix by trying harder. Worth telling apart, because the useful
-- advice is "wait a minute", not "check your token".
isRateLimit :: SomeException -> Bool
isRateLimit e = case httpContent e of
  Just (HC.StatusCodeException resp _) -> statusCode (HC.responseStatus resp) == 429
  _                                    -> False

-- | The HTTP status WaniKani answered with, when the exception is a refused
-- request at all. 'Nothing' covers everything that never got a status back:
-- a dropped connection, a timeout, a malformed body.
httpStatus :: SomeException -> Maybe Int
httpStatus e = case httpContent e of
  Just (HC.StatusCodeException resp _) -> Just (statusCode (HC.responseStatus resp))
  _                                    -> Nothing

-- | Whether a failed request is worth sending again unchanged: the
-- connection failed or timed out, or the server said it was overloaded or
-- broken. A 4xx about the request itself is not -- it would fail the same
-- way again.
--
-- Recognises the exception both bare and wrapped by @req@. Which of the two
-- a piece of code gets to see depends on where it sits relative to @req@'s
-- own handler, and matching only one of them is how the retry on connection
-- failures was dead for as long as it existed.
isTransientFailure :: SomeException -> Bool
isTransientFailure e = case httpContent e of
  Just (HC.StatusCodeException resp _) ->
    statusCode (HC.responseStatus resp) `elem` [408, 429, 500, 502, 503, 504]
  Just HC.ResponseTimeout        -> True
  Just HC.ConnectionTimeout      -> True
  Just (HC.ConnectionFailure _)  -> True
  Just HC.ConnectionClosed       -> True
  Just HC.NoResponseDataReceived -> True
  _                              -> False

httpContent :: SomeException -> Maybe HC.HttpExceptionContent
httpContent e
  | Just (Req.VanillaHttpException hc) <- fromException e = fromHttp hc
  | Just hc                            <- fromException e = fromHttp hc
  | otherwise                                             = Nothing
  where
    fromHttp (HC.HttpExceptionRequest _ c) = Just c
    fromHttp _                             = Nothing

describeHttp :: HC.HttpException -> String
describeHttp (HC.InvalidUrlException url reason) = "invalid URL " <> url <> ": " <> reason
describeHttp (HC.HttpExceptionRequest _ content) = describeContent content

-- | 'HC.StatusCodeException' likewise buries the status behind a full
-- 'HC.Response' dump, so pull the code out explicitly -- it is the single
-- most useful thing to know here (429 = rate limited, 422 = WaniKani
-- rejected the review outright, 401 = bad token).
describeContent :: HC.HttpExceptionContent -> String
describeContent (HC.StatusCodeException resp body) =
  let st      = HC.responseStatus resp
      summary = "HTTP " <> show (statusCode st) <> " " <> BS8.unpack (statusMessage st)
  in if BS8.null body
       then summary
       else summary <> ": " <> BS8.unpack (BS8.take 200 body)
describeContent other = show other

-- | Like @'try' \@'SomeException'@, but never swallows an /asynchronous/
-- exception (thread cancellation, timeout, Ctrl-C) -- those are rethrown so
-- the thread can actually die.
--
-- This matters wherever a caught exception is turned into a data-level
-- failure: 'Control.Concurrent.Async.mapConcurrently' cancels its siblings
-- as soon as one action throws, and a plain @try@ would record each of those
-- cancellations as an ordinary "this review failed" outcome -- persisting it
-- for a retry of a request that was never actually attempted.
trySync :: IO a -> IO (Either SomeException a)
trySync act = do
  result <- try act
  case result of
    Left e | isAsync e -> throwIO e
    _                  -> pure result
  where
    isAsync e = case fromException e :: Maybe SomeAsyncException of
      Just _  -> True
      Nothing -> False
