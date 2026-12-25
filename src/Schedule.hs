-- | The review schedule of the next 24 hours as text: one table, shared by
-- @minaosou reviews@, the Schedule screen and a session's Ctrl-v overlay,
-- so the three cannot drift apart.
module Schedule
  ( scheduleHeader
  , scheduleRows
  ) where

import qualified Api
import Util (strPadLeft, strPadRight)

import Data.Time (TimeZone, UTCTime, utcToLocalTime)
import Data.Time.Format (defaultTimeLocale, formatTime)

-- | The line above the rows, with its columns where theirs are.
scheduleHeader :: String
scheduleHeader = "Hour (local)          New  Open"

-- | One row for each of the next 24 hours: the hour in local time, the
-- reviews that become available in it, and how many are open by then.
scheduleRows :: TimeZone -> UTCTime -> Api.Summary -> [String]
scheduleRows tz now summary =
  [ strPadRight 20 (hour start) <> "  "
    <> strPadLeft 3 (show new) <> "  "
    <> strPadLeft 4 (show open)
  | (start, new, open) <- Api.reviewsPerHourNext24 now summary ]
  where
    hour = formatTime defaultTimeLocale "%F %H:00" . utcToLocalTime tz
