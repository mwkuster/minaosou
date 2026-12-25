-- | Facade for the study-session TUI: the session's state and logic
-- ('Tui.State'), its key handling ('Tui.Event') and its drawing
-- ('Tui.Draw'). A session is one screen of the application ("App"), which
-- starts it with 'startSession', hands it events, draws it, and acts on how
-- it was left ('stLeave').
module Tui
  ( module Tui.State
  , SessionEnv(..)
  , handleEvent
  , autoplayIfNeeded
  , verticalStep
  , drawUi
  , theMap
  , wideTxtWrap
  , hintBox
  , scheduleBody
  , startSession
  ) where

import Tui.State
import Tui.Draw (drawUi, hintBox, scheduleBody, theMap, wideTxtWrap)
import Tui.Event (SessionEnv(..), handleEvent, shuffle, autoplayIfNeeded, verticalStep)

import Data.Time (getCurrentTime)

-- | The state a session on this batch starts in: its questions shuffled
-- and spaced out, and its clock started now.
startSession :: StudyConfig -> SessionData -> IO AppState
startSession cfg sd = do
  queue <- spaceOutSameSubject <$> shuffle (concatMap mkQuestions (sdSubjects sd))
  start <- getCurrentTime
  pure (initSession cfg sd start queue)
