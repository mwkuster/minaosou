{-# LANGUAGE OverloadedStrings #-}

-- | Facade for the Tui subsystem. Re-exports the public surface from
-- 'Tui.State' and provides the entry point 'runStudyTui'.
module Tui
  ( module Tui.State
  , runStudyTui
  ) where

import Tui.State
import Tui.Draw (drawUi, theMap)
import Tui.Event (SessionEnv(..), handleEvent, shuffle, autoplayIfNeeded)

import Brick
import Brick.BChan (BChan, newBChan, writeBChan)
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCP

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (bracket)
import Control.Monad (forever)
import Data.Time (getCurrentTime)

-- | Run one study session: ask the batch's questions, show the Done screen,
-- and come back with what the person decided.
runStudyTui :: StudyConfig -> SessionData -> SessionIO -> IO SessionOutcome
runStudyTui cfg sd io = do
  queue <- spaceOutSameSubject <$> shuffle (concatMap mkQuestions (sdSubjects sd))
  chan  <- newBChan 10
  -- The timer runs off the wall clock at TUI start, not a time the caller
  -- fetched (which may be several API calls old).
  start <- getCurrentTime
  -- Reviews left over from an earlier run may already be on their way.
  sync  <- shPoll (sioSync io)

  let st0 = applySync sync (initSession cfg sd start queue)
      env = SessionEnv { envIO = io, envChan = chan }
      buildVty = VCP.mkVty V.defaultConfig
  initialVty <- buildVty
  finalState <-
    withTicker chan $
      customMain initialVty buildVty (Just chan) (app env) st0
  pure (sessionOutcome finalState)

-- | Run an action with a background thread feeding the session timer a 'Tick'
-- once a second. The thread is killed when the action finishes, so a
-- multi-batch session doesn't accumulate one ticker per batch.
withTicker :: BChan AppEvent -> IO a -> IO a
withTicker chan =
  bracket (forkIO tick) killThread . const
  where
    tick = forever $ do
      threadDelay 1000000
      writeBChan chan . Tick =<< getCurrentTime

app :: SessionEnv -> App AppState AppEvent Name
app env = App
  { appDraw         = drawUi
  , appChooseCursor = neverShowCursor
  , appHandleEvent  = handleEvent env
  , appStartEvent   = autoplayIfNeeded
  , appAttrMap      = const theMap
  }
