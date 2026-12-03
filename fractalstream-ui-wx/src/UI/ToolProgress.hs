{- |
Module      : UI.ToolProgress
Description : Running a tool's event handler, with a way to stop it if it's slow.

A tool's handler is worked out on another thread ('HandlerRun'), while the
UI waits for it for a moment. Most handlers finish well within that, and
then it's as if they'd run on the UI thread. One that doesn't gets a modal
window saying it's running, with a spinner and buttons to stop it, or to
stop it and switch back to the Navigate tool. Either way, its effects (its
changes to the tool's variables, and its drawing) are applied on the UI
thread, and only if it finished without an error and wasn't stopped.

The window is modal, so nothing else in the app can be used while the
handler runs; but wx timers still fire, and could start another tool's
handler (an @on timer@ or @on refresh@ one), so only one handler runs at a
time: another one that's asked for meanwhile is skipped.
-}
module UI.ToolProgress
  ( RunOutcome(..)
  , Running(..)
  , runWithProgress
  ) where

import FractalStream.Prelude hiding (get)

import Actor.Event (HandlerRun(..), HandlerCancelled(..), newCancelFlag, cancelRun)

import Graphics.UI.WX hiding (when, Color, Layout, finally)
import qualified Graphics.UI.WXCore.Events as WX
import Graphics.UI.WXCore.WxcClassesMZ (windowDestroy)
import UI.Spinner (spinnerRing)

import Control.Concurrent (forkIO)
import Control.Concurrent.Async (async, cancel, poll, waitCatch, Async)
import Control.Exception (SomeException, fromException, finally)
import Data.IORef
import Data.Time (getCurrentTime, diffUTCTime)
import System.IO.Unsafe (unsafePerformIO)
import System.Timeout (timeout)
import Text.Printf (printf)

-- | How a tool handler's run went.
data RunOutcome
  = RunFinished (IO ())
    -- ^ it finished: apply its effects (on the UI thread)
  | RunFailed SomeException
    -- ^ it failed, with no effect
  | RunStopped Bool
    -- ^ it was stopped, with no effect; and whether to switch back to the
    -- Navigate tool
  | RunSkipped
    -- ^ another handler was running, so this one didn't run

-- | What's running: a tool's handler (by the tool's name), or an
-- overlay's button's (by its label) or timer's (by its name), which have
-- no tool to switch from.
data Running = ToolRunning String | ButtonRunning String | TimerRunning String

-- | How the window names what's running.
runningName :: Running -> String
runningName = \case
  ToolRunning name -> "the \"" ++ name ++ "\" tool"
  ButtonRunning name -> "\"" ++ name ++ "\""
  TimerRunning name -> "the overlay's \"" ++ name ++ "\" timer"

-- | Whether a tool handler is running, anywhere in the app.
handlerRunning :: IORef Bool
handlerRunning = unsafePerformIO (newIORef False)
{-# NOINLINE handlerRunning #-}

-- | How long to wait for a handler before showing that it's running.
patience :: Int
patience = 250000  -- microseconds

-- | Run a tool's handler, or an overlay button's (which is named in the
-- window, over the given one), as the module's description says.
runWithProgress :: Window a -> Running -> HandlerRun -> IO RunOutcome
runWithProgress owner what run = do
  busy <- atomicModifyIORef' handlerRunning (\b -> (True, b))
  if busy then pure RunSkipped else go `finally` writeIORef handlerRunning False
  where
    go = do
      flag <- newCancelFlag
      worker <- async (startHandlerRun run flag)
      timeout patience (waitCatch worker) >>= \case
        Just result -> pure (outcomeOf result)
        Nothing -> showRunning owner what worker (cancelRun flag)

outcomeOf :: Either SomeException (IO ()) -> RunOutcome
outcomeOf = \case
  Right apply -> RunFinished apply
  Left err | Just HandlerCancelled <- fromException err -> RunStopped False
           | otherwise -> RunFailed err

-- | The modal window shown while a handler runs, until it finishes or is
-- stopped.
showRunning :: Window a -> Running -> Async (IO ()) -> IO () -> IO RunOutcome
showRunning owner what worker stopWorker = do
  d <- dialog owner [ text := case what of { ToolRunning _ -> "Running a tool"; _ -> "Running" } ]
  p <- panel d []
  message <- staticText p [ text := "Running " ++ runningName what ++ "..." ]
  spinner <- spinnerRing p
  seconds <- staticText p [ text := "0 s" ]
  stopButton <- button p [ text := "Stop" ]
  navigateButton <- button p [ text := "Stop and switch to Navigate" ]
  -- (a button has no tool to switch from)
  let isTool = case what of { ToolRunning _ -> True; _ -> False }
  unless isTool $ set navigateButton [ visible := False ]
  set d [ layout := container p $ margin 12 $ column 10
            [ row 8 [ hfill (minsize (sz 360 (-1)) (widget message))
                    , widget spinner
                    , valignCenter (widget seconds) ]
            , row 8 ([ hglue, widget stopButton ] ++ [ widget navigateButton | isTool ]) ] ]
  started <- getCurrentTime
  -- Whether the handler has been asked to stop, and if so, whether to
  -- switch to Navigate afterwards.
  stopping <- newIORef Nothing
  let stopRun toNavigate = readIORef stopping >>= \case
        Just _ -> pure ()
        Nothing -> do
          writeIORef stopping (Just toNavigate)
          -- (compiled code stops at its flag; the interpreter, at an
          -- asynchronous exception, which waits for compiled code to
          -- notice its flag: so not from the UI thread)
          stopWorker
          void (forkIO (cancel worker))
          set message [ text := "Stopping " ++ runningName what ++ "..." ]
          set stopButton [ enabled := False ]
          set navigateButton [ enabled := False ]
  result <- showModal d $ \done -> do
    set stopButton [ on command := stopRun False ]
    set navigateButton [ on command := stopRun True ]
    -- (closing the window stops the handler too; the window goes once
    -- it has stopped)
    WX.windowOnClose d (stopRun False)
    ticker <- timer d [ interval := 100 ]
    set ticker [ on command := poll worker >>= \case
                   Just r -> set ticker [ enabled := False ] >> done (Just r)
                   Nothing -> do
                     now <- getCurrentTime
                     let elapsed = floor (realToFrac (diffUTCTime now started) :: Double) :: Int
                     set seconds [ text := printf "%d s" elapsed ] ]
  void (windowDestroy d)
  readIORef stopping <&> \case
    Just toNavigate -> RunStopped toNavigate
    Nothing -> maybe (RunStopped False) outcomeOf result
