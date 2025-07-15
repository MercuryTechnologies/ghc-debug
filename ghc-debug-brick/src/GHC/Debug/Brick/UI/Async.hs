module GHC.Debug.Brick.UI.Async where

import Brick
import Brick.BChan
import Control.Monad.IO.Class
import Control.Concurrent
import Lens.Micro.Platform
import Data.Text (Text)

import GHC.Debug.Brick.Model
import Data.Time.Clock

asyncAction_ :: Text -> IO a -> EventM n OperationalState ()
asyncAction_ desc  action = asyncAction desc action (\_ -> return ())

-- | Abort the currently 'running_task', if there is any, and
-- set the given 'ThreadId' as the new running task.
--
-- This is important to avoid hanging threads and zombies.
setPendingTask :: ThreadId -> EventM n OperationalState ()
setPendingTask tid = do
  os <- get
  case os ^. running_task of
    Just oldTid -> liftIO $ killThread oldTid
    Nothing -> pure ()
  put $ os & running_task .~ Just tid

asyncAction :: Text -> IO a -> (a -> EventM Name OperationalState ()) -> EventM n OperationalState ()
asyncAction desc action final = do
  eventChan <- view event_chan <$> get
  tid <- (liftIO $ forkIO $ do
    writeBChan eventChan (ProgressMessage desc)
    start <- getCurrentTime
    res <- action
    end <- getCurrentTime
    writeBChan eventChan (AsyncFinished (final res))
    writeBChan eventChan (ProgressFinished desc (end `diffUTCTime` start)))
  setPendingTask tid
  modify resetFooter
