module Plether.Keeper.Wakeup
  ( Wakeup
  , newWakeup
  , signalWakeup
  , waitWakeup
  ) where

import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Monad (void)
import Data.Maybe (isJust)
import System.Timeout (timeout)

-- A single pending signal bounds memory and coalesces duplicate notifications.
-- This interrupts idle waiting only; callers must not cancel active execution.
newtype Wakeup = Wakeup (MVar ())

newWakeup :: IO Wakeup
newWakeup = Wakeup <$> newEmptyMVar

signalWakeup :: Wakeup -> IO ()
signalWakeup (Wakeup signal) = void $ tryPutMVar signal ()

waitWakeup :: Wakeup -> Int -> IO Bool
waitWakeup (Wakeup signal) delayMicros
  | delayMicros <= 0 = isJust <$> tryTakeMVar signal
  | otherwise = isJust <$> timeout delayMicros (takeMVar signal)
