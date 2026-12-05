-- | A process-global queue of "open the Pair a Phone… dialog" requests,
-- drained into the active window by "IDE.Web.WindowBridge".  Mirrors
-- 'IDE.Web.AddServerRequest'.
module IDE.Web.PairPhoneRequest
  ( requestPairPhone
  , nextPairPhoneRequest
  ) where

import Control.Concurrent.Chan (Chan, newChan, writeChan, readChan)
import System.IO.Unsafe (unsafePerformIO)

{-# NOINLINE pairPhoneChan #-}
pairPhoneChan :: Chan ()
pairPhoneChan = unsafePerformIO newChan

-- | Ask for the Pair a Phone… dialog (the menu command).
requestPairPhone :: IO ()
requestPairPhone = writeChan pairPhoneChan ()

-- | Block until the next request.
nextPairPhoneRequest :: IO ()
nextPairPhoneRequest = readChan pairPhoneChan
