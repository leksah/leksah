{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Terminal input straight from a page, as an HTTP POST ('deliverInput',
-- served by "IDE.Web.WarpJSaddle" at @/leksah-input/TOKEN@), instead of
-- through a jsaddle callback.
--
-- A jsaddle callback carries no data: leksah is told the page called, and
-- must then ask the page for the argument — another round trip before the
-- key can go to tmux.  On a phone over Wi-Fi that was a round trip per key
-- spent before anything happened.  A POST carries the key with it.
--
-- Each pane's xterm registers a sink and gets an unguessable token (the
-- remote-access cookie already guards the server; the token keeps one page
-- from typing into another's pane).  The page numbers its input, so a POST
-- and the callback it falls back on can't reorder or double it.
module IDE.Web.InputSink
  ( registerInputSink
  , deliverInput
  ) where

import Control.Monad (void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import System.IO.Unsafe (unsafePerformIO)
#if !defined(ghcjs_HOST_OS)
import qualified Data.ByteString as B
import Numeric (showHex)

import Crypto.Random (getRandomBytes)
#endif

{-# NOINLINE sinksRef #-}
sinksRef :: IORef (M.Map Text (Text -> IO ()))
sinksRef = unsafePerformIO (newIORef M.empty)

-- | A new sink: its token, and how to remove it again.
registerInputSink :: (Text -> IO ()) -> IO (Text, IO ())
registerInputSink sink = do
  tok <- newToken
  atomicModifyIORef' sinksRef (\m -> (M.insert tok sink m, ()))
  return (tok, atomicModifyIORef' sinksRef (\m -> (M.delete tok m, ())))

-- | Hand input to the sink with this token.  False if there is none (the
-- page then sends it the old way).
deliverInput :: Text -> Text -> IO Bool
deliverInput tok input = M.lookup tok <$> readIORef sinksRef >>= \case
  Nothing   -> return False
  Just sink -> True <$ void (sink input)

-- | An unguessable token: 16 random bytes, in hex.
newToken :: IO Text
#if defined(ghcjs_HOST_OS)
-- The in-browser build has no server for a page to post to (and no crypton):
-- sinks are only asked for by phone windows, which it never has.  A counter
-- keeps the module whole.
newToken = atomicModifyIORef' counterRef (\n -> (n + 1, T.pack ("js" <> show n)))

{-# NOINLINE counterRef #-}
counterRef :: IORef Int
counterRef = unsafePerformIO (newIORef 0)
#else
newToken = do
  bytes <- getRandomBytes 16 :: IO B.ByteString
  return $ T.pack (concatMap (\w -> (if w < 16 then ('0' :) else id) (showHex w "")) (B.unpack bytes))
#endif
