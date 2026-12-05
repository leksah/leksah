{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Access to leksah's web UI from other machines (the iOS and Android remote
-- apps, or a browser on the LAN).
--
-- Every window of the IDE is a page served by leksah's own Warp server, and a
-- page there can drive the whole IDE, terminals included.  So by default the
-- server listens on the loopback interface only.  Remote access is turned on
-- by creating a token (@leksah-cmd remote enable@, which writes
-- 'remoteTokenFile'); at the next start the server then also listens on the
-- other interfaces, and 'remoteGate' turns away every request from another
-- machine that does not carry the token.
--
-- A client proves it has the token once, with @?leksah-token=…@ on any URL (the
-- pairing URL @leksah-cmd remote url@ prints).  The gate answers with a
-- redirect to the same URL without it, setting an HttpOnly cookie, and checks
-- that cookie on every later request: the page, its assets, the jsaddle
-- websocket and the terminal frames are all same-origin, so the browser sends
-- it with each.  The token is read on every remote request, so
-- @leksah-cmd remote disable@ locks remote clients out at once.
--
-- The connection itself is plain HTTP: anyone who can watch the network
-- between the phone and the Mac can see the token.  Use it on a network you
-- trust.
--
-- (Nothing here under the GHC JavaScript backend: there is no server.)
module IDE.Web.RemoteAccess
#if defined(ghcjs_HOST_OS)
  () where
#else
  ( remoteTokenFile
  , readRemoteToken
  , remoteAccessEnabled
  , remoteGate
  , isLoopback
  ) where

import Control.Exception (SomeException, catch)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum)
import Data.Maybe (isJust)
import qualified Network.HTTP.Types as H
import Network.Socket (SockAddr(..), hostAddressToTuple, hostAddress6ToTuple)
import qualified Network.Wai as W
import System.Directory (doesFileExist)

import IDE.Paths (sidecarPath)

-- | @~\/.leksah-0.17\/remote-access-token@: the token, as @leksah-cmd remote
-- enable@ writes it (hex).  No file, no remote access.
remoteTokenFile :: IO FilePath
remoteTokenFile = sidecarPath "remote-access-token"

-- | The token, if remote access is on.  A token shorter than 32 characters
-- (a hand-edited file) is treated as none.
readRemoteToken :: IO (Maybe B.ByteString)
readRemoteToken = (`catch` \(_ :: SomeException) -> return Nothing) $ do
  f <- remoteTokenFile
  ex <- doesFileExist f
  if not ex then return Nothing else do
    t <- BC.filter isAlphaNum <$> B.readFile f
    return (if B.length t >= 32 then Just t else Nothing)

-- | Whether to listen on every interface (else loopback only): decided once,
-- when the server starts.
remoteAccessEnabled :: IO Bool
remoteAccessEnabled = isJust <$> readRemoteToken

-- | A connection from this machine.
isLoopback :: SockAddr -> Bool
isLoopback = \case
  SockAddrInet _ h -> let (a, _, _, _) = hostAddressToTuple h in a == 127
  SockAddrInet6 _ _ h _ -> case hostAddress6ToTuple h of
    (0, 0, 0, 0, 0, 0, 0, 1)            -> True    -- ::1
    (0, 0, 0, 0, 0, 0xffff, hi, _)      -> hi `shiftR` 8 == 127  -- ::ffff:127.x
    _                                   -> False
  SockAddrUnix _ -> True

-- | Let requests from this machine through; ask the others for the token.
remoteGate :: W.Middleware
remoteGate app req respond
  | isLoopback (W.remoteHost req) = app req respond
  | otherwise = readRemoteToken >>= \case
      Nothing -> respond (forbidden "Remote access to this leksah is turned off.")
      Just tok
        | any (sameToken tok) (cookieValues req) -> app req respond
        | Just (Just t) <- lookup tokenParam (W.queryString req)
        , sameToken tok t ->
            respond $ W.responseLBS H.status302
              [ (H.hLocation, W.rawPathInfo req <> H.renderQuery True
                                (filter ((/= tokenParam) . fst) (W.queryString req)))
              , ("Set-Cookie", cookieName <> "=" <> tok
                  <> "; Path=/; HttpOnly; SameSite=Strict; Max-Age=31536000")
              , (H.hCacheControl, "no-store") ]
              ""
        | otherwise -> respond . forbidden $
            "This leksah needs its remote-access token: open the URL "
            <> "`leksah-cmd remote url` prints on the machine running it."

tokenParam, cookieName :: B.ByteString
tokenParam = "leksah-token"
cookieName = "leksah-remote"

-- | Every value of our cookie in the request's Cookie headers.
cookieValues :: W.Request -> [B.ByteString]
cookieValues req =
  [ B.drop 1 v
  | (n, hdr) <- W.requestHeaders req, n == "Cookie"
  , c <- BC.split ';' hdr
  , let (k, v) = BC.break (== '=') (BC.dropWhile (== ' ') c)
  , k == cookieName ]

-- | Compare without returning early, so the time taken says nothing about how
-- much of a guess was right.
sameToken :: B.ByteString -> B.ByteString -> Bool
sameToken a b = B.length a == B.length b
  && foldl' (.|.) 0 (B.zipWith xor a b) == 0

forbidden :: LBS.ByteString -> W.Response
forbidden msg = W.responseLBS H.status403
  [(H.hContentType, "text/plain; charset=utf-8"), (H.hCacheControl, "no-store")]
  (msg <> "\n")
#endif
