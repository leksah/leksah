{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
-- | Who may talk to leksah's UI server.
--
-- Every window of the IDE is a page served by leksah's own Warp server, and a
-- page there can drive the whole IDE, terminals included.  So the server has
-- two listeners, each behind its own gate:
--
-- * __Local__ ('localGate'): plain HTTP on @127.0.0.1@, port @p@, always.
--   Being on loopback is not enough on its own: a web page from anywhere,
--   open in a browser on this machine, can make that browser send requests to
--   @127.0.0.1@.  So the gate also wants a loopback @Host@ (which stops DNS
--   rebinding: a page whose own domain is made to resolve to 127.0.0.1) and,
--   when there is an @Origin@, this server's own (which stops other sites
--   opening the jsaddle websocket, or posting to the server).
--
-- * __Remote__ ('remoteGate'): HTTPS on every IPv4 interface, port
--   @'remotePort' p@, only while remote access is on (@leksah-cmd remote
--   enable@ writes 'remoteTokenFile' and the certificate).  Every request
--   must carry the token.  A client proves it has the token once, with
--   @?leksah-token=…@ on any URL (the pairing URL @leksah-cmd remote url@
--   prints); the gate answers with a redirect to the same URL without it,
--   setting a Secure, HttpOnly, SameSite=Strict cookie, and checks that cookie
--   on every later request (the page, its assets, the websocket and the
--   terminal frames are all same-origin).  The token is read on every request,
--   so @leksah-cmd remote disable@ locks remote clients out at once.
--
-- __Pairing codes__: the QR code Workspace ▸ Pair a Phone… shows does NOT
-- carry the token.  It carries a one-time code ('newPairCode'): random, good
-- for one use and for 'pairCodeLife' at most, and revoked when the dialog
-- closes.  The app trades it for the token with @POST /leksah-pair@ over the
-- pinned connection, and keeps the token in its Keychain.  So a copy of the
-- code (a photo, a phone's camera app passing it on) is worthless once the
-- phone has paired or the dialog has gone.  Its URL scheme is
-- @org.leksah.remote:@, not @https:@, so a phone's camera app offers it to
-- the Leksah app and never opens it in a browser.
--
-- The certificate is self-signed.  The pairing URL also carries its SHA-256
-- fingerprint (@leksah-cert=…@), and the iOS and Android apps accept that
-- certificate and no other: the connection is private, and the app knows it
-- is talking to this leksah, on any network.
--
-- (Nothing here under the GHC JavaScript backend: there is no server.)
module IDE.Web.RemoteAccess
#if defined(ghcjs_HOST_OS)
  () where
#else
  ( serveLeksah
  , serveRemoteWhenFree
  , localGate
  , remoteGate
  , remotePort
  , remoteTokenFile
  , remoteCertFile
  , remoteKeyFile
  , readRemoteToken
  , remoteListeningPort
  , pairingUrls
  , pairingQrUrls
  , revokePairCode
  , pairCodeLife
  , isLoopback
  , deviceHeader
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Monad (when)
import Control.Exception (IOException, SomeException, bracket, catch, finally, try)
import Crypto.Hash (SHA256(..), hashWith)
import Crypto.Random (getRandomBytes)
import qualified Data.Map.Strict as M
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Text.Printf (printf)
import Data.Bits (shiftR, xor, (.|.))
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isDigit, isSpace, toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, isPrefixOf, nub, tails)
import Data.PEM (pemContent, pemParseBS)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Network.HTTP.Types as H
import Network.Socket
       (Family(..), SockAddr(..), SocketOption(..), SocketType(..), bind, close, defaultProtocol,
        setSocketOption,
        hostAddressToTuple, hostAddress6ToTuple, socket)
import qualified Network.Wai as W
import Network.Wai.Handler.Warp
       (defaultSettings, runSettings, setHost, setPort, setTimeout)
import Network.Wai.Handler.WarpTLS (runTLS, tlsSettingsMemory)
import Data.Time.Format.ISO8601 (iso8601Show)
import System.Directory (doesFileExist, getModificationTime)
#if !defined(mingw32_HOST_OS)
import System.Posix.Files (ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
#endif
import System.Info (os)
import qualified System.IO as IO
import System.IO.Unsafe (unsafePerformIO)
import System.Process (readProcess)

import IDE.Paths (sidecarPath)
import IDE.Web.RemoteSecrets
       (Device(..), Secret(..), devicesFile, readDevices, readSecret, remoteOnFile, writeDevices)

-- | Serve leksah's UI on loopback port @p@, and over HTTPS on
-- @'remotePort' p@ as well if remote access is on when it starts.  Both stop
-- when the loopback server does (ghci mode kills its thread).
serveLeksah :: Int -> W.Application -> IO ()
serveLeksah p app = do
  remote <- readRemoteToken
  rtid <- traverse (const (forkIO (serveRemote p app))) remote
  runSettings (setHost "127.0.0.1" . setPort p $ setTimeout 3600 defaultSettings)
              (localGate app)
    `finally` mapM_ killThread rtid

-- | The HTTPS listener of a handoff successor ("IDE.Web.Handoff"), which
-- serves its own UI on a port of its own while its predecessor still holds
-- @'remotePort' p@: wait for the port to come free (the predecessor retires
-- once this instance's UI is up), then listen.  Phones reconnect to it.
--
-- Waits as long as it takes, while remote access stays on.  The check binds
-- the way Warp does (SO_REUSEADDR), so the predecessor's closed phone
-- connections lingering in TIME_WAIT don't hold it up; and a listener that
-- stops within seconds of starting (its bind lost to someone else after
-- all) goes back to waiting rather than leaving this run without one.
serveRemoteWhenFree :: Int -> W.Application -> IO ()
serveRemoteWhenFree p app = go False
  where
    go said = readRemoteToken >>= mapM_ (const (do
      free <- portFree
      if not free
        then do
          when (not said) . say $ "LEK remote access: waiting for port "
            <> show (remotePort p) <> " (the instance handing over still has it)"
          threadDelay 500000 >> go True
        else do
          t0 <- getCurrentTime
          serveRemote p app
          t1 <- getCurrentTime
          when (diffUTCTime t1 t0 < 5) (threadDelay 2000000 >> go True)))
    portFree = either (\(_ :: IOException) -> False) (const True) <$> try
      (bracket (socket AF_INET Stream defaultProtocol) close $ \s -> do
         setSocketOption s ReuseAddr 1
         bind s (SockAddrInet (fromIntegral (remotePort p)) 0))
    say = IO.hPutStrLn IO.stderr

-- | The HTTPS listener for other machines.
--
-- The certificate is read ONCE, here, and the listener serves those bytes:
-- the fingerprint the QR code pins ('pairingTargets') is computed from the
-- same bytes, so a @leksah-cmd remote reset@ (a new certificate on disk) can
-- never make this leksah hand out a fingerprint its listener does not match.
-- The new certificate is served from the next start.
serveRemote :: Int -> W.Application -> IO ()
serveRemote p app = do
  certF <- remoteCertFile
  -- The key from the login Keychain on macOS ("IDE.Web.RemoteSecrets"),
  -- the certificate (public) from its file.
  mkey <- readSecret TlsKey
  certOk <- doesFileExist certF
  pems <- case mkey of
    Just key | certOk -> (Just . (, key) <$> B.readFile certF)
                           `catch` \(_ :: IOException) -> return Nothing
    _ -> return Nothing
  case pems of
   Nothing -> say "LEK remote access is on, but there is no certificate: run `leksah-cmd remote enable` again"
   Just (cert, key) -> case certFingerprintOf cert of
    Nothing -> say "LEK remote access is on, but its certificate is unreadable: run `leksah-cmd remote reset`"
    Just fp -> do
      say $ "LEK remote access is on: HTTPS on port " <> show (remotePort p)
            <> " for other machines that have the token"
      writeIORef remoteListening (Just (remotePort p, fp))
      (runTLS (tlsSettingsMemory cert key)
             (setHost "*4" . setPort (remotePort p) $ setTimeout 3600 defaultSettings)
             (remoteGate app)
        `catch` \(e :: SomeException) ->
          say ("LEK remote access: the HTTPS listener stopped: " <> show e))
        `finally` writeIORef remoteListening Nothing
  where say = IO.hPutStrLn IO.stderr

-- | The HTTPS port, and the fingerprint of the certificate it serves, while
-- this leksah's remote listener is up.
{-# NOINLINE remoteListening #-}
remoteListening :: IORef (Maybe (Int, String))
remoteListening = unsafePerformIO (newIORef Nothing)

-- | The port remote clients can reach this leksah on, if they can now.
remoteListeningPort :: IO (Maybe Int)
remoteListeningPort = fmap fst <$> readIORef remoteListening

-- | The pairing URLs for this leksah, labelled with their host: its mDNS name
-- (macOS) first, then each IPv4 address but loopback.  Each carries the token
-- and the certificate's SHA-256 fingerprint ('remoteGate').  Left: why there
-- are none.  (leksah-cmd's @remoteUrls@ builds the same ones.)
pairingUrls :: IO (Either Text [(Text, Text)])
pairingUrls = readRemoteToken >>= \case
  Nothing -> return (Left "Remote access has been turned off.")
  Just tok -> pairingTargets "https" ("leksah-token=" <> BC.unpack tok)

-- | What the QR code shows: like 'pairingUrls', but with a fresh one-time
-- code ('newPairCode') in place of the token, and the @org.leksah.remote:@
-- scheme.  Also returns the code, for 'revokePairCode'.
pairingQrUrls :: IO (Either Text (Text, [(Text, Text)]))
pairingQrUrls = readRemoteToken >>= \case
  Nothing -> return (Left "Remote access has been turned off.")
  Just _ -> do
    code <- newPairCode
    r <- pairingTargets "org.leksah.remote" ("leksah-pair=" <> T.unpack code)
    case r of
      Left why -> revokePairCode code >> return (Left why)
      Right us -> return (Right (code, us))

-- | @scheme://HOST:PORT/?CRED&leksah-cert=FP@ for each address of this
-- machine a phone might reach.
pairingTargets :: String -> String -> IO (Either Text [(Text, Text)])
pairingTargets scheme cred = readIORef remoteListening >>= \case
  Nothing -> return (Left "Remote access is not on in this leksah.")
  Just (port, fp) -> do
        mdns <- if os == "darwin"
          then (\n -> [ trim n <> ".local" | not (null (trim n)) ])
                 <$> (readProcess "scutil" ["--get", "LocalHostName"] "" `catch` none)
          else return []
        ifs <- readProcess "ifconfig" [] "" `catch` \(_ :: IOException) ->
                 readProcess "ip" ["-4", "-o", "addr", "show"] "" `catch` none
        let addrs = nub [ takeWhile (/= '/') a
                        | l <- lines ifs, ("inet" : a : _) <- tails (words l)
                        , all (\c -> isDigit c || c `elem` ("./" :: String)) a
                        , not ("127." `isPrefixOf` a) ]
            url h = scheme <> "://" <> h <> ":" <> show port <> "/?" <> cred
                    <> "&leksah-cert=" <> fp
        return . Right $ [ (T.pack h, T.pack (url h)) | h <- mdns <> addrs ]
  where
    none (_ :: IOException) = return ""
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | The one-time pairing codes now valid, with when each expires.  In memory
-- only: a restart forgets them all.
{-# NOINLINE pairCodes #-}
pairCodes :: IORef (M.Map B.ByteString UTCTime)
pairCodes = unsafePerformIO (newIORef M.empty)

-- | How long a pairing code lasts at most, in seconds (the dialog showing it
-- closes after the same time, and revokes it sooner if closed sooner).
pairCodeLife :: Int
pairCodeLife = 120

-- | A new pairing code: 32 random bytes, as hex.
newPairCode :: IO Text
newPairCode = do
  bytes <- getRandomBytes 32 :: IO B.ByteString
  now <- getCurrentTime
  let code = BC.pack (concatMap (printf "%02x") (B.unpack bytes))
  atomicModifyIORef' pairCodes $ \m ->
    (M.insert code (addUTCTime (fromIntegral pairCodeLife) now) (M.filter (> now) m), ())
  return (T.pack (BC.unpack code))

revokePairCode :: Text -> IO ()
revokePairCode c = atomicModifyIORef' pairCodes $ \m ->
  (M.delete (BC.pack (T.unpack c)) m, ())

-- | Use up pairing code @c@: True if it was valid (it is valid no more).
-- (The map lookup is not constant-time, but a guess has 256 random bits to
-- find, in two minutes.)
takePairCode :: B.ByteString -> IO Bool
takePairCode c = do
  now <- getCurrentTime
  atomicModifyIORef' pairCodes $ \m ->
    let live = M.filter (> now) m
    in (M.delete c live, B.length c == 64 && M.member c live)

-- | The SHA-256 fingerprint (lower-case hex) of a PEM certificate's DER bytes.
certFingerprintOf :: B.ByteString -> Maybe String
certFingerprintOf pem = case pemParseBS pem of
  Right (p : _) -> Just (show (hashWith SHA256 (pemContent p)))
  _             -> Nothing

-- | The port remote clients use when leksah's own is @p@: @p + 1000@ (4367
-- for the default 3367), so instances on neighbouring ports don't collide.
-- (leksah-cmd's @remoteUrls@ repeats this.)
remotePort :: Int -> Int
remotePort = (+ 1000)

-- | @~\/.leksah-0.17\/remote-access-token@: the token (hex), as @leksah-cmd
-- remote enable@ writes it.  No file, no remote access.
remoteTokenFile :: IO FilePath
remoteTokenFile = sidecarPath "remote-access-token"

-- | The HTTPS certificate and its private key (PEM), made by @leksah-cmd
-- remote enable@.
remoteCertFile, remoteKeyFile :: IO FilePath
remoteCertFile = sidecarPath "remote-tls/cert.pem"
remoteKeyFile  = sidecarPath "remote-tls/key.pem"

-- | The token, if remote access is on.  A token shorter than 32 characters
-- (a hand-edited file) is treated as none.
--
-- Asked on every request, so it costs a @stat@: remote access is on while
-- 'remoteOnFile' exists, and the token (in the login Keychain on macOS) is
-- read again only when that file's time changes (@remote enable|reset@
-- rewrite it).  An install from before the marker (a token file, no marker)
-- counts as on.
readRemoteToken :: IO (Maybe B.ByteString)
readRemoteToken = (`catch` \(_ :: SomeException) -> return Nothing) $ do
  on <- remoteOnFile
  ex <- doesFileExist on
  legacy <- if ex then return False else remoteTokenFile >>= doesFileExist
  when legacy $ B.writeFile on ""
  if not (ex || legacy) then return Nothing else do
    t <- getModificationTime on
    readIORef tokenCache >>= \case
      Just (t', tok) | t' == t -> return tok
      _ -> do
        mt <- fmap (BC.filter isAlphaNum) <$> readSecret Token
        let tok = case mt of
              Just v | B.length v >= 32 -> Just v
              _                         -> Nothing
        writeIORef tokenCache (Just (t, tok))
        return tok

{-# NOINLINE tokenCache #-}
tokenCache :: IORef (Maybe (UTCTime, Maybe B.ByteString))
tokenCache = unsafePerformIO (newIORef Nothing)

-- | The phones paired with a code, read again only when the file changes.
currentDevices :: IO [Device]
currentDevices = (`catch` \(_ :: SomeException) -> return []) $ do
  f <- devicesFile
  ex <- doesFileExist f
  if not ex then [] <$ writeIORef devicesCache Nothing else do
    t <- getModificationTime f
    readIORef devicesCache >>= \case
      Just (t', ds) | t' == t -> return ds
      _ -> do
        ds <- readDevices
        writeIORef devicesCache (Just (t, ds))
        return ds

{-# NOINLINE devicesCache #-}
devicesCache :: IORef (Maybe (UTCTime, [Device]))
devicesCache = unsafePerformIO (newIORef Nothing)

-- | Who a presented token belongs to: the shared token's holder ("shared":
-- @remote url@'s links, phones paired before codes gave their own), or a
-- phone paired with a code (its id).  Nothing: no one.
tokenOwner :: B.ByteString -> B.ByteString -> IO (Maybe Text)
tokenOwner shared cand
  | sameToken shared cand = return (Just "shared")
  | otherwise = do
      ds <- currentDevices
      let h = BC.pack (hashHex cand)
      return $ case [ devId d | d <- ds, sameToken (BC.pack (devHash d)) h ] of
        (i : _) -> Just (T.pack i)
        []      -> Nothing

hashHex :: B.ByteString -> String
hashHex = show . hashWith SHA256

-- | The request header the gate sets to say which token a remote request
-- came with ('tokenOwner'), so a phone's connections can be found and closed
-- when it is turned away ("IDE.Web.WarpJSaddle").  Any copy a client sends
-- is removed first.
deviceHeader :: H.HeaderName
deviceHeader = "X-Leksah-Device"

-- | A new phone, paired with a code: its own token (returned), with only its
-- hash kept ('IDE.Web.RemoteSecrets.Device').
addDevice :: W.Request -> IO B.ByteString
addDevice req = do
  tokBytes <- getRandomBytes 32 :: IO B.ByteString
  idBytes  <- getRandomBytes 3 :: IO B.ByteString
  now <- getCurrentTime
  let tok = BC.pack (concatMap (printf "%02x") (B.unpack tokBytes))
      i = concatMap (printf "%02x") (B.unpack idBytes)
      ua = maybe "" (map toLower . BC.unpack) (lookup H.hUserAgent (W.requestHeaders req))
      -- (the apps pair with their HTTP client, not the web view: iOS's
      -- says CFNetwork and Darwin, Android's okhttp or Dalvik)
      name | "ipad" `isInfixOf'` ua      = "iPad"
           | "iphone" `isInfixOf'` ua    = "iPhone"
           | "android" `isInfixOf'` ua || "dalvik" `isInfixOf'` ua
             || "okhttp" `isInfixOf'` ua = "Android"
           | "cfnetwork" `isInfixOf'` ua = "iPhone/iPad (Leksah app)"
           | otherwise                   = "unknown device"
      isInfixOf' n h = any (n `isPrefixOf`) (tails h)
      addr = takeWhile (/= ':') (show (W.remoteHost req))
  ds <- readDevices
  writeDevices ownerOnly (ds <> [Device i (hashHex tok) (takeWhile (/= '.') (iso8601Show now) <> "Z") name addr])
  IO.hPutStrLn IO.stderr $ "LEK paired a phone (" <> name <> ", id " <> i <> ") at " <> show (W.remoteHost req)
  return tok
  where
    ownerOnly f = do
      B.writeFile f ""
#if !defined(mingw32_HOST_OS)
      setFileMode f (ownerReadMode `unionFileModes` ownerWriteMode)
#endif

-- | A connection from this machine.
isLoopback :: SockAddr -> Bool
isLoopback = \case
  SockAddrInet _ h -> let (a, _, _, _) = hostAddressToTuple h in a == 127
  SockAddrInet6 _ _ h _ -> case hostAddress6ToTuple h of
    (0, 0, 0, 0, 0, 0, 0, 1)            -> True    -- ::1
    (0, 0, 0, 0, 0, 0xffff, hi, _)      -> hi `shiftR` 8 == 127  -- ::ffff:127.x
    _                                   -> False
  SockAddrUnix _ -> True

-- | The loopback listener's gate (see the module header): a loopback peer, a
-- loopback @Host@, and no @Origin@ but this server's own.
localGate :: W.Middleware
localGate app req respond
  | not (isLoopback (W.remoteHost req)) =
      refuse req respond "This port is for this machine only."
  | maybe False (not . loopbackName . hostPart) (W.requestHeaderHost req) =
      refuse req respond "Open leksah as http://127.0.0.1 or http://localhost."
  | not (sameOrigin "http" req) =
      refuse req respond "Requests from other sites are not accepted."
  | otherwise = app req respond
  where
    loopbackName h = h `elem` ["127.0.0.1", "localhost", "[::1]"]
                     || ".localhost" `B.isSuffixOf` h

-- | The HTTPS listener's gate (see the module header).
remoteGate :: W.Middleware
remoteGate app req respond
  | not (sameOrigin "https" req) =
      refuse req respond "Requests from other sites are not accepted."
  | otherwise = readRemoteToken >>= \case
      Nothing -> respond (forbidden "Remote access to this leksah is turned off.")
      Just tok
        -- A phone pairing: trade a one-time code for the token (see the
        -- module header).  POST, so no cache or history keeps the answer.
        --
        -- This is answered before any token is checked, so the body is read
        -- only for a POST, and only up to 'pairBodyLimit': a larger one is
        -- refused without being read in full (a multi-GB upload from anyone
        -- on the network would otherwise be buffered in leksah's memory).
        | W.pathInfo req == ["leksah-pair"] -> do
            mbody <- if W.requestMethod req == "POST"
                       then readBodyUpTo pairBodyLimit req
                       else return Nothing
            ok <- case mbody of
                    Just body -> takePairCode (BC.filter (not . isSpace) body)
                    Nothing   -> return False
            if ok
              then do
                -- The phone gets a token of its own, not the shared one,
                -- so it can be turned away alone (@remote revoke@).
                devTok <- addDevice req
                respond $ W.responseLBS H.status200
                  [ (H.hContentType, "text/plain; charset=utf-8")
                  , (H.hCacheControl, "no-store") ]
                  (LBS.fromStrict devTok)
              else refuse req respond
                "That pairing code is not valid: it has been used, or it has expired. Show a new one with Workspace > Pair a Phone..."
        | otherwise -> do
            fromCookie <- firstOwner tok (cookieValues req)
            fromParam <- case lookup tokenParam (W.queryString req) of
              Just (Just t) -> fmap (, t) <$> tokenOwner tok t
              _             -> return Nothing
            -- A token in the URL wins over the cookie, and replaces it: a
            -- phone that pairs again comes back with its new token while
            -- its old cookie still holds the shared one.
            case (fromParam, fromCookie) of
              (Nothing, Just who) -> app (tagged who) respond
              (Just (_, t), _) -> respond $ W.responseLBS H.status302
                [ (H.hLocation, W.rawPathInfo req <> H.renderQuery True
                                  (filter ((`notElem` [tokenParam, certParam]) . fst)
                                          (W.queryString req)))
                , ("Set-Cookie", cookieName <> "=" <> t
                    <> "; Path=/; Secure; HttpOnly; SameSite=Strict; Max-Age=31536000")
                , (H.hCacheControl, "no-store") ]
                ""
              _ -> refuse req respond $
                "This leksah needs its remote-access token: open the URL "
                <> "`leksah-cmd remote url` prints on the machine running it."
  where
    firstOwner _ [] = return Nothing
    firstOwner tok (c : cs) = tokenOwner tok c >>= maybe (firstOwner tok cs) (return . Just)
    tagged who = req { W.requestHeaders =
      (deviceHeader, BC.pack (T.unpack who))
        : filter ((/= deviceHeader) . fst) (W.requestHeaders req) }

-- | The most a pairing request's body may be: the 64-hex-digit code, with
-- room for a trailing newline.
pairBodyLimit :: Int
pairBodyLimit = 128

-- | The request body, if it is at most @limit@ bytes.  Reads chunks only
-- until the limit is passed, so a huge body costs a few chunks, not memory.
readBodyUpTo :: Int -> W.Request -> IO (Maybe B.ByteString)
readBodyUpTo limit req = go 0 []
  where
    go n acc = do
      chunk <- W.getRequestBodyChunk req
      let n' = n + B.length chunk
      if B.null chunk then return (Just (B.concat (reverse acc)))
      else if n' > limit then return Nothing
      else go n' (chunk : acc)

-- | No @Origin@ header (a plain navigation, an image…), or one naming this
-- very server: @scheme://@ and the request's own @Host@.  Browsers send
-- @Origin@ with every websocket handshake and cross-origin request, and a
-- page cannot forge it, so this keeps other sites out, and sandboxed frames
-- too (their origin is @null@).
sameOrigin :: B.ByteString -> W.Request -> Bool
sameOrigin scheme req = case lookup H.hOrigin (W.requestHeaders req) of
  Nothing -> True
  Just o  -> case W.requestHeaderHost req of
    Nothing -> False
    Just h  -> BC.map toLower o == BC.map toLower (scheme <> "://" <> h)

-- | The host name in a @Host@ header, without the port, lower case.
hostPart :: B.ByteString -> B.ByteString
hostPart h = BC.map toLower $
  if "[" `B.isPrefixOf` h
    then BC.takeWhile (/= ']') h <> "]"             -- [::1]:3367
    else BC.takeWhile (/= ':') h

tokenParam, certParam, cookieName :: B.ByteString
tokenParam = "leksah-token"
certParam  = "leksah-cert"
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

-- | Answer 403, and say so on stderr (leksah's log), with what was wrong, so
-- a front end that gets shut out is easy to diagnose.
refuse :: W.Request -> (W.Response -> IO W.ResponseReceived) -> LBS.ByteString
       -> IO W.ResponseReceived
refuse req respond msg = do
  IO.hPutStrLn IO.stderr $ "LEK refused " <> show (W.remoteHost req) <> " "
    <> BC.unpack (W.requestMethod req) <> " " <> BC.unpack (W.rawPathInfo req)
    <> " Host=" <> maybe "-" BC.unpack (W.requestHeaderHost req)
    <> " Origin=" <> maybe "-" BC.unpack (lookup H.hOrigin (W.requestHeaders req))
    <> ": " <> BC.unpack (LBS.toStrict msg)
  respond (forbidden msg)

forbidden :: LBS.ByteString -> W.Response
forbidden msg = W.responseLBS H.status403
  [(H.hContentType, "text/plain; charset=utf-8"), (H.hCacheControl, "no-store")]
  (msg <> "\n")
#endif
