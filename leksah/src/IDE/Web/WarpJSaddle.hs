{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- SPDX-License-Identifier: Apache-2.0
--
-- 'jsaddleOrWatched' is jsaddle-warp 0.9.9.7's @jsaddleOr@ (MIT, (c) Hamish
-- Mackenzie), with its two internal helpers, plus the one thing it lacks:
-- knowing when a browser connection has gone.

-- | The warp front end's jsaddle server, as jsaddle-warp's @jsaddleOr@, but it
-- notices a browser connection going away and tells the rest of leksah.
--
-- Under jsaddle-warp a page reload or a closed tab ends a connection with no
-- word to the application: its handler pings the socket only AFTER the
-- window's build has returned, and nothing ends the window's frame thread.  A
-- build, or a frame, waiting for a JavaScript reply from that browser then
-- waits for ever — under the frame lock every window shares, so no window,
-- the reloaded page included, can open again ("warp is not loading").
--
-- Here the socket is watched from the moment it is accepted, alongside the
-- build; when it goes, a build still running is interrupted
-- ('IDE.Web.WindowScope.ConnectionGone', which it reports as a failed build)
-- and 'IDE.Web.WindowScope.connectionClosed' retires the window.
-- (Nothing under the JS backend: there is no server there — and no wai or
-- websockets — and "IDE.Web.Main" imports this only outside it.)
module IDE.Web.WarpJSaddle
#if defined(ghcjs_HOST_OS)
  () where
#else
  ( jsaddleOrWatched
  , indexHtml
  , notePageBuilt
  , pageStatsReport
  , dropDeviceConnections
  ) where


import Control.Concurrent (forkIO, killThread, myThreadId, threadDelay, throwTo)
import Control.Concurrent.MVar (newEmptyMVar, readMVar, tryPutMVar, tryReadMVar)
import Control.Concurrent.STM (atomically, newEmptyTMVarIO, putTMVar, takeTMVar, tryTakeTMVar)
import Control.Exception (AsyncException, SomeException, bracket, catch, finally, fromException, handle, throwIO)
import Control.Monad (forever, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (decode, encode)
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import Data.Either (isRight)
import Data.Foldable (toList)
import Data.List (sort, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import qualified Data.ByteString.Lazy as LBS
import Data.ByteString.Lazy (ByteString)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as T (decodeUtf8, decodeUtf8With)
import qualified Network.HTTP.Types as H
import Network.HTTP.Types (Status(..))
import Network.Wai (Application, Response)
import qualified Network.Wai as W
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.WebSockets
       (ConnectionOptions(..), Connection, DataMessage(..), RequestHead(..), ServerApp,
        acceptRequest, pendingRequest, receiveDataMessage, sendPing, sendTextData)
import Control.Concurrent (ThreadId)
import Data.IORef (IORef)
import Data.Time.Clock (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Data.Int (Int64)
import qualified System.IO as IO
import System.IO.Unsafe (unsafePerformIO)

import Language.Javascript.JSaddle (askJSM)
import Language.Javascript.JSaddle.Run (runJavaScript)
import Language.Javascript.JSaddle.Types (Batch(..), JSM, JSContextRef(..), Results(..))

import IDE.Web.WindowScope (ConnectionGone(..), connectionClosed)
import IDE.Web.InputSink (deliverInput)
import Reflex.Dom.Builder.Immediate (setAsyncElementEvents)
import qualified Data.Text.Encoding.Error as TE (lenientDecode)

jsaddleOrWatched :: ConnectionOptions -> JSM () -> Application -> IO Application
jsaddleOrWatched opts0 entryPoint otherApp = do
    let opts = opts0 { connectionOnPong = connectionOnPong opts0 >> notePong }
    syncHandlers <- newIORef M.empty
    asyncHandlers <- newIORef M.empty
    -- The thread reading each connection's results socket (the page's
    -- second one), to be stopped with the connection: it holds the
    -- connection's result handler, and so its window, and a socket that just
    -- vanished would keep it waiting until the OS gave up on it.
    resultThreads <- newIORef M.empty
    let wsApp :: ServerApp
        wsApp pending_conn = do
            -- Which phone, if the remote gate said ("IDE.Web.RemoteAccess"):
            -- its connections close when it is turned away.
            let device = T.decodeUtf8With TE.lenientDecode <$>
                  lookup "X-Leksah-Device" (requestHeaders (pendingRequest pending_conn))
            conn <- acceptRequest pending_conn
            initMsg <- receiveDataMessage conn
            case textOf initMsg of
                Just "" -> do
                  stats <- newPageStats
                  -- When leksah last sent the page anything: how often to
                  -- ping it ('waitTillClosed').
                  lastSent <- newIORef =<< getCurrentTime
                  let sendBatch b = do
                          let bytes = encode b
                          countIn (psSent stats) (LBS.length bytes)
                          noteWaits stats b
                          getCurrentTime >>= writeIORef lastSent
                          sendTextData conn bytes
                  withBatchSender sendBatch $ \publishBatch -> do
                    ctxVar <- newEmptyMVar
                    rec (processResult, processSyncResult, start) <- runJavaScript publishBatch $ do
                            ctx <- contextId <$> askJSM
                            liftIO . void $ tryPutMVar ctxVar ctx
                            let syncKey = T.pack (show ctx)
                            liftIO $ atomicModifyIORef' pageStats (\m -> (M.insert syncKey stats m, ()))
                            liftIO $ atomicModifyIORef' syncHandlers (\m -> (M.insert syncKey processSyncResult m, ()))
                            liftIO $ atomicModifyIORef' asyncHandlers (\m -> (M.insert syncKey processResult m, ()))
                            liftIO $ sendTextData conn (encode syncKey)
                            -- A page over the network (a phone, a browser):
                            -- plain click/dblclick listeners don't hold it
                            -- for a round trip (reflex-dom's
                            -- 'setAsyncElementEvents'; the native windows
                            -- don't come through here, and keep theirs).
                            setAsyncElementEvents True
                            entryPoint
                    -- The socket is watched WHILE the window builds: a build
                    -- waiting on a browser that went away is interrupted, and
                    -- the window is retired either way.
                    me <- myThreadId
                    building <- newIORef True
                    closed <- newEmptyMVar
                    _ <- forkIO $ do
                        waitTillClosed conn lastSent stats device
                        stillBuilding <- readIORef building
                        if stillBuilding then throwTo me ConnectionGone else return ()
                        -- Forget the connection everywhere it was keyed.  The
                        -- handlers close over its jsaddle context, and so over
                        -- every callback the window gave the page and all they
                        -- hold (its whole network, the project file list
                        -- among it): kept, each closed connection kept its
                        -- window alive, ~50 MB a time.
                        tryReadMVar ctxVar >>= mapM_ (\ctx -> do
                            let k = T.pack (show ctx)
                            atomicModifyIORef' pageStats (\m -> (M.delete k m, ()))
                            atomicModifyIORef' syncHandlers (\m -> (M.delete k m, ()))
                            atomicModifyIORef' asyncHandlers (\m -> (M.delete k m, ()))
                            rt <- atomicModifyIORef' resultThreads (\m -> (M.delete k m, M.lookup k m))
                            mapM_ (`throwTo` ConnectionGone) rt)
                        tryReadMVar ctxVar >>= mapM_ connectionClosed
                        void (tryPutMVar closed ())
                    start `catch` \ConnectionGone -> return ()
                    writeIORef building False
                    logPageStats "connection closed; since the build" stats
                    readMVar closed
                Just syncKey ->
                    M.lookup (T.decodeUtf8 $ LBS.toStrict syncKey) <$> readIORef syncHandlers >>= \case
                      Nothing -> error "jsaddle missing sync message handler"
                      Just processResult -> do
                        let k = T.decodeUtf8 $ LBS.toStrict syncKey
                        me <- myThreadId
                        atomicModifyIORef' resultThreads (\m -> (M.insert k me m, ()))
                        mstats <- M.lookup k <$> readIORef pageStats
                        (`finally` atomicModifyIORef' resultThreads (\m -> (M.update (\t -> if t == me then Nothing else Just t) k m, ())))
                          . (`catch` \ConnectionGone -> return ()) . forever $
                          receiveDataMessage conn >>= \msg -> case textOf msg of
                              Just t -> do
                                  mapM_ (\st -> countIn (psReplies st) (LBS.length t)) mstats
                                  case decode t of
                                      Nothing -> error $ "jsaddle Results decode failed : " <> show t
                                      Just r  -> do
                                          mapM_ (`noteResult` r) mstats
                                          processResult r
                              _ -> error "jsaddle WebSocket unexpected binary data"
                _ -> error "jsaddle WebSocket unexpected binary data"

        -- Until the socket is gone: a browser that closes it properly (a
        -- reload: close code 1001) is seen at once, by reading — nothing else
        -- reads this socket after its first message (results come on the
        -- page's second one) — and one that vanishes (a dropped network) by
        -- pings failing.  (jsaddle-warp: pings only, every 10s and only
        -- after the build; a cleanly closed peer can keep accepting pings for
        -- a while — a reload took 20s to be noticed.)
        -- Gone when the socket closes, or when pings go unanswered for
        -- 'pongTimeout': a phone that vanished (out of range, its battery,
        -- the Mac asleep) leaves a socket that is still "open" for minutes,
        -- and a frame waiting on it would hold the frame lock every window
        -- shares.  (Pongs are seen on the reader thread: 'notePong'.)
        --
        -- That only matters while leksah is talking to the page: within
        -- 'activeFor' of sending it anything, a ping every 3s (as before).
        -- An idle connection is pinged every 'idlePingEvery' and allowed
        -- 'idlePongTimeout' — each ping wakes a phone's radio, and an idle
        -- page has nothing a frame could be waiting on.  The next send makes
        -- it active again at the next 3s tick, where the active limit
        -- applies to the time since it was last HEARD: a phone that died
        -- while idle is let go within about 'pongTimeout' + 3s of the frame
        -- that waits on it, as before.
        waitTillClosed :: Connection -> IORef UTCTime -> PageStats -> Maybe T.Text -> IO ()
        waitTillClosed conn lastSent stats device = do
            gone <- newEmptyMVar
            heard <- newIORef =<< getCurrentTime
            -- When the outstanding ping went, for its round trip ('notePong').
            pinged0 <- newIORef Nothing
            let done = void (tryPutMVar gone ())
            -- A phone turned away ('dropDeviceConnections') ends it as if gone.
            key <- atomicModifyIORef' deviceConnsNext (\n -> (n + 1, n))
            mapM_ (\d -> atomicModifyIORef' deviceConns (\m ->
                      (M.insertWith M.union d (M.singleton key done) m, ()))) device
            r <- forkIO $ do
                me <- myThreadId
                atomicModifyIORef' pongClocks (\m -> (M.insert me (PongClock heard pinged0 stats) m, ()))
                (ignore `handle` forever (void (receiveDataMessage conn) >> touch heard)) >> done
            t0 <- getCurrentTime
            p <- forkIO $ (ignore `handle` ping heard pinged0 (1 :: Int) t0) >> done
            readMVar gone
            mapM_ (\d -> atomicModifyIORef' deviceConns (\m ->
                      (M.update (\ks -> let ks' = M.delete key ks in
                                         if M.null ks' then Nothing else Just ks') d m, ()))) device
            atomicModifyIORef' pongClocks (\m -> (M.delete r m, ()))
            killThread r >> killThread p
          where
            touch heard = getCurrentTime >>= writeIORef heard
            ping heard pinged0 i pinged = do
                threadDelay (3 * 1000 * 1000)
                now <- getCurrentTime
                quiet <- diffUTCTime now <$> readIORef heard
                active <- (< activeFor) . diffUTCTime now <$> readIORef lastSent
                let limit = if active then pongTimeout else idlePongTimeout
                if quiet > limit then return ()
                else if active || diffUTCTime now pinged >= idlePingEvery then do
                    -- (a ping still unanswered keeps its own time: the
                    -- round trip is the oldest one's, not a later ping's)
                    atomicModifyIORef' pinged0 (\m -> (Just (fromMaybe now m), ()))
                    sendPing conn (T.pack $ show i)
                    ping heard pinged0 (i + 1) now
                else ping heard pinged0 i pinged

        ignore :: SomeException -> IO ()
        ignore e = case fromException e of
            Just (async :: AsyncException) -> throwIO async
            Nothing                        -> return ()

        syncHandler :: Application
        syncHandler req sendResponse = case (W.requestMethod req, W.pathInfo req) of
            ("POST", ["sync", syncKey]) -> do
                body <- W.lazyRequestBody req
                case decode body of
                    Nothing -> error $ "jsaddle sync message decode failed : " <> show body
                    Just result ->
                        M.lookup syncKey <$> readIORef syncHandlers >>= \case
                            Nothing -> error "jsaddle missing sync message handler"
                            Just handler -> do
                                mstats <- M.lookup syncKey <$> readIORef pageStats
                                -- The page is blocked from sending this until
                                -- it hears back: leksah's share of that wait.
                                t0 <- getCurrentTime
                                mapM_ (`noteResult` result) mstats
                                nextBatch <- handler result
                                t1 <- getCurrentTime
                                let next = encode nextBatch
                                mapM_ (\st -> do
                                    countIn (psSync st) (LBS.length next)
                                    site <- noteSyncCall st result
                                    addTiming (psSyncT st) site (ms t0 t1)
                                    noteWaits st nextBatch) mstats
                                sendResponse $ W.responseLBS H.status200 [("Content-Type", "application/json")] next
            -- Terminal input posted straight from a page ("IDE.Web.InputSink").
            ("POST", ["leksah-input", tok]) -> do
                body <- W.lazyRequestBody req
                ok <- deliverInput tok (T.decodeUtf8With TE.lenientDecode (LBS.toStrict body))
                sendResponse $ W.responseLBS (if ok then H.status204 else H.status404)
                    [("Cache-Control", "no-store")] ""
            (method, _) -> catch404 otherApp req sendResponse
              where catch404 = W.modifyResponse $ \resp ->
                      case (method, W.responseStatus resp) of
                        ("GET", Status 404 _) -> indexResponse
                        _ -> resp
    return $ websocketsOr opts wsApp syncHandler

indexResponse :: Response
indexResponse = W.responseLBS H.status200 [("Content-Type", "text/html; charset=utf-8")] indexHtml

-- | jsaddle's index page, plus a viewport: without one a phone lays the page
-- out 980 px wide and shrinks it, so leksah's narrow mode never comes on.
-- (Desktop browsers ignore it.)
indexHtml :: ByteString
indexHtml = LBS.intercalate "\n"
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head>"
    , "<meta charset=\"utf-8\">"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1, maximum-scale=1, user-scalable=no\">"
    , "<title>JSaddle</title>"
    , "</head>"
    , "<body>"
    , "</body>"
    , "<script src=\"/jsaddle.js\"></script>"
    , "</html>"
    ]

textOf :: DataMessage -> Maybe ByteString
textOf = \case
    Text t _ -> Just t
    _        -> Nothing

-- | jsaddle-warp's batch sender: at most one batch in flight and one waiting
-- (a newer one replaces it); the sender stops with the connection.
withBatchSender :: (Batch -> IO ()) -> ((Batch -> IO ()) -> IO a) -> IO a
withBatchSender send action = do
    pending <- newEmptyTMVarIO
    let publish batch = atomically $ do
            void $ tryTakeTMVar pending
            putTMVar pending batch
        sender = forever $ atomically (takeTMVar pending) >>= send
    bracket (forkIO (sender `catch` \(_ :: SomeException) -> return ())) killThread $ \_ ->
        action publish

-- | How long a connection may go without answering a ping (or sending
-- anything) before it counts as gone.
pongTimeout :: Fractional a => a
pongTimeout = 20

-- | How long after leksah last sent a page anything its connection counts
-- as active (pinged every 3s, 'pongTimeout'), rather than idle.
activeFor :: NominalDiffTime
activeFor = 10

-- | An idle connection's ping interval, and how long it may go unheard:
-- three pings missed, as 'pongTimeout' allows an active one about six.
idlePingEvery, idlePongTimeout :: NominalDiffTime
idlePingEvery = 12
idlePongTimeout = 40

-- | Each watched connection's reader thread, with when it last heard from
-- the browser.  A pong is handled inside 'receiveDataMessage' on that
-- thread, and websockets' 'connectionOnPong' has no connection argument, so
-- the thread is how 'notePong' finds the right clock.
{-# NOINLINE pongClocks #-}
pongClocks :: IORef (M.Map ThreadId PongClock)
pongClocks = unsafePerformIO (newIORef M.empty)

notePong :: IO ()
notePong = do
    me <- myThreadId
    mc <- M.lookup me <$> readIORef pongClocks
    case mc of
        Nothing -> return ()
        Just (PongClock c pinged st) -> do
            now <- getCurrentTime
            writeIORef c now
            atomicModifyIORef' pinged (\t -> (Nothing, t)) >>= mapM_ (\t ->
                atomicModifyIORef' (psPing st) (\xs -> (take pingSamples (ms t now : xs), ())))

-- | The open page connections of each phone paired with a code (by its id,
-- from the remote gate's header), each as the action that ends it.
{-# NOINLINE deviceConns #-}
deviceConns :: IORef (M.Map T.Text (M.Map Int (IO ())))
deviceConns = unsafePerformIO (newIORef M.empty)

{-# NOINLINE deviceConnsNext #-}
deviceConnsNext :: IORef Int
deviceConnsNext = unsafePerformIO (newIORef 0)

-- | A phone has been turned away (@leksah-cmd remote revoke@): end its open
-- connections now, as if it had gone (its window is retired the usual way).
-- New requests from it are refused by the gate already.  How many there were.
dropDeviceConnections :: T.Text -> IO Int
dropDeviceConnections d = do
    ends <- atomicModifyIORef' deviceConns (\m -> (M.delete d m, maybe [] M.elems (M.lookup d m)))
    sequence_ ends
    return (length ends)

-- | How many ping round trips a connection keeps (the latest).
pingSamples :: Int
pingSamples = 200

-- | A watched connection's clocks: when it was last heard, when its
-- outstanding ping went, and its stats (for the ping's round trip).
data PongClock = PongClock (IORef UTCTime) (IORef (Maybe UTCTime)) PageStats
-- | What a page's build cost on the wire: how long it took, what went to the
-- browser (jsaddle batches) and what came back (results; each one is a round
-- trip the build may have waited on).  Logged once the build returns, so a
-- slow start on a phone can be put down to bytes or to round trips.
--
-- Also, by call site, what the page was asked for an answer: a batch that
-- needs one (a value read back, a sync) is a round trip, and on a phone each
-- costs a Wi-Fi latency, under the frame lock every window shares.  The site
-- is the batch's last few names (scripts, strings, properties) before the
-- question, which is usually enough to find the code.
data PageStats = PageStats
    { psStart   :: IORef UTCTime        -- ^ since the connection, then since the build
    , psSent    :: IORef (Int, Int64)   -- ^ batches, bytes
    , psReplies :: IORef (Int, Int64)   -- ^ results, bytes
    , psSync    :: IORef (Int, Int64)   -- ^ blocking sync requests (XHR), reply bytes
    , psWaits   :: IORef (M.Map T.Text Int)  -- ^ batches that wait for an answer, by site
    , psSyncCbs :: IORef (M.Map Int T.Text)  -- ^ each sync callback made, and where
    , psSyncBy  :: IORef (M.Map T.Text Int)  -- ^ blocking sync requests, by their callback's site
    , psBytesBy :: IORef (M.Map T.Text (Int, Int64))  -- ^ commands sent, by what they name: count, bytes
    , psLabel   :: IORef T.Text         -- ^ which window ('notePageBuilt')
    , psAsked   :: IORef (M.Map Int (UTCTime, T.Text))  -- ^ batches awaiting an answer: sent, site
    , psWaitT   :: IORef (M.Map T.Text Timing)  -- ^ answered round trips, by site
    , psSyncT   :: IORef (M.Map T.Text Timing)  -- ^ blocking sync requests, leksah's time, by site
    , psPing    :: IORef [Double]       -- ^ ping round trips (ms), latest first
    , psBatches :: IORef (M.Map Int T.Text)  -- ^ what each recent batch did, by number
    }

-- | Times: how many, total and slowest (ms).
data Timing = Timing !Int !Double !Double

addTiming :: IORef (M.Map T.Text Timing) -> T.Text -> Double -> IO ()
addTiming r site d = atomicModifyIORef' r $ \m ->
    (capInsert "(other sites)" (\(Timing a b c) (Timing x y z) -> Timing (a + x) (b + y) (max c z))
               site (Timing 1 d d) m, ())

ms :: UTCTime -> UTCTime -> Double
ms a b = 1000 * realToFrac (diffUTCTime b a)

-- | The stats of each page still connected, by jsaddle context, so the
-- page's second socket (its results) can count into them.
{-# NOINLINE pageStats #-}
pageStats :: IORef (M.Map T.Text PageStats)
pageStats = unsafePerformIO (newIORef M.empty)

newPageStats :: IO PageStats
newPageStats = PageStats <$> (getCurrentTime >>= newIORef) <*> newIORef (0, 0) <*> newIORef (0, 0)
                         <*> newIORef (0, 0) <*> newIORef M.empty <*> newIORef M.empty
                         <*> newIORef M.empty <*> newIORef M.empty
                         <*> newIORef "page" <*> newIORef M.empty <*> newIORef M.empty
                         <*> newIORef M.empty <*> newIORef [] <*> newIORef M.empty

-- | If this batch asks the page a question, count it under its call site.
--
-- Also records each SYNC callback the batch makes, with the names around it
-- (the event it is added for usually follows it): a page calling one is a
-- blocking request, counted by that site ('noteSyncCall').
--
-- Only for the first 'detailWindow' after the build (and before it): this
-- re-encodes every batch, and its maps are keyed by what was sent, so on a
-- page left connected for hours it cost a second encode per batch and
-- memory without end.  The maps are capped too ('capInsert'), for a busy
-- first few minutes.
--
-- A batch that asks is also remembered by its number, with its site (past
-- the detail window, unnamed), so its answer can be timed ('noteResult').
noteWaits :: PageStats -> Batch -> IO ()
noteWaits st b@(Batch cmds _ n) = do
  now <- getCurrentTime
  start <- readIORef (psStart st)
  site <- if diffUTCTime now start < detailWindow then noteWaitsDetail st b else return Nothing
  when (any isRight cmds) $
    atomicModifyIORef' (psAsked st) (\m ->
      -- (answers that never came, from a page that went: dropped wholesale)
      (M.insert n (now, fromMaybe "(site not recorded: after the first 10 minutes)" site)
                (if M.size m > 1000 then M.empty else m), ()))

-- | An answer from the page: if it is to a batch that asked, time the round
-- trip under that batch's site.
noteResult :: PageStats -> Results -> IO ()
noteResult st = \case
    BatchResults n _       -> answered n
    Callback n _ _ _ _ _   -> answered n
    _                      -> return ()
  where
    answered n = do
      now <- getCurrentTime
      atomicModifyIORef' (psAsked st) (\m -> (M.delete n m, M.lookup n m)) >>= mapM_ (\(t, site) ->
        addTiming (psWaitT st) site (ms t now))

-- | How long after the build the per-site and per-name detail is kept.
detailWindow :: NominalDiffTime
detailWindow = 600

-- | Insert into a stats map of at most 'statKeys' keys: a new key past
-- that is counted under @other@ instead.
capInsert :: Ord k => k -> (v -> v -> v) -> k -> v -> M.Map k v -> M.Map k v
capInsert other f k v m
  | M.member k m || M.size m < statKeys = M.insertWith f k v m
  | otherwise                           = M.insertWith f other v m

statKeys :: Int
statKeys = 300

noteWaitsDetail :: PageStats -> Batch -> IO (Maybe T.Text)
noteWaitsDetail st b@(Batch _ _ batchNo) = case A.toJSON b of
    A.Array top | (A.Array cmds : _) <- toList top -> do
        let cmdl = toList cmds
            (before, asks) = break isAsk cmdl
            allNames = concatMap names cmdl
            -- What the batch did, to name a blocking request that answers
            -- it ('noteSyncCall'): its first and last few names, and whether
            -- it opens a sync block (the page answers by blocking request
            -- until the block ends).
            label = (if any isSyncStart cmdl then "[sync block] " else "")
                <> T.intercalate " > " (take 2 allNames)
                <> (if length allNames > 4 then " … " else " > ")
                <> T.intercalate " > " (drop (max 2 (length allNames - 2)) allNames)
        atomicModifyIORef' (psBatches st) (\m ->
            (M.insert batchNo label (if M.size m > 4000 then M.empty else m), ()))
        prev <- M.lookup (batchNo - 1) <$> readIORef (psBatches st)
        msite <- case asks of
            [] -> return Nothing
            (q : _) -> do
                let here = reverse (take 3 (reverse (concatMap names before)))
                    -- A question first in its batch has nothing before it
                    -- to name it: name the batch before instead.
                    site = (if null here then "(after: " <> maybe "?" id prev <> ")"
                                         else T.intercalate " > " here)
                           <> " ? " <> askTag q
                atomicModifyIORef' (psWaits st) (\m -> (capInsert "(other sites)" (+) site 1 m, ()))
                return (Just site)
        let made = [ (n, T.intercalate " > " (reverse (take 3 (reverse (concatMap names pre))))
                         <> " [cb] " <> T.intercalate " > " (take 3 (concatMap names post)))
                   | (i, c) <- zip [0 :: Int ..] cmdl, Just n <- [syncCb c]
                   , let (pre, rest) = splitAt i cmdl, let post = drop 1 rest ]
        -- (a sync callback past the first few thousand goes unlabelled)
        mapM_ (\(n, site) -> atomicModifyIORef' (psSyncCbs st) (\m ->
                 (if M.size m < 4000 then M.insert n site m else m, ()))) made
        -- What the bytes are: each command by the name it carries (a
        -- string, a script, a property), or by its kind.
        let tally = M.fromListWith (\(a, b) (c, d) -> (a + c, b + d))
              [ (key, (1, n))
              | c <- cmdl
              , let n = LBS.length (A.encode c)
              , key <- ("all " <> cmdTag c) : take 1 (names c) ]
        atomicModifyIORef' (psBytesBy st) (\m ->
            ( M.foldrWithKey (capInsert "(other names)" (\(a, b') (c, d) -> (a + c, b' + d))) m tally
            , () ))
        return msite
    _ -> return Nothing
  where
    syncCb (A.Object o) | Just (A.Object d) <- KM.lookup "Left" o
                        , Just (A.String "NewSyncCallback") <- KM.lookup "tag" d
                        , Just (A.Number n) <- KM.lookup "contents" d = Just (round n :: Int)
    syncCb _ = Nothing
    cmdTag (A.Object o) | Just (A.Object d) <- KM.lookup "Left" o
                        , Just (A.String t) <- KM.lookup "tag" d = "<" <> t <> ">"
                        | Just (A.Object d) <- KM.lookup "Right" o
                        , Just (A.String t) <- KM.lookup "tag" d = "<?" <> t <> ">"
    cmdTag _ = "<?>"
    isAsk (A.Object o) = KM.member "Right" o
    isAsk _ = False
    isSyncStart (A.Object o) | Just (A.Object d) <- KM.lookup "Left" o
                             , Just (A.String "StartSyncBlock") <- KM.lookup "tag" d = True
    isSyncStart _ = False
    askTag (A.Object o) | Just (A.Object d) <- KM.lookup "Right" o
                        , Just (A.String t) <- KM.lookup "tag" d = t
    askTag _ = "?"
    names (A.Object o) | Just (A.Object d) <- KM.lookup "Left" o
                       , Just (A.String tag) <- KM.lookup "tag" d
                       , Just (A.Array c) <- KM.lookup "contents" d =
        case (tag, toList c) of
            ("EvaluateScript", A.String t : _)      -> [short 50 t]
            ("StringToValue", A.String t : _)       -> [short 30 t]
            ("GetPropertyByName", _ : A.String t : _) -> ["." <> t]
            ("SetPropertyByName", _ : A.String t : _) -> ["." <> t <> "="]
            _ -> []
    names _ = []
    short n t = let t' = T.map (\ch -> if ch == '\n' then ' ' else ch) (T.strip t)
                in if T.length t' > n then T.take n t' <> "…" else t'

-- | A blocking sync request: count it under the site of the callback the
-- page called (or its kind, if it is not a callback).
noteSyncCall :: PageStats -> Results -> IO T.Text
noteSyncCall st r = do
    site <- case A.toJSON r of
        A.Object o | Just (A.String "Callback") <- KM.lookup "tag" o
                   , Just (A.Array c) <- KM.lookup "contents" o
                   , (_ : _ : A.Number n : _) <- toList c ->
            maybe ("callback " <> T.pack (show (round n :: Int)) <> " (made before this page's stats)") id
              . M.lookup (round n) <$> readIORef (psSyncCbs st)
        -- The page answering a batch it ran inside a sync block: name the
        -- batch it answers.
        A.Object o | Just (A.String "BatchResults") <- KM.lookup "tag" o
                   , Just (A.Array c) <- KM.lookup "contents" o
                   , (A.Number n : _) <- toList c ->
            maybe "BatchResults (for a batch not recorded)" ("BatchResults for: " <>)
              . M.lookup (round n) <$> readIORef (psBatches st)
        A.Object o | Just (A.String t) <- KM.lookup "tag" o -> return ("not a callback: " <> t)
        _ -> return "?"
    atomicModifyIORef' (psSyncBy st) (\m -> (capInsert "(other sites)" (+) site 1 m, ()))
    return site

countIn :: IORef (Int, Int64) -> Int64 -> IO ()
countIn r n = atomicModifyIORef' r (\(c, b) -> ((c + 1, b + n), ()))

-- | Called by the page's entry point once its window is built (its frame
-- loop running), with which window it is: logs what the build cost, and
-- starts counting afresh for the rest of the connection (logged when it
-- closes, or asked for live: 'pageStatsReport').
notePageBuilt :: T.Text -> JSM ()
notePageBuilt label = do
    ctx <- contextId <$> askJSM
    liftIO $ do
        mst <- M.lookup (T.pack (show ctx)) <$> readIORef pageStats
        mapM_ (\st -> do
                  writeIORef (psLabel st) label
                  logPageStats "built" st
                  getCurrentTime >>= writeIORef (psStart st)
                  mapM_ (\r -> writeIORef r (0, 0)) [psSent st, psReplies st, psSync st]
                  writeIORef (psWaits st) M.empty
                  writeIORef (psSyncBy st) M.empty
                  writeIORef (psBytesBy st) M.empty
                  writeIORef (psWaitT st) M.empty
                  writeIORef (psSyncT st) M.empty)
              mst

logPageStats :: String -> PageStats -> IO ()
logPageStats what st = pageStatsLines what st >>= mapM_ (IO.hPutStrLn IO.stderr . ("LEK " <>))

-- | Every connected page's stats since its build, for @leksah-cmd remote
-- stats@: no need to reload a phone to see what its connection is costing.
pageStatsReport :: IO [String]
pageStatsReport = do
    sts <- M.elems <$> readIORef pageStats
    if null sts then return ["No pages connected over the websocket."]
    else concat <$> mapM (\st -> (<> [""]) <$> pageStatsLines "so far" st) sts

pageStatsLines :: String -> PageStats -> IO [String]
pageStatsLines what st = do
    now <- getCurrentTime
    label <- readIORef (psLabel st)
    (sc, sb) <- readIORef (psSent st)
    (rc, rb) <- readIORef (psReplies st)
    (yc, yb) <- readIORef (psSync st)
    waits <- readIORef (psWaits st)
    waitT <- readIORef (psWaitT st)
    start <- readIORef (psStart st)
    pings <- readIORef (psPing st)
    let el = round (1000 * realToFrac (diffUTCTime now start) :: Double) :: Int
        timed m site = case M.lookup site m of
            Just (Timing n tot mx) -> " — " <> show (round tot :: Int) <> " ms in all"
                <> (if n > 1 then ", slowest " <> show (round mx :: Int) <> " ms" else "")
            Nothing -> ""
        -- Sites with a count (the detail window), and any timed ones past it.
        waitSites = M.unionWith max waits (M.map (\(Timing n _ _) -> n) waitT)
        totalWait = sum [ t | Timing _ t _ <- M.elems waitT ]
    bytesBy <- readIORef (psBytesBy st)
    syncBy <- readIORef (psSyncBy st)
    syncT <- readIORef (psSyncT st)
    let totalSync = sum [ t | Timing _ t _ <- M.elems syncT ]
    return $
        [ T.unpack label <> ", page over the websocket, " <> what <> ": " <> show el <> " ms, "
          <> show sc <> " batches (" <> show (sb `div` 1024) <> " KB) sent, "
          <> show rc <> " results (" <> show (rb `div` 1024) <> " KB) back, "
          <> show yc <> " blocking sync requests (" <> show (yb `div` 1024) <> " KB)"
        , "  round trips waited on: " <> show (round totalWait :: Int) <> " ms in all; "
          <> "blocking requests, leksah's part: " <> show (round totalSync :: Int) <> " ms in all"
        ] <>
        [ "  ping round trip: " <> show (length pings) <> " pings, median "
          <> show (round (pct 50) :: Int) <> " ms, 90% under " <> show (round (pct 90) :: Int)
          <> " ms, slowest " <> show (round (maximum pings) :: Int) <> " ms"
        | not (null pings)
        , let sorted = sort pings
              pct p = sorted !! min (length sorted - 1) (length sorted * p `div` 100) ] <>
        [ "  waited " <> show n <> "x at " <> T.unpack site <> timed waitT site
        | (site, n) <- take 25 (sortOn (Down . snd) (M.toList waitSites)) ] <>
        [ "  sent " <> show (b `div` 1024) <> " KB in " <> show c <> " commands naming " <> T.unpack nm
        | (nm, (c, b)) <- take 120 (sortOn (Down . fst . snd) (M.toList bytesBy)) ] <>
        [ "  sync " <> show n <> "x from " <> T.unpack site <> timed syncT site
        | (site, n) <- take 25 (sortOn (Down . snd) (M.toList syncBy)) ]
#endif
