{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE FlexibleContexts #-}
-- SPDX-License-Identifier: Apache-2.0

-- | Attaching the reflex network with a GUARDED frame loop.
--
-- reflex-dom's own @processAsyncEvents@ is
--
-- > void $ forkIO $ forever $ do { ers <- readChan events; …; fire … }
--
-- with no exception handler anywhere.  Every @performEvent@ action, every
-- widget built inside a @dyn@, and every trigger callback runs inside that
-- @fire@ — so ONE exception escaping ONE handler kills the thread, async
-- event processing stops forever, and the window is frozen: the process,
-- the jsaddle transport and the command socket all still answer, which is
-- why @leksah-cmd ping@ saying @ok@ proves nothing.  Two freezes have been
-- traced to exactly this (a @listDirectory@ on a path that was a file; a
-- @createProcess@ on a missing binary).
--
-- This module reimplements @mainWidgetWithCss@ over the same exported
-- pieces, differing only in that the loop body is wrapped: an exception
-- ABANDONS ONE FRAME and is reported, instead of ending the window.
--
-- The trade-off is deliberate.  Abandoning a frame mid-flight leaves that
-- frame's propagation incomplete, so a caught exception is not "handled" —
-- it is downgraded from fatal to survivable, and reported loudly precisely
-- because the surviving state may be inconsistent.  Widget code should
-- still keep frame-thread IO total (see @filesAndDirs@, or
-- @IDE.Ws.Types.defaultEffects@, for the house style); this is the net
-- under that discipline, not a substitute for it.
--
-- Exit requests and asynchronous exceptions are re-thrown untouched:
-- leksah restarts itself by throwing 'ExitCode' (rebuild-self, handoff),
-- and swallowing that would wedge the restart path.
--
-- It also SERIALIZES the windows against each other — see 'frameLock'.
module IDE.Web.Attach
  ( mainWidgetWithCssGuarded
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception
       (SomeException, SomeAsyncException, displayException, fromException,
        throwIO, try)
import Control.Monad (forM, forM_)
import Control.Monad.Fix (MonadFix)
import Control.Monad.IO.Class (MonadIO(..))
import Control.Monad.Reader (runReaderT)
import Control.Monad.Ref (MonadRef(..))
import Unsafe.Coerce (unsafeCoerce)

import Data.ByteString (ByteString)
import Data.Dependent.Sum (DSum(..))
import Data.Functor.Identity (Identity(..))
import Data.IORef (IORef, newIORef, readIORef)
import Data.Maybe (catMaybes)
import qualified Data.Text as T (Text, unpack)
import Data.Text.Encoding (decodeUtf8)

import System.Exit (ExitCode)
import System.IO.Unsafe (unsafePerformIO)

import GHCJS.DOM (currentDocumentUnchecked)
import GHCJS.DOM.Document (createDocumentFragment, getBodyUnchecked)
import GHCJS.DOM.Node (getOwnerDocumentUnchecked, toNode)
import GHCJS.DOM.Types (JSM)
import qualified GHCJS.DOM.Types as DOM

import Reflex.Dom.Core
       (Widget, JSContextSingleton, HydrationDomBuilderEnv(..),
        FireCommand(..), EventTriggerRef(..), TriggerInvocation(..),
        EventChannel, DomTimeline, DomHost, attachImmediateWidget,
        never, replaceElementContents, runDomHost,
        runHydrationDomBuilderT, runPostBuildT, runWithJSContextSingleton,
        withJSContextSingleton, HydrationDomBuilderT(..),
        PerformEvent(..), performEventAsync, ffor)
import Reflex.Host.Class (MonadReflexCreateTrigger, newEventWithTriggerRef)
import Reflex.Requester.Base (RequesterT, runRequesterT, traverseRequesterData)
import Reflex.TriggerEvent.Base (TriggerEventT, runTriggerEventT)
import GHCJS.DOM.Types (MonadJSM, askJSM, runJSM)
import qualified Language.Javascript.JSaddle as JS (eval)
import Language.Javascript.JSaddle (call, toJSVal)
#if !defined(ghcjs_HOST_OS)
import Language.Javascript.JSaddle (valToText, JSException(..))
import Language.Javascript.JSaddle.Types (JSContextRef(..))
import System.Timeout (timeout)
#endif

import IDE.Web.WindowScope
       (WindowScope, markFrameLoopDone, onScopeClose, scopeIsClosed,
        withCurrentScope, registerContextThread)

-- | Serializes everything that touches the Spider timeline, process-wide.
--
-- Every leksah window runs its OWN reflex network, but they all share ONE
-- Spider timeline (@SpiderTimeline Global@ — a top-level
-- @unsafePerformIO@ environment in "Reflex.Spider.Internal": one height
-- bag, one delayed-merge queue, one propagation depth).  Spider guards
-- event propagation with that timeline's own mutex, but NOT frame
-- construction: @runFrame@ — which is what @runHostFrame@, @hold@,
-- @holdDyn@, @buildDynamic@, @subscribeEvent@ and @sample@ all go through,
-- i.e. the whole of building a widget tree — carries reflex's own
--
-- > runFrame :: … --TODO: This function also needs to hold the mutex
--
-- So two windows BUILDING at once, or one building while another
-- propagates, interleave writes to that shared state and corrupt it.  The
-- damage surfaces as a Spider internal error on whichever window loses the
-- race — @merge: accumRef not yet initialized@, @heightBagRemove: Height N
-- not present in bag@, @causality loop detected@ — or, when the queue is
-- merely left inconsistent, as no error at all: that window's build never
-- returns, so its frame loop is never even forked and it hangs with a blank
-- or stale DOM while every other window runs on.
--
-- This bites exactly when several windows attach together, which is what a
-- multi-window session restore does (a window opened later, by hand, builds
-- while the others are idle and usually gets away with it).
--
-- Holding this around each build and each frame batch makes the timeline
-- single-threaded again.  It is the OUTER lock: reflex's own mutex is taken
-- inside propagation, never around a build, so there is no lock-order
-- inversion between the two.
--
-- The cost is that a frame-thread handler which blocks now stalls EVERY
-- window rather than its own, so the "keep frame-thread IO total and
-- non-blocking" rule above (and in
-- @docs\/development\/debugging-web-ui-freezes.md@) matters more, not less.
-- Frames are short and reflex already serialized propagation this way, so
-- the added contention is between builds and frames only.
{-# NOINLINE frameLock #-}
frameLock :: MVar ()
frameLock = unsafePerformIO (newMVar ())

withFrameLock :: IO a -> IO a
withFrameLock act = withMVar frameLock (const act)

-- | 'Reflex.Dom.Core.mainWidgetWithCss' with a frame loop that survives an
-- exception.  The callback is handed a human-readable description of any
-- exception that aborted a frame; it runs OFF the frame thread and must
-- itself be total.
--
-- The 'WindowScope' is this window's lifetime ("IDE.Web.WindowScope"): it is
-- the current scope during the build and during every frame, so whatever the
-- network subscribes to is undone when the window closes — and closing it
-- ends the frame loop, between frames.
--
-- @remote@ is a page in a browser elsewhere (a phone), reached over the
-- network: see 'runHydrationDomBuilderTQueued' for how it is drawn.
mainWidgetWithCssGuarded
  :: WindowScope           -- ^ this window's lifetime
  -> Bool                  -- ^ a remote page (a phone)
  -> (String -> IO ())     -- ^ report an aborted frame (must not throw)
  -> ByteString            -- ^ CSS for the @\<head\>@
  -> (forall x. Widget x ())
  -> JSM ()
mainWidgetWithCssGuarded scope remote onAbort css w = withJSContextSingleton $ \jsSing -> do
  doc <- currentDocumentUnchecked
  -- The first build replaces the page's whole <head> with leksah's own
  -- stylesheet.  A later one on the same page (a phone reconnecting: its
  -- page, and every script leksah ran in it, lives on) replaces just that
  -- stylesheet's text, keeping the <style>s those scripts added since (the
  -- terminal key bar's, Monaco's token colours, the hover tips').
  setCss <- JS.eval ("(function(css){"
    <> "var s = document.getElementById('leksah-app-css');"
    <> "if (s) { s.textContent = css; return; }"
    <> "document.head.innerHTML = '';"
    <> "s = document.createElement('style'); s.id = 'leksah-app-css'; s.textContent = css;"
    <> "document.head.appendChild(s); })" :: T.Text)
  cssVal <- toJSVal (decodeUtf8 css)
  _ <- call setCss setCss [cssVal]
  body <- getBodyUnchecked doc
  attachGuarded scope remote onAbort body jsSing w

-- | 'Reflex.Dom.Core.attachWidget'' with 'guardedAsyncEvents' in place of
-- reflex-dom's unguarded @processAsyncEvents@.  The body below mirrors
-- @attachWidget'@; keep it in step when the reflex-dom pin moves.
--
-- The BUILD is guarded too, and separately.  It is not a frame that can be
-- abandoned: 'attachImmediateWidget' constructs the entire widget tree and
-- fires its post-build frame, and 'guardedAsyncEvents' is forked only once
-- it returns — so an exception here means this window has no network and
-- never will.  Unguarded, that exception escaped to the RTS, which printed
-- a bare @Uncaught exception@ (in ghci mode, at the @\<interactive\>@
-- prompt) with no window number and no Log-pane note, while the window sat
-- there blank and the rest of leksah carried on.  Here it is reported like
-- an aborted frame, and this window alone is given up on.
attachGuarded
  :: DOM.IsElement e
  => WindowScope -> Bool -> (String -> IO ()) -> e -> JSContextSingleton x -> Widget x ()
  -> JSM ()
attachGuarded scope remote onAbort rootElement jsSing w = do
  -- Before anything is built: make requestAnimationFrame robust to a page
  -- WebKit considers hidden (see 'rafFallbackJs').
  _ <- JS.eval rafFallbackJs
  doc <- getOwnerDocumentUnchecked rootElement
  df <- createDocumentFragment doc
  -- A remote page's DOM updates go through a queue of its own, drawn in
  -- order by one thread for the window's lifetime.
  --
  -- That thread ends only when the scope closes (the close kills it, which
  -- also frees it from a reply a gone page will never send).  Anything else
  -- that reaches it, an ExitCode or an asynchronous exception included, is
  -- reported and the queue drained on: a thread that died here would leave
  -- the window drawing nothing, with no word of why.  (An ExitCode on a
  -- forked thread never exited leksah anyway; leksah exits by
  -- 'exitImmediately'.)
  render <- if not remote then return Nothing else do
    q <- liftIO newChan
    ctx <- askJSM
    let drain = do
          act <- readChan q
          r <- try (runJSM act ctx)
          case r of
            Right () -> drain
            Left e -> do
              closed <- scopeIsClosed scope
              if closed then return () else do
                reportSafely onAbort $
                  (if isPassThrough e
                     then "DOM UPDATE INTERRUPTED (remote page; ignored, later updates still drawn): "
                     else "DOM UPDATE FAILED (remote page; later updates still drawn): ")
                  <> displayException e
                drain
    worker <- liftIO $ forkIO drain
    liftIO $ onScopeClose scope (killThread worker)
    return (Just q)
  -- Under 'frameLock': this call builds the whole widget tree AND fires its
  -- post-build frame, all on the shared Spider timeline.
  built <- liftIO . try . withFrameLock . withCurrentScope scope . attachImmediateWidget $ \hydrationMode events -> do
    (postBuild, postBuildTriggerRef) <- newEventWithTriggerRef
    unreadyChildren <- liftIO $ newIORef 0
    delayed <- liftIO $ newIORef $ pure ()
    let builderEnv = HydrationDomBuilderEnv
          { _hydrationDomBuilderEnv_document = DOM.toDocument doc
          , _hydrationDomBuilderEnv_parent = Left $ toNode df
          , _hydrationDomBuilderEnv_unreadyChildren = unreadyChildren
          , _hydrationDomBuilderEnv_commitAction = return ()
          , _hydrationDomBuilderEnv_switchover = never
          , _hydrationDomBuilderEnv_delayed = delayed
          , _hydrationDomBuilderEnv_hydrationMode = hydrationMode
          }
    a <- runWithJSContextSingleton
           (runPostBuildT (case render of
                             Nothing -> runHydrationDomBuilderT w builderEnv events
                             Just q  -> runHydrationDomBuilderTQueued q w builderEnv events)
                          postBuild)
           jsSing
    return ((a, events), postBuildTriggerRef)
  case built of
    Left e
      | isPassThrough e -> liftIO (throwIO e)
      -- NB. no string gap: this module is compiled with CPP, which eats them.
      | otherwise       -> liftIO . reportSafely onAbort $
          "WINDOW BUILD FAILED (the reflex network never built; this window"
          <> " stays blank until leksah restarts): " <> displayException e
    Right ((_, events), fc) -> do
      replaceElementContents rootElement df
#if !defined(ghcjs_HOST_OS)
      jsCtx <- askJSM
      let describe e = case fromException e of
            -- A JavaScript exception: say what it was (message and stack),
            -- asked of the page after the frame lock is released, and only
            -- for a moment, in case the page is what is broken.
            Just (JSException v) -> do
              r <- timeout 2000000 . (`runJSM` jsCtx) $ do
                f <- JS.eval ("(function(e){ try { return (e && e.message !== undefined)"
                              <> " ? String(e.message) + ' | ' + String(e.stack || '')"
                              <> " : JSON.stringify(e); } catch (x) { return String(e); } })" :: T.Text)
                valToText =<< call f f [v]
              return $ "JSException: " <> maybe "(the page did not say what)" T.unpack r
            Nothing -> return (displayException e)
#else
      let describe = return . displayException
#endif
      t <- liftIO $ guardedAsyncEvents scope onAbort describe events fc
#if !defined(ghcjs_HOST_OS)
      ctx <- contextId <$> askJSM
      liftIO $ registerContextThread ctx t
#else
      pure (const () t)
#endif

-- | 'runHydrationDomBuilderT' for a REMOTE page: the same builder, with the
-- DOM updates drawn by a queue instead of in animation frames.
--
-- reflex-dom applies every DOM change after the first build (a 'dyn'
-- swap, an attribute, a list insert) from a @requestAnimationFrame@
-- callback, inside jsaddle's @synchronously@, so a frame's changes land
-- together.  In the native windows a synchronous call costs nothing.  In a
-- browser elsewhere each such callback is a blocking XMLHttpRequest round
-- trip, two at least, with the page frozen meanwhile: a phone took over a
-- hundred of them to start, at a Wi-Fi latency each.
--
-- Here each change is put on the window's queue, and its thread draws it
-- (in order, as the frames had) with ordinary asynchronous jsaddle calls:
-- pipelined over the websocket, waiting only where a value has to be read
-- back.  What is lost is a frame's changes landing in one paint, which a
-- phone on Wi-Fi never had anyway.
--
-- reflex-dom doesn't export the render hook's constructor ('DomRenderHookT',
-- a newtype over 'RequesterT'), hence the coercion: the same value, with
-- this function's runner in place of @runDomRenderHookT@'s.  Keep it in step
-- with @runDomRenderHookT@ when the reflex-dom pin moves.
runHydrationDomBuilderTQueued
  :: forall s t m a.
     ( MonadFix m, PerformEvent t m, MonadReflexCreateTrigger t m
     , MonadJSM (Performable m), MonadRef m, Ref m ~ IORef )
  => Chan (JSM ())
  -> HydrationDomBuilderT s t m a
  -> HydrationDomBuilderEnv t m
  -> Chan [DSum (EventTriggerRef t) TriggerInvocation]
  -> m a
runHydrationDomBuilderTQueued q (HydrationDomBuilderT a) env events =
  flip runTriggerEventT events $ do
    let hooked :: RequesterT t JSM Identity (TriggerEventT t m) a
        hooked = unsafeCoerce (runReaderT a env)
    rec (result, req) <- runRequesterT hooked rsp
        rsp <- performEventAsync $ ffor req $ \rm done ->
          liftIO . writeChan q $
            traverseRequesterData (fmap Identity) rm >>= liftIO . done
    return result

-- | reflex-dom applies EVERY DOM change (attribute updates, 'dyn' swaps, list
-- inserts) inside @requestAnimationFrame@ ('runInAnimationFrame' in
-- "Reflex.Dom.Builder.Immediate").  WebKit fires no animation frames for a
-- page it considers hidden — a window that starts fully covered by another,
-- and sometimes one that has since come to the front (WKWebView's
-- visibility can lag) — so such a window built its elements and then never
-- received a single update: no root class, no tabs, no title, a flipper that
-- never opened, while its Haskell side ran on normally.
--
-- So each callback is ALSO scheduled on a short timer, and runs from
-- whichever fires first (once).  A visible page keeps frame-aligned timing;
-- a hidden one still updates, a little later.  Installed once per page.
rafFallbackJs :: String
rafFallbackJs = concat
  [ "(function(){"
  , " if (window.__leksahRafFallback) return;"
  , " window.__leksahRafFallback = true;"
  , " var raf = window.requestAnimationFrame.bind(window),"
  , "     caf = window.cancelAnimationFrame.bind(window);"
  , " var next = 1, live = {};"
  , " window.requestAnimationFrame = function(cb){"
  , "  var id = next++, done = false, r, t;"
  , "  var run = function(ts){ if (done) return; done = true; delete live[id];"
  , "    caf(r); clearTimeout(t); cb(ts); };"
  , "  r = raf(run);"
  , "  t = setTimeout(function(){ run(performance.now()); }, 100);"
  , "  live[id] = function(){ done = true; caf(r); clearTimeout(t); };"
  , "  return id; };"
  , " window.cancelAnimationFrame = function(id){"
  , "  var c = live[id]; if (c) { delete live[id]; c(); } };"
  , "})()"
  ]

-- | The frame loop.  One batch of triggers per iteration, exactly as
-- reflex-dom does it, except that the batch runs under 'try' — a frame that
-- throws is abandoned and reported, and the NEXT batch is still processed —
-- and under 'frameLock', so it cannot interleave with another window's
-- frame or build.
--
-- It ends when the window's scope closes: checked after each wait, and the
-- close posts an empty batch so a loop blocked in 'readChan' wakes to see it.
-- Ending here (between frames) rather than by 'killThread' matters — the
-- Spider timeline is shared by every window, and an asynchronous exception
-- mid-propagation could leave it inconsistent for the windows that remain.
guardedAsyncEvents
  :: WindowScope -> (String -> IO ()) -> (SomeException -> IO String) -> EventChannel
  -> FireCommand DomTimeline DomHost -> IO ThreadId
guardedAsyncEvents scope onAbort describe events (FireCommand fire) = do
  onScopeClose scope (writeChan events [])
  forkIO loop
 where
 loop = do
  ers <- readChan events
  closed <- scopeIsClosed scope
  if closed then markFrameLoopDone scope else frame ers >> loop
 frame ers = do
  r <- withFrameLock . withCurrentScope scope . try $ runDomHost $ do
    mes <- liftIO $ forM ers $ \(EventTriggerRef er :=> TriggerInvocation a _) -> do
      me <- readIORef er
      return $ fmap (\e -> e :=> Identity a) me
    _ <- fire (catMaybes mes) $ return ()
    -- The per-trigger completion callbacks (blocking triggerEventWithCallback
    -- waiters); skipped when the frame above threw, since it never completed.
    liftIO $ forM_ ers $ \(_ :=> TriggerInvocation _ cb) -> cb
  case r of
    Right () -> return ()
    Left e
      -- Never swallow a restart/exit request or an async exception: leksah
      -- exits by throwing, and a killed thread must stay killed.
      | isPassThrough e -> throwIO e
      | otherwise -> do
          what <- either (\(_ :: SomeException) -> displayException e) id <$> try (describe e)
          reportSafely onAbort ("FRAME ABORTED (exception on the frame thread): " <> what)

-- | Report without ever throwing: the reporter runs on the very thread it
-- is reporting for, so a throwing reporter would put us right back where we
-- started.
reportSafely :: (String -> IO ()) -> String -> IO ()
reportSafely onAbort msg =
  either (\(_ :: SomeException) -> ()) id <$> try (onAbort msg)

-- | Exceptions that must never be caught here: leksah restarts and exits by
-- throwing 'ExitCode' (rebuild-self, handoff), and a killed thread must stay
-- killed.
isPassThrough :: SomeException -> Bool
isPassThrough e =
  case fromException e :: Maybe SomeAsyncException of
    Just _ -> True
    Nothing -> case fromException e :: Maybe ExitCode of
      Just _ -> True
      Nothing -> False
