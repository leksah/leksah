{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
-- | The DOM keydown handler: matches the resolved keybindings table
-- ('IDE.Web.Keybindings') against each keydown on the document and emits the
-- bound 'Command'.
--
-- On the NATIVE front ends only 'WhenAlways' bindings live here: the
-- terminal-gated chords (⌘D split, ⌘⌥arrows, …) are native menu key
-- equivalents, AppKit\/Gtk consumes them before the web view ever sees a
-- keydown, and the gating is the menu item's enabled state.  A BROWSER-HOSTED
-- front end (leksah-warp, the in-browser demo) has no native menu — its
-- menubar is HTML and, as 'IDE.Web.Widget.Menu' notes, cannot intercept key
-- equivalents at all — so every one of those chords was simply dead there.
-- They are bound here instead, with the same gate the menu item's enabled
-- state expresses, read at keydown time from 'getActiveTerminal' \/
-- 'getActiveConvertible'.  Scoping that to browser-hosted keeps the native
-- front ends single-dispatch: there the menu owns the chord, and a disabled
-- item must stay inert rather than fire through this path.
--
-- The lookup map lives in an 'IORef' the handler reads, kept current by a
-- keymap listener — a @keybindings.json@ reload applies to the next keystroke
-- with no reflex replumbing.
--
-- The PAGE decides which keys come here at all ('keymapJs'): it is told the
-- bound chords (key code + modifiers) and passes on only those.  This used to
-- be a blocking handler on every keydown and keyup, typing included, reading
-- the key code and each modifier from the page in turn — on a phone, about
-- six Wi-Fi round trips per key with the page frozen.  Now plain typing never
-- leaves the page; an ungated chord is prevented by the page itself and sent
-- on without blocking; only a gated chord (whose gate only Haskell can read)
-- still blocks, for one read.
module IDE.Web.Widget.Keymap where

import Control.Lens ((^.))
import Control.Monad (forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as A (encode)
import qualified Data.ByteString.Lazy.Char8 as LBS (unpack)

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Map (Map)
import qualified Data.Map as M (findWithDefault, fromListWith, fromList, lookup, toList)
import Data.Maybe (isJust)
import qualified Data.Set as S (Set, fromList, member)
import Data.Text (Text)
import qualified Data.Text as T (breakOn, drop, pack, unpack)
import Text.Read (readMaybe)

import Reflex (Event, ffilter, ffor, getPostBuild, leftmost, newTriggerEvent)
import Reflex.Dom.Core
       (DomBuilderSpace, Element, EventResult, Key(..), keyCodeLookup)

import Language.Javascript.JSaddle
       (asyncFunction, eval, function, js0, jsg, jss, liftJSM, valToText)

import IDE.Web.Chord (toReflexKeys)
import IDE.Web.Command (Command(..))
import IDE.Web.Events (KeymapEvents(..))
import IDE.Web.Keybindings
       (Binding(..), CommandSpec(..), Keymap, When(..),
        subscribeKeymap)
import IDE.Web.Frame (MonadWidget, performEvent_)
import IDE.Web.TerminalInput (getActiveTerminal, getActiveConvertible)
import IDE.Web.WindowScope (onCurrentScopeClose)

-- | The keydown lookup table for one front end: exact modifier set + trigger
-- key → the bound command and the gate it is live under.
keymapLookup :: Bool -> Keymap -> Map (S.Set Key, Key) (When, Command)
keymapLookup browserHosted km = M.fromList
    -- Later bindings win a chord (M.fromList keeps the last occurrence),
    -- so user rules override the defaults.
    [ (rk, (csWhen spec, cmd))
    | Binding ch args spec <- km
    , browserHosted || csWhen spec == WhenAlways
    , rk       <- toReflexKeys browserHosted ch
    , Just cmd <- [csMake spec args]
    ]

-- | Is a gated binding live right now?  The same question the native menu
-- item's enabled state answers, asked of the same two published refs.
gateOpen :: When -> IO Bool
gateOpen WhenAlways                = return True
gateOpen WhenTerminal              = isJust <$> getActiveTerminal
gateOpen WhenTerminalOrConvertible =
    (||) <$> (isJust <$> getActiveTerminal)
         <*> (isJust <$> getActiveConvertible)

keymapWidget
  :: forall t m . MonadWidget t m
  => Bool -- ^ browser-hosted (warp/web demo)?  Resolves the @mod@ alias
          --   (Ctrl is the primary there, with ⌘ accepted too — see
          --   'toReflexKeys') and decides whether the gated chords are bound
          --   here at all.
  -> Element EventResult (DomBuilderSpace m) t
  -> m (Event t KeymapEvents)
keymapWidget browserHosted _top = do
  mapRef <- liftIO $ newIORef mempty
  -- The current table now, then every reload — until this window goes
  -- (a phone gets a new window each time it comes back, so a listener left
  -- behind per window piled up).  A reload is also told to the page.
  (reloadE, fireReload) <- newTriggerEvent
  liftIO $ do
    (km0, unsubscribe) <- subscribeKeymap $ \km -> do
        writeIORef mapRef (keymapLookup browserHosted km)
        fireReload ()
    writeIORef mapRef (keymapLookup browserHosted km0)
    onCurrentScopeClose unsubscribe
  -- The flipper's commit modifier — whichever one stepped it.  Browser-hosted
  -- accepts ⌘\` as well as Ctrl+\`, so it must accept either release.
  let flipMods = if browserHosted then [Control, Command] else [Command]
  (cmdE, fireCmd) <- newTriggerEvent
  (upE, fireUp) <- newTriggerEvent
  let chordOf :: Text -> Maybe (S.Set Key, Key)
      chordOf t = case T.breakOn ":" t of
        (c, m) | Just code <- readMaybe (T.unpack c)
               , Just mask <- readMaybe (T.unpack (T.drop 1 m)) ->
            Just (maskMods (mask :: Int), keyCodeLookup code)
        _ -> Nothing
      lookupChord t = do
        km <- readIORef mapRef
        return (chordOf t >>= (`M.lookup` km))
  pb <- getPostBuild
  performEvent_ $ ffor (leftmost [pb, reloadE]) $ \_ -> do
    km <- liftIO (readIORef mapRef)
    liftJSM $ do
      _ <- eval keymapJs
      k <- jsg ("__leksahKeymap" :: Text)
      -- Ungated: the page has already prevented it; just run it.
      onAlways <- asyncFunction $ \_ _ args -> forM_ (take 1 args) $ \a -> do
        t <- valToText a
        liftIO $ lookupChord t >>= mapM_ (fireCmd . snd)
      -- Gated: is it ours right now?  Only then prevent it (a chord whose
      -- gate is shut is left to the host, as a disabled menu item would).
      onGated <- function $ \_ _ args -> case args of
        (ev : a : _) -> do
          t <- valToText a
          mb <- liftIO $ lookupChord t
          forM_ mb $ \(whn, cmd) -> do
            open <- liftIO (gateOpen whn)
            when open $ do
              void $ ev ^. js0 ("preventDefault" :: Text)
              liftIO (fireCmd cmd)
        _ -> return ()
      onUp <- asyncFunction $ \_ _ args -> forM_ (take 1 args) $ \a -> do
        t <- valToText a
        forM_ (readMaybe (T.unpack t)) $ liftIO . fireUp . keyCodeLookup
      let chords p = [ c | ((mods, key), (whn, _)) <- M.toList km, p whn
                         , code <- M.findWithDefault [] key codesOf
                         , let c = T.pack (show code) <> ":" <> T.pack (show (modsMask mods)) ]
          set = T.pack . LBS.unpack . A.encode
      void $ k ^. jss ("onAlways" :: Text) onAlways
      void $ k ^. jss ("onGated" :: Text) onGated
      void $ k ^. jss ("onUp" :: Text) onUp
      void . eval $ "window.__leksahKeymap.set(" <> set (chords (== WhenAlways)) <> ","
                 <> set (chords (/= WhenAlways)) <> ","
                 <> set [ T.pack (show c) | m <- flipMods, c <- M.findWithDefault [] m codesOf ]
                 <> ")"
  let flipdone = CommandFlipDone <$ ffilter (`elem` flipMods) upE
  return $ KeymapCommand <$> leftmost [cmdE, flipdone]

-- | Every key code (0–255) reflex-dom names each 'Key' by.
codesOf :: Map Key [Int]
codesOf = M.fromListWith (++) [ (keyCodeLookup c, [c]) | c <- [0 .. 255] ]

-- | The modifiers as the page writes them: Ctrl 1, Shift 2, Alt 4, Meta 8.
modsMask :: S.Set Key -> Int
modsMask ms = sum [ b | (m, b) <- [(Control, 1), (Shift, 2), (Alt, 4), (Command, 8)], m `S.member` ms ]

maskMods :: Int -> S.Set Key
maskMods n = S.fromList [ m | (m, b) <- [(Control, 1), (Shift, 2), (Alt, 4), (Command, 8)], n `div` b `mod` 2 == 1 ]

-- | The page's side ('keymapWidget'): document keydown\/keyup listeners (on
-- the bubbling phase, where the reflex listener was), installed once per
-- page — the page outlives a reconnect, and each new window replaces the
-- handlers and the chord sets.  @set(always, gated, up)@: chords
-- (@"keyCode:mask"@) and the flipper's release codes.
keymapJs :: Text
keymapJs = T.pack $ concat
  [ "(function(){"
  , " if (window.__leksahKeymap) return;"
  , " var K = window.__leksahKeymap = { always: {}, gated: {}, up: {},"
  , "   onAlways: null, onGated: null, onUp: null };"
  , " K.set = function(a, g, u){"
  , "   var m = function(xs){ var o = {}; xs.forEach(function(x){ o[x] = true; }); return o; };"
  , "   K.always = m(a); K.gated = m(g); K.up = m(u); };"
  , " function chord(e){"
  , "   return (e.keyCode || e.which || 0) + ':' +"
  , "     ((e.ctrlKey ? 1 : 0) | (e.shiftKey ? 2 : 0) | (e.altKey ? 4 : 0) | (e.metaKey ? 8 : 0)); }"
  , " document.addEventListener('keydown', function(e){"
  , "   var c = chord(e);"
  , "   if (K.always[c]) { e.preventDefault(); if (K.onAlways) K.onAlways(c); }"
  , "   else if (K.gated[c] && K.onGated) K.onGated(e, c);"
  , " });"
  , " document.addEventListener('keyup', function(e){"
  , "   var c = String(e.keyCode || e.which || 0);"
  , "   if (K.up[c] && K.onUp) K.onUp(c);"
  , " });"
  , "})()"
  ]
