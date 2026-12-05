{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
module IDE.Web.Widget.ContextMenu where


import Data.Bool (bool)
import Data.Text (Text)
import qualified Data.Text as T (pack)

import Language.Javascript.JSaddle (JSM, liftJSM)

import GHCJS.DOM (currentDocumentUnchecked)
import GHCJS.DOM.Types (EventTarget(..), HTMLElement(..), Node(..), uncheckedCastTo)
import GHCJS.DOM.Element (setAttribute)
import GHCJS.DOM.Node (contains)
import qualified GHCJS.DOM.Types as DOM (Element(..))
import qualified GHCJS.DOM.Event as Event (getTargetUnchecked)
import GHCJS.DOM.EventM
       (event, mouseClientXY, onSync, onAsync, preventDefault)
import qualified GHCJS.DOM.GlobalEventHandlers as DOM (click, contextMenu)
import GHCJS.DOM.GlobalEventHandlers (touchStart, mouseDown)

import Clay
       (shadowWithSpread, bsColor, boxShadow,
        padding, px, borderRadius, background,
        position, fixed, (?), Css, Color(..), nil, zIndex)

import IDE.Web.Theme (menuTopColor, dropShadowColor)

import Reflex
       (leftmost, ffor, Event, never, holdDyn, switchHold,
        fmapMaybe, attachWith, current)
import Reflex.Dom.Core
       (wrapDomEventMaybe, elAttr', wrapDomEvent, EventResult,
        getPostBuild, performEvent_,
        Element, DomBuilderSpace, dyn, (=:), _element_raw)
import IDE.Web.Frame (MonadWidget)

contextMenuCss :: Css
contextMenuCss =
  ".context-menu" ? do
    -- Fixed at the click's viewport coordinates, not absolute at its page
    -- coordinates: the menu is inserted beside the row that owns it, so with
    -- `absolute` any positioned ancestor becomes the origin — the Terminals
    -- tree's rows are `position: relative` (for their inline button slots),
    -- which put its menus that row's offset too far down and to the right.
    position fixed
    -- Solid opaque background: Clay's 'vGradient' emits the legacy unprefixed
    -- @linear-gradient(top, …)@ syntax, which modern WebKit rejects (→ no
    -- background → a see-through menu), so use a flat colour like the flipper.
    background menuTopColor
    borderRadius (px 5) (px 5) (px 5) (px 5)
    padding nil nil nil nil
    boxShadow (pure $ bsColor dropShadowColor $ shadowWithSpread (px 0) (px 0) (px 10) (px 3))
    zIndex 1000

contextMenu
  :: MonadWidget t m
  => Element EventResult (DomBuilderSpace m) t
  -> m (Event t a)
  -> m (Event t (), Event t a)
contextMenu parent menu = mdo
  -- Mark the row, so the page's synchronous contextmenu listener
  -- (contextMenuClampJs in IDE.Web.Main) cancels WebKit's own menu on it.  The
  -- preventDefault below alone loses that race on the first right-click after
  -- an idle spell.  Set on the element itself (never via querySelector: it may
  -- not be attached yet), and only AFTER the build: a JS call made while the
  -- widget is still being built aborts wkwebview's batched DOM build, which
  -- leaves the whole UI unstyled.
  pb <- getPostBuild
  performEvent_ $ ffor pb $ \_ -> liftJSM $
    setAttribute (_element_raw parent) ("data-leksah-menu" :: Text) ("" :: Text)
  contextmenuE <- wrapDomEvent (uncheckedCastTo HTMLElement $ _element_raw parent)
    (`onSync` DOM.contextMenu) $ do
      preventDefault
      mouseClientXY
  showContextMenuD <- holdDyn Nothing $ leftmost
    [ Just <$> contextmenuE
    , Nothing <$ events
    ]
  events <- (switchHold never =<<) . dyn $ ffor showContextMenuD $ \case
    Nothing -> return never
    Just (x, y) -> do
      (menuElement, menuEvent) <- elAttr' "div" ("class" =: "context-menu"
          <> "style" =: T.pack ("top:" <> show y <> "px; left:" <> show x <> "px;")) menu
      doc <- currentDocumentUnchecked
      -- The outside-press listeners are asynchronous: they never prevent a
      -- default, and a synchronous one is a blocking round trip on a remote
      -- page (a phone) for every press while the menu is open.
      docMouseDownE <- wrapDomEventMaybe doc (`onAsync` mouseDown) $ do
        t <- event >>= Event.getTargetUnchecked
        bool (Just ()) Nothing <$> contains (_element_raw menuElement) (Just (uncheckedCastTo Node t))
      docTouchStartE <- wrapDomEventMaybe doc (`onAsync` touchStart) $ do
        t <- event >>= Event.getTargetUnchecked
        bool (Just ()) Nothing <$> contains (_element_raw menuElement) (Just (uncheckedCastTo Node t))
--      docScrollE <- wrapDomEvent doc (`onSync` touchStart) $ return ()
      return $ leftmost [ Nothing <$ docMouseDownE, Nothing <$ docTouchStartE, Just <$> menuEvent ]
  return (() <$ contextmenuE, fmapMaybe id events)

-- | A drop-down: @menu@ opens where @anchor@ (a button) is clicked, with a
-- plain click, and closes when an item is chosen, on a press outside it, or
-- on another click of the button.  The context-menu's look and placement
-- ('contextMenu').
clickMenu
  :: MonadWidget t m
  => Element EventResult (DomBuilderSpace m) t
  -> m (Event t a)
  -> m (Event t a)
clickMenu anchor menu = mdo
  clickE <- wrapDomEvent (uncheckedCastTo HTMLElement $ _element_raw anchor)
    (`onSync` DOM.click) mouseClientXY
  -- (a click on the button toggles: the press outside the menu that closes
  -- it is not one on the button)
  showD <- holdDyn Nothing $ leftmost
    [ attachWith (\open xy -> maybe (Just xy) (const Nothing) open) (current showD) clickE
    , Nothing <$ events
    ]
  events <- (switchHold never =<<) . dyn $ ffor showD $ \case
    Nothing -> return never
    Just (x, y) -> do
      (menuElement, menuEvent) <- elAttr' "div" ("class" =: "context-menu"
          <> "style" =: T.pack ("top:" <> show (y + 6) <> "px; left:" <> show (max 4 (x - 12)) <> "px;")) menu
      doc <- currentDocumentUnchecked
      -- (a press outside both the menu and its button; once per event type)
      let isOutside :: EventTarget -> JSM (Maybe ())
          isOutside t = do
            inMenu <- contains (_element_raw menuElement) (Just (uncheckedCastTo Node t))
            onAnchor <- contains (_element_raw anchor) (Just (uncheckedCastTo Node t))
            return (if inMenu || onAnchor then Nothing else Just ())
      docMouseDownE <- wrapDomEventMaybe doc (`onAsync` mouseDown) $
        event >>= Event.getTargetUnchecked >>= liftJSM . isOutside
      docTouchStartE <- wrapDomEventMaybe doc (`onAsync` touchStart) $
        event >>= Event.getTargetUnchecked >>= liftJSM . isOutside
      return $ leftmost [ Nothing <$ docMouseDownE, Nothing <$ docTouchStartE, Just <$> menuEvent ]
  return (fmapMaybe id events)
