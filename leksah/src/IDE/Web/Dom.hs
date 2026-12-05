{-# LANGUAGE OverloadedStrings #-}
-- | Typed (ghcjs-dom) versions of the small DOM operations the jsaddle-heavy
-- widgets kept spelling out as @jsg "document" ^. js "activeElement"@ chains.
--
-- Only plain DOM goes here.  Calls into the JS libraries (xterm.js,
-- CodeMirror, Monaco) and leksah's own @window.Leksah*@ globals stay on raw
-- jsaddle where they are: there are no typed bindings for them.
module IDE.Web.Dom
  ( nextFrame
  , observeResize
  , holdsFocus
  , activeTagName
  , focusElement
  , focusFirst
  , toggleClassWhereIs
  ) where

import Control.Monad (void)
import Data.Text (Text)

import GHCJS.DOM (currentDocumentUnchecked, currentWindowUnchecked)
import GHCJS.DOM.AnimationFrameProvider (requestAnimationFrame)
import GHCJS.DOM.DocumentOrShadowRoot (getActiveElement)
import GHCJS.DOM.Element (getTagName)
import GHCJS.DOM.FrameRequestCallback (newFrameRequestCallback)
import GHCJS.DOM.HTMLOrSVGOrMathMLElement (focus)
import GHCJS.DOM.Node (contains)
import GHCJS.DOM.ParentNode (querySelector)
import GHCJS.DOM.ResizeObserver (newResizeObserver, observe)
import GHCJS.DOM.ResizeObserverCallback (newResizeObserverCallbackAsync)
import GHCJS.DOM.Types
       (Element(..), HTMLElement(..), IsElement, IsNode, IsParentNode, JSM,
        toElement, toParentNode, uncheckedCastTo)
import Language.Javascript.JSaddle (call, eval, toJSVal)

-- | Run an action on the next animation frame (@requestAnimationFrame@).
nextFrame :: JSM () -> JSM ()
nextFrame k = do
    win <- currentWindowUnchecked
    cb <- newFrameRequestCallback (const k)
    void $ requestAnimationFrame win cb

-- | Run an action whenever the element's size changes (a 'ResizeObserver';
-- like every observer, it also fires once when observation starts).
observeResize :: IsElement e => e -> JSM () -> JSM ()
observeResize e k = do
    -- Asynchronous: the page doesn't wait for @k@ (see
    -- "IDE.Web.Widget.ResizeObserver" for why that matters to a phone).
    ro <- newResizeObserver =<< newResizeObserverCallbackAsync (\_ _ -> k)
    observe ro e Nothing

-- | Does @n@ (or one of its descendants) hold the keyboard focus?
holdsFocus :: IsNode n => n -> JSM Bool
holdsFocus n = do
    doc <- currentDocumentUnchecked
    contains n =<< getActiveElement doc

-- | The tag name (upper case for HTML, e.g. @\"BODY\"@) of the focused
-- element, or @\"\"@ when nothing is focused.
activeTagName :: JSM Text
activeTagName = do
    doc <- currentDocumentUnchecked
    getActiveElement doc >>= maybe (pure "") getTagName

-- | Focus an element.  @focus()@ lives on HTMLElement (and SVG/MathML
-- elements), so an 'Element' is cast; every element leksah focuses is HTML.
focusElement :: IsElement e => e -> JSM ()
focusElement = focus . uncheckedCastTo HTMLElement . toElement

-- | Focus the first descendant of @p@ matching a CSS selector, if any.
focusFirst :: IsParentNode p => p -> Text -> JSM ()
focusFirst p sel = querySelector p sel >>= mapM_ focusElement

-- | For each descendant of @p@ matching a CSS selector, add the class when its
-- @attr@ attribute is @val@ and remove it otherwise (all of them, for
-- 'Nothing').
--
-- Done by one function call in the page, whose result nobody reads: leksah
-- doesn't wait for it.  Walking the list from Haskell waited on the page
-- for its length and then for each element's attribute and toggle — a
-- round trip each, which over a phone's network held the focus change up.
toggleClassWhereIs :: IsParentNode p => p -> Text -> Text -> Text -> Maybe Text -> JSM ()
toggleClassWhereIs p sel attr cls val = do
    f <- eval ("(function(r,s,a,c,v){ var n = r.querySelectorAll(s);\
               \ for (var i = 0; i < n.length; i++)\
               \ n[i].classList.toggle(c, v !== null && n[i].getAttribute(a) === v); })" :: Text)
    args <- sequence [toJSVal (toParentNode p), toJSVal sel, toJSVal attr, toJSVal cls, toJSVal val]
    void $ call f f args
