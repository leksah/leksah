{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- reflex-dom deprecates checkbox; leksah's other dialogs (Add Server) use it too.
{-# OPTIONS_GHC -Wno-deprecations #-}
-- | Workspace ▸ Pair a Phone…: the QR code the Leksah iOS app scans to pair
-- with this leksah ("IDE.Web.RemoteAccess", @mobile/README.md@).
--
-- The code carries a one-time pairing code ("IDE.Web.RemoteAccess"), which
-- the app trades for the remote-access token: whoever scans it first can
-- drive this leksah, terminals included, from their own device.  So:
--
-- * it is shown only after a warning the user has to acknowledge;
-- * it is drawn here, as an inline SVG made in memory: never a file, never
--   on the clipboard, not draggable, no long-press "save image";
-- * the URL itself is never shown as text;
-- * it closes itself after 'pairCodeLife' seconds, and its code is revoked
--   when it closes, used or not (or when its window does);
-- * its scheme is @org.leksah.remote:@, so a phone's camera app hands it to
--   the Leksah app, never to a browser.
module IDE.Web.Widget.PairPhone
  ( pairPhoneDialog
  ) where

import Control.Concurrent (forkIO)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T

import Reflex
       (constDyn, ffor, getPostBuild, holdDyn, leftmost, switchHold, never, delay,
        performEvent_, performEventAsync)
import Reflex.Dom.Core
       (EventName(..), checkbox, def, domEvent, dyn, el, elAttr, elAttr',
        elDynAttr', elDynHtmlAttr', text, (=:), _checkbox_value, Event)

import IDE.Web.Frame (MonadWidget)
import IDE.Web.WindowScope (onCurrentScopeClose)
#if !defined(ghcjs_HOST_OS)
import qualified Codec.QRCode as QR
import IDE.Web.RemoteAccess (pairingUrls, pairingQrUrls, revokePairCode, pairCodeLife)
#endif

-- | @act@ run off the frame thread (it runs @scutil@ and @ifconfig@, which
-- can take a while, and every window's frames wait on the frame lock): the
-- result fires when it is in.
offFrame :: MonadWidget t m => IO a -> m (Event t a)
offFrame act = do
  pb <- getPostBuild
  performEventAsync . ffor pb $ \_ done -> liftIO . void . forkIO $ act >>= done

-- | Until the addresses are in.
lookingUp :: MonadWidget t m => m (Event t ())
lookingUp = do
  title "Pair a Phone"
  para "Looking up this computer's network addresses…"
  button False "Cancel"

-- | The dialog; fires when it should close.
pairPhoneDialog :: forall t m . MonadWidget t m => m (Event t ())
pairPhoneDialog =
  elAttr "div" ("class" =: "pair-phone-overlay" <> "style" =: overlayStyle) $
    elAttr "div" ("class" =: "pair-phone-dialog" <> "style" =: dialogStyle) $ do
      urlsE <- offFrame lookupUrls
      urlsD <- holdDyn Nothing (Just <$> urlsE)
      r <- dyn . ffor urlsD $ maybe lookingUp $ \case
        Left why -> notOn why
        Right [] -> notOn "This computer has no network address a phone could reach."
        Right us -> mdo
          shownD <- holdDyn False (True <$ showE)
          r' <- dyn . ffor shownD $ \case
            False -> warning
            True  -> qrStage (length us)
          showE  <- switchHold never (fst <$> r')
          switchHold never (snd <$> r')
      switchHold never r

-- | Remote access is off (or not on in this leksah yet): say how to turn it on.
notOn :: MonadWidget t m => Text -> m (Event t ())
notOn why = do
  title "Pair a Phone"
  para why
  para $ "To use leksah from the Leksah app on your phone, run this on the "
       <> "computer running leksah, then restart leksah:"
  elAttr "pre" ("style" =: "margin:6px 0 0 0;padding:6px 8px;background:var(--leksah-bg-sunken)") $
    text "leksah-cmd remote enable"
  button True "Close"

-- | The warning, which must be acknowledged before the code is shown.  Fires
-- (show, close).
warning :: MonadWidget t m => m (Event t (), Event t ())
warning = do
  title "Pair a Phone"
  para $ "The next screen shows a QR code that is the key to this leksah. "
       <> "Anyone who scans it, or takes a photo of it, can use leksah from "
       <> "their own device, including its terminals. They could run any "
       <> "command on this computer as you."
  elAttr "ul" ("style" =: "margin:8px 0 0 18px;padding:0") $ do
    el "li" . text $ "Make sure nobody else can see this screen, and that it "
                   <> "isn't being shared or recorded."
    el "li" . text $ "Don't take a screenshot or a photo of it."
    el "li" . text $ "Scan it only with the Leksah app on your own phone."
  para $ "If it is ever seen by someone else, run leksah-cmd remote reset: "
       <> "that makes a new key and unpairs every phone."
  ack <- elAttr "label" ("style" =: "display:flex;gap:8px;align-items:flex-start;margin:12px 0 0 0") $ do
    cb <- checkbox False def
    text "I understand. Nobody else can see my screen."
    return (_checkbox_value cb)
  (showEl, _) <- elDynAttr' "button" (ffor ack $ \ok ->
      "style" =: primaryBtnStyle <> (if ok then mempty else "disabled" =: "")) $
    text "Show QR Code"
  cancelE <- button False "Cancel"
  return (domEvent Click showEl, cancelE)

-- | The code, for one address at a time.  Fires (never, close).  A fresh
-- pairing code is made each time this stage is built, and revoked when it
-- closes — or when its window does, which takes the dialog with it unclosed.
qrStage :: forall t m . MonadWidget t m => Int -> m (Event t (), Event t ())
qrStage _ = do
  codeRef <- liftIO (newIORef Nothing)
  liftIO . onCurrentScopeClose $ readIORef codeRef >>= mapM_ revokePairCode
  qrE <- offFrame $ do
    r <- lookupQr
    either (const (return ())) (writeIORef codeRef . Just . fst) r
    return r
  qrD <- holdDyn Nothing (Just <$> qrE)
  r <- dyn . ffor qrD $ \case
    Nothing -> lookingUp
    Just (Left why) -> do
      title "Pair a Phone"
      para why
      button True "Close"
    Just (Right (code, us)) -> do
      ((), closeE) <- qrShown us
      performEvent_ (liftIO (revokePairCode code) <$ closeE)
      return closeE
  (,) never <$> switchHold never r

qrShown :: forall t m . MonadWidget t m => [(Text, Text)] -> m ((), Event t ())
qrShown us = mdo
  title "Scan with the Leksah app"
  para $ "Point your iPhone's Camera at it and tap Open in Leksah, or tap Scan "
       <> "QR Code in the app. (Already paired? Tap the app with three "
       <> "fingers, then Change server…)"
  para "The code works once, for one phone."
  pickD <- holdDyn 0 pickE
  _ <- dyn . ffor pickD $ \i ->
    elDynHtmlAttr' "div"
      ("style" =: ("margin:12px auto 0 auto;width:min(320px,70vw);background:#fff;"
                   <> "padding:0;line-height:0;user-select:none;-webkit-user-select:none;"
                   <> "-webkit-touch-callout:none;-webkit-user-drag:none;pointer-events:none")
       <> "draggable" =: "false" <> "aria-label" =: "Pairing QR code")
      (constDyn (qrSvg (snd (us !! i))))
  -- Which address the phone should use: the .local name follows the Mac
  -- around; an IP address works where mDNS doesn't.
  pickE <- if length us < 2 then return never else
    elAttr "div" ("style" =: "margin:10px 0 0 0;display:flex;flex-wrap:wrap;gap:6px;align-items:center") $ do
      text "Address:"
      leftmost <$> mapM (\(i, (h, _)) -> do
          (b, _) <- elDynAttr' "button" (ffor pickD $ \j ->
              "style" =: ("padding:2px 8px" <> if i == j then ";font-weight:bold" else ""))
            (text h)
          return (i <$ domEvent Click b))
        (zip [0 :: Int ..] us)
  para ("It closes by itself after " <> T.pack (show (showFor `div` 60)) <> " minutes.")
  doneE <- button True "Done"
  timeoutE <- delay (fromIntegral showFor) =<< getPostBuild
  return ((), leftmost [doneE, timeoutE])

-- | How long the code stays up, in seconds: as long as its pairing code lasts.
showFor :: Int
#if defined(ghcjs_HOST_OS)
showFor = 120
#else
showFor = pairCodeLife
#endif

lookupQr :: IO (Either Text (Text, [(Text, Text)]))
#if defined(ghcjs_HOST_OS)
lookupQr = return (Left "The browser demo has no remote access.")
revokePairCode :: Text -> IO ()
revokePairCode _ = return ()
#else
lookupQr = pairingQrUrls
#endif

lookupUrls :: IO (Either Text [(Text, Text)])
#if defined(ghcjs_HOST_OS)
lookupUrls = return (Left "The browser demo has no remote access.")
#else
lookupUrls = pairingUrls
#endif

-- | The QR code for @u@ as an SVG: one path, the modules as unit squares,
-- with the four-module quiet zone scanners want.
qrSvg :: Text -> Text
#if defined(ghcjs_HOST_OS)
qrSvg _ = ""
#else
qrSvg u = case QR.encodeAutomatic (QR.defaultQRCodeOptions QR.M) QR.Iso8859_1OrUtf8WithoutECI u of
  Nothing  -> "<p style=\"line-height:normal;color:#000;padding:8px\">The URL is too long for a QR code.</p>"
  Just img ->
    let m :: [[Bool]]
        m = QR.toMatrix True False img
        n = length m + 8
        d = T.concat [ "M" <> T.pack (show (x + 4)) <> " " <> T.pack (show (y + 4)) <> "h1v1h-1z"
                     | (y, row) <- zip [0 :: Int ..] m, (x, True) <- zip [0 :: Int ..] row ]
    in "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 " <> T.pack (show n) <> " "
       <> T.pack (show n) <> "\" width=\"100%\" shape-rendering=\"crispEdges\">"
       <> "<rect width=\"100%\" height=\"100%\" fill=\"#fff\"/>"
       <> "<path fill=\"#000\" d=\"" <> d <> "\"/></svg>"
#endif

title :: MonadWidget t m => Text -> m ()
title = elAttr "p" ("style" =: "font-weight:bold;margin:0 0 10px 0") . text

para :: MonadWidget t m => Text -> m ()
para = elAttr "p" ("style" =: "margin:8px 0 0 0;line-height:1.4") . text

button :: MonadWidget t m => Bool -> Text -> m (Event t ())
button primary lbl = do
  (b, _) <- elAttr' "button" ("style" =: (if primary then primaryBtnStyle else btnStyle)) $ text lbl
  return (domEvent Click b)

overlayStyle, dialogStyle, btnStyle, primaryBtnStyle :: Text
overlayStyle =
    "position:fixed;inset:0;z-index:1000;display:flex;align-items:center;"
    <> "justify-content:center;background:var(--leksah-scrim)"
dialogStyle =
    "width:min(440px,calc(100% - 32px));max-height:calc(100% - 32px);overflow:auto;"
    <> "box-sizing:border-box;padding:16px 20px;border-radius:8px;background:var(--leksah-surface);"
    <> "color:var(--leksah-fg-muted);border:1px solid var(--leksah-border-control);"
    <> "box-shadow:0 0 64px var(--leksah-shadow-glow)"
btnStyle        = "margin:12px 6px 0 0;padding:4px 12px"
primaryBtnStyle = "margin:12px 6px 0 0;padding:4px 12px;font-weight:bold"
