{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
-- | The live keymap as a 'Dynamic', for widgets that show key equivalents
-- (the menu bar, the Welcome pane, the shortcuts sheet).
module IDE.Web.Widget.KeymapDyn
  ( keymapDyn
  ) where

import Control.Monad.IO.Class (liftIO)
import Reflex (Dynamic, holdDyn, newTriggerEvent)

import IDE.Web.Frame (MonadWidget)
import IDE.Web.Keybindings (Keymap, subscribeKeymap)
import IDE.Web.WindowScope (onCurrentScopeClose)

-- | Starts AT the current table, so what is built from it is built once
-- (starting empty and receiving the table a frame later built it twice — on
-- a phone, every widget showing a key, twice over the network), follows
-- every reload, and unsubscribes when its window closes.
keymapDyn :: MonadWidget t m => m (Dynamic t Keymap)
keymapDyn = do
  (kmE, fireKm) <- newTriggerEvent
  (km0, unsubscribe) <- liftIO (subscribeKeymap fireKm)
  liftIO (onCurrentScopeClose unsubscribe)
  holdDyn km0 kmE
