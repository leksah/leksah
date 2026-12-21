{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Claude Code's own inbox for a session: how one agent's message reaches
-- another without being typed into its pane.
--
-- Claude Code (2.1.224 and later) binds a Unix socket for every session and
-- exports its path and a token to the session's hooks
-- (@CLAUDE_CODE_MESSAGING_SOCKET@, @CLAUDE_CODE_MESSAGING_TOKEN@;
-- https://code.claude.com/docs/en/cross-session-messaging.md).  A client
-- writes an auth line, then a stream-json user message, each a line of JSON:
--
-- > {"type":"auth","token":"…"}
-- > {"type":"user","message":{"role":"user","content":"…"},"from":"Wren"}
--
-- An idle session starts a turn with it; a busy one reads it at its next tool
-- call.  It arrives framed as a message from another Claude session, with
-- Claude Code's rules for peers (a peer cannot approve a prompt or grant
-- permissions) — the truth about a message from another agent, where typing
-- it into the pane made it look like the user's own.  The socket sends
-- nothing back.  (Seen with 2.1.353: @from@ is recorded in the transcript as
-- the sender's name, and the sender's pid is verified, whatever token comes.)
--
-- leksah learns each session's socket from its hooks (@leksah-cmd agent
-- hook@ forwards them: see @main/Cmd.hs@), with its permission mode, on every
-- hook event — so after a leksah restart a session is reachable again from
-- its next event.  Codex and agy have no such inbox for a session in a
-- terminal; they are only ever typed to.
module IDE.Web.AgentInbox
  ( noteInbox
  , forgetInbox
  , inboxReady
  , inboxSend
  ) where

import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Text (Text)
import System.IO.Unsafe (unsafePerformIO)
#if !defined(ghcjs_HOST_OS)
import Control.Exception (SomeException, bracket, try)
import Data.Aeson (encode, object, (.=))
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as BL
import Network.Socket
import Network.Socket.ByteString.Lazy (sendAll)
import System.Directory (doesPathExist)
import System.Timeout (timeout)
#endif

-- | Where a session's inbox is, and the permission mode it last reported.
data Inbox = Inbox
  { ibSocket :: FilePath
  , ibToken  :: Text
  , ibMode   :: Maybe Text
  }

inboxes :: IORef (Map Text Inbox)
inboxes = unsafePerformIO (newIORef M.empty)
{-# NOINLINE inboxes #-}

-- | What a hook event of session @sid@ said: its inbox (socket, token), if
-- its hook had one, and its permission mode, if the event carried it.
noteInbox :: Text -> Maybe (FilePath, Text) -> Maybe Text -> IO ()
noteInbox sid mbox mmode = atomicModifyIORef' inboxes $ \m -> (upd m, ())
  where
    upd m = case (mbox, M.lookup sid m) of
      (Just (sock, tok), old) ->
        M.insert sid (Inbox sock tok (maybe (old >>= ibMode) Just mmode)) m
      (Nothing, Just old) | Just _ <- mmode -> M.insert sid old { ibMode = mmode } m
      _ -> m

-- | The session has ended: its socket goes with it.
forgetInbox :: Text -> IO ()
forgetInbox sid = atomicModifyIORef' inboxes $ \m -> (M.delete sid m, ())

-- | The permission modes in which Claude Code delivers a peer's message
-- without asking.  A session that bypasses permissions (and, when bypassing
-- is available, one in plan mode) can hold a message from a sender it
-- cannot place for its user to approve in a dialog, and drop it after a few
-- minutes; nothing tells the sender.  Those, and a session whose mode leksah
-- has not seen, are typed to instead.
deliversWithoutAsking :: Text -> Bool
deliversWithoutAsking = (`elem` ["default", "acceptEdits", "auto", "dontAsk", "manual"])

-- | Would 'inboxSend' try @sid@'s inbox: leksah knows its socket and it is in
-- a mode that takes a peer's message without asking.
inboxReady :: Text -> IO Bool
inboxReady sid = either (const False) (const True) . (>>= usable) . lookupE sid <$> readIORef inboxes

lookupE :: Text -> Map Text Inbox -> Either Text Inbox
lookupE sid m = maybe (Left "leksah knows no inbox for it") Right (M.lookup sid m)

usable :: Inbox -> Either Text Inbox
usable ib = case ibMode ib of
  Just mode | deliversWithoutAsking mode -> Right ib
            | otherwise -> Left ("its permission mode (" <> mode <> ") can hold a peer's message")
  Nothing -> Left "leksah has not seen its permission mode"

-- | Put @txt@ in session @sid@'s inbox as a message from @from@ (the sending
-- agent's name).  'Left' says why it was not sent — the caller types it into
-- the pane instead.  'Right' means Claude Code took it: it is read at the
-- session's next tool call, or starts a turn if the session is idle.
inboxSend :: Text -> Text -> Text -> IO (Either Text ())
#if defined(ghcjs_HOST_OS)
inboxSend _ _ _ = return (Left "no inboxes in a browser")
#else
inboxSend sid from txt = (lookupE sid <$> readIORef inboxes) >>= \case
  Left e -> return (Left e)
  Right ib0 -> case usable ib0 of
    Left e -> return (Left e)
    Right ib -> do
      here <- doesPathExist (ibSocket ib)
      if not here then Left "its socket is gone" <$ forgetInbox sid else do
        r <- timeout 3000000 . try $ bracket (socket AF_UNIX Stream defaultProtocol) close $ \s -> do
          connect s (SockAddrUnix (ibSocket ib))
          sendAll s (frames ib)
        return $ case r of
          Nothing               -> Left "its socket did not answer"
          Just (Left (e :: SomeException)) -> Left ("its socket refused: " <> T.pack (show e))
          Just (Right ())       -> Right ()
  where
    frames ib = BL.concat
      [ encode (object [ "type" .= ("auth" :: Text), "token" .= ibToken ib ]), "\n"
      , encode (object [ "type" .= ("user" :: Text)
                       , "message" .= object [ "role" .= ("user" :: Text), "content" .= txt ]
                       , "from" .= from ]), "\n" ]
#endif
