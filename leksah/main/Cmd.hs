{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | @leksah-cmd@: a tiny command line client that talks to a running leksah web
-- UI over the Unix domain socket at @~/.leksah/cmd.sock@ (server side in
-- 'IDE.Web.CmdServer').
--
-- Usage:
--   leksah-cmd restart [--no-rebuild] [--wait]  relaunch via the wrapper
--   leksah-cmd rebuild-self [--no-restart] [--use-cabal]  rebuild in place
--   leksah-cmd wait-ready [SECONDS]    block until the UI answers (default 180)
--   leksah-cmd editor open FILE...     open files in the editor (alias: cm)
--   leksah-cmd project open FILE...    add project files to the workspace
--   leksah-cmd js eval CODE            evaluate JS in the running leksah
--   leksah-cmd js eval -f FILE         evaluate JS read from FILE
--   leksah-cmd js eval -               evaluate JS read from stdin
--   leksah-cmd ping                    print "ok" if the UI is up
--   leksah-cmd help                    show this help
--
-- The wire format: the client's working directory followed by its argv, each
-- field NUL-separated; the client then half-closes its write side and prints the
-- single text reply.  (Sending the cwd lets the server resolve relative paths
-- against the shell that ran @leksah-cmd@, not against leksah's own directory.)
module Main (main) where

import Control.Concurrent
       (forkIO, newEmptyMVar, putMVar, readMVar, takeMVar, threadDelay)
import Control.Exception (IOException, SomeException, catch, finally, try)
import Control.Monad (forM_, mfilter, unless, when, void)

import Data.Aeson
       (Value(..), Result(..), object, (.=), encode, decodeStrict, eitherDecodeStrict,
        fromJSON, toJSON)
import qualified Data.Aeson.Key as Key (fromText, toText)
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as KM (KeyMap, insert, lookup, toList)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8 (getLine)
import qualified Data.ByteString.Char8 as BC (pack, unpack)
import qualified Data.ByteString.Lazy as BL (toStrict, writeFile)
import qualified Data.ByteString.Lazy.Char8 as BL8 (putStrLn)
import Data.IORef (IORef, newIORef, atomicModifyIORef')
import Data.Char (isSpace, isDigit, isHexDigit, toLower)
import Data.List (isPrefixOf, isInfixOf, dropWhileEnd, intercalate, sortBy, stripPrefix, tails, nub)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Data.Text.Encoding (encodeUtf8, decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)

import System.Directory
       (getCurrentDirectory, getHomeDirectory, doesFileExist,
        createDirectoryIfMissing, getPermissions, setPermissions,
        setOwnerExecutable, getFileSize, renameFile, removeFile)
import System.Environment (getArgs, getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode(ExitFailure), exitFailure)
import System.FilePath
       ((</>), dropTrailingPathSeparator, takeDirectory, takeFileName)
import System.Info (os)
import System.IO
       (Handle, IOMode(WriteMode, ReadMode), hClose, hPutStrLn, openFile, stderr, stdout, hFlush,
        withBinaryFile,
        hSetBuffering,
        BufferMode(LineBuffering), isEOF)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Process (exitImmediately, getProcessID)
import IDE.Web.RemoteSecrets
       (Secret(..), Device(..), readSecret, writeSecret, deleteSecret, secretsDir,
        remoteOnFile, devicesFile, readDevices, writeDevices)
import System.Posix.Files (setFileMode, ownerModes, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.Signals
       (Handler(CatchOnce), installHandler, sigHUP, sigINT, sigTERM,
        signalProcessGroup)
import System.Process
       (CreateProcess(std_in, std_out, std_err, env, create_group), StdStream(..),
        createProcess, getPid, proc, readProcess, readProcessWithExitCode,
        waitForProcess)
import System.Timeout (timeout)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Text.Read (readMaybe)

import Network.Socket
       (Family(AF_UNIX), SocketType(Stream), SockAddr(SockAddrUnix),
        socket, connect, close, defaultProtocol,
        ShutdownCmd(ShutdownSend), shutdown)
import Network.Socket.ByteString (recv, sendAll)

-- | The control socket to talk to.  Must match 'IDE.Web.Instance.cmdSocketPath'
-- on the server side — replicated here (not imported) because leksah-cmd is a
-- standalone exe with no leksah-library dependency: @~/.leksah/cmd.sock@ for
-- the default instance, @~/.leksah/cmd-\<port\>.sock@ under a non-default
-- @LEKSAH_PORT@, so `leksah-cmd` reaches the instance sharing its environment.
cmdSocketPath :: IO FilePath
cmdSocketPath = do
  home <- getHomeDirectory
  tag  <- instanceTag
  return $ home </> ".leksah" </> ("cmd" <> tag <> ".sock")

-- | @""@ for the default port (3367), else @-\<port\>@; see 'cmdSocketPath'.
instanceTag :: IO String
instanceTag = do
  m <- lookupEnv "LEKSAH_PORT"
  return $ case m >>= readMaybe of
    Just (p :: Int) | p > 0 && p /= 3367 -> "-" <> show p
    _                                    -> ""

usage :: Text
usage = T.unlines
  [ "leksah-cmd — control a running leksah web UI"
  , ""
  , "Usage:"
  , "  leksah-cmd restart [--no-rebuild] [--wait]"
  , "                                     relaunch via the wrapper (--no-rebuild skips the"
  , "                                     build; --wait blocks until the new UI answers)"
  , "  leksah-cmd rebuild-self [--no-restart] [--use-cabal]"
  , "                                     rebuild via the IDE build system (errors in the UI);"
  , "                                     --use-cabal = failsafe: direct cabal, output streamed"
  , "  leksah-cmd wait-ready [SECONDS]    block until the UI answers a ping (default 180)"
  , "  leksah-cmd editor open FILE...     open files in the editor (alias: cm)"
  , "  leksah-cmd project open FILE...    add project files to the workspace"
  , "  leksah-cmd project list            projects: root, type, active/temporary"
  , "  leksah-cmd project pin PATH         keep the (temporary) project PATH is in"
  , "  leksah-cmd project remove PATH      remove the project PATH is in"
  , "  leksah-cmd cc-connect HOST         terminal tab on HOST's tmux (ssh, control mode)"
  , "  leksah-cmd open-browser URL        open the default browser snapped to this pane"
  , "  leksah-cmd js eval CODE            evaluate JS in the running leksah"
  , "  leksah-cmd js eval -f FILE         evaluate JS read from FILE (no shell escaping)"
  , "  leksah-cmd js eval -               evaluate JS read from stdin"
  , "  leksah-cmd hs eval CODE            (leksah.sh --ghci) evaluate Haskell at the ghci"
  , "                                     prompt: suspends the UI, evals, resumes"
  , "  leksah-cmd hs eval -f FILE | -     the same, code from FILE / stdin"
  , "  leksah-cmd ping                    print \"ok\" if the UI is up (silent-ish, exit 0/1)"
  , "  leksah-cmd remote enable|reset|disable|url|status"
  , "                                     let the Leksah iOS/Android apps open this leksah"
  , "                                     over HTTPS: enable makes a token and certificate and"
  , "                                     prints the URL to pair with; reset makes new ones"
  , "                                     (unpairing every phone); disable turns it off"
  , "  leksah-cmd screenshot [--window N] FILE"
  , "                                     capture a window to a PNG (wkwebview/webkitgtk);"
  , "                                     without --window, the ACTIVE window"
  , "  leksah-cmd window list             OS windows: id, tab count, active tab"
  , "  leksah-cmd window new              Workspace > New Window (with a terminal)"
  , "  leksah-cmd command ID              run a command by keybindings id (e.g."
  , "                                     terminal.newTerminal) as its menu item would"
  , "  leksah-cmd window focus N          make window N active: raise it, and move the"
  , "                                     window that dialogs open in (and that screenshot"
  , "                                     defaults to).  Does not activate the app."
  , "  leksah-cmd grab-region [TARGET]    select a screen region; type its PNG path into"
  , "                                     a terminal pane (default: regionCaptureTarget pref;"
  , "                                     TARGET is a session/window/pane path)"
  , "  leksah-cmd agent fork [OPTS] [PROMPT]"
  , "                                     start another Claude agent in a pane beside you,"
  , "                                     forked from your conversation (so it has your"
  , "                                     context).  --below/--tab place it elsewhere,"
  , "                                     --fresh gives it no context, --dir DIR (with"
  , "                                     --fresh) picks its directory, --as ROLE starts"
  , "                                     a fresh agent in a role (agent roles)"
  , "  leksah-cmd agent list              live Claude sessions: id, name, state, detail, pane, dir, title"
  , "  leksah-cmd agent find QUERY        which agent fits this work? (ranked, free ones first)"
  , "  leksah-cmd agent done --summary T  say you have finished (tells whoever started you)"
  , "  leksah-cmd agent rename [SID] NAME give an agent (default: you) another name"
  , "  leksah-cmd agent suspend|resume|refresh SID"
  , "                                     end its process but keep it / bring it back /"
  , "                                     ask it to rewrite its title, description and bio"
  , "  leksah-cmd agent gather [NAME...]  move agents' tabs from sessions of their own into"
  , "                                     the shared Agents tmux session"
  , "  leksah-cmd agent manager [start]   the team's manager agent: who it is / start it"
  , "  leksah-cmd team                    open the Team pane (a bio card for every agent)"
  , "                                     (every SID may also be the agent's name, e.g. wren)"
  , "  leksah-cmd agent wait SID [--timeout S]"
  , "                                     block until that agent is idle (or needs a human)"
  , "  leksah-cmd agent read SID [--last N]   what it last said"
  , "  leksah-cmd agent send SID [--submit] TEXT   send TEXT to another session"
  , "                                     (from an agent with --submit: into a Claude"
  , "                                     session's inbox; otherwise typed into its pane)"
  , "  leksah-cmd agent show SID          bring that session's pane to the front"
  , "  leksah-cmd agent describe [SID] --title T --html H"
  , "                                     set how an agent appears in the Agents pane"
  , "                                     (SID defaults to the calling session)"
  , "  leksah-cmd agent register [--worktree DIR] [--role R] [--branch B] [--note TEXT]"
  , "                                     record a session's relationship with a git"
  , "                                     worktree (created/working/reviewing/abandoned);"
  , "                                     worktree defaults to your cwd, session to you"
  , "  leksah-cmd agent                   the full agent help (also: me, status)"
  , "  leksah-cmd hooks install [--project DIR]"
  , "                                     add the worktree-registry PostToolUse hook to"
  , "                                     ~/.claude/settings.json (or DIR/.claude/) so"
  , "                                     sessions NOT launched from leksah register too"
  , "  leksah-cmd hooks write-script      (re)write ~/.leksah/worktree-hook.sh"
  , "  leksah-cmd plugin install          install the leksah Claude Code plugin (in"
  , "                                     ~/.claude/skills/leksah): EVERY session, wherever"
  , "                                     it was started, then reports to leksah and has its"
  , "                                     MCP tools; leksah-launched ones stop adding their"
  , "                                     own copy (needs leksah running)"
  , "  leksah-cmd plugin uninstall        remove it (only the files leksah wrote)"
  , "  leksah-cmd plugin [status]         is it installed, and turned on?"
  , "  leksah-cmd plugin write DIR        write it to a new or empty DIR, for one session's"
  , "                                     claude --plugin-dir DIR"
  , "  leksah-cmd codex install           install leksah's hooks and MCP server into Codex"
  , "                                     (~/.codex/hooks.json, codex mcp add leksah); trust"
  , "                                     the hooks once with /hooks in codex"
  , "  leksah-cmd codex uninstall         take them out again (and keep them out)"
  , "  leksah-cmd codex [status]          installed? trusted? MCP server registered?"
  , "  leksah-cmd agy install             install leksah's hooks, title command, allow-list"
  , "                                     and MCP server into Antigravity's agy CLI"
  , "                                     (~/.gemini/config/hooks.json, settings.json, agy mcp add)"
  , "  leksah-cmd agy uninstall           take them out again (and keep them out)"
  , "  leksah-cmd agy [status]            what is installed"
  , "  leksah-cmd statusline              a Claude Code statusLine command (leksah sets it"
  , "                                     for the sessions it launches): passes the JSON on"
  , "                                     stdin to leksah (context use, cost, rate limits"
  , "                                     for the Agents pane), then runs YOUR statusLine"
  , "                                     command (.claude/settings.local.json and"
  , "                                     .claude/settings.json if the project is trusted,"
  , "                                     else ~/.claude/settings.json; none at all under"
  , "                                     disableAllHooks) and prints its output (else a"
  , "                                     short default)"
  , "  leksah-cmd statusline --resolve [DIR]"
  , "                                     the statusLine setting that would be used in DIR"
  , "  leksah-cmd help                    show this help"
  ]

main :: IO ()
main = getArgs >>= \case
  []            -> T.putStr usage
  ("help":_)    -> T.putStr usage
  ("--help":_)  -> T.putStr usage
  ("-h":_)      -> T.putStr usage
  -- open-browser also needs the tmux pane it was run in ($TMUX_PANE); pass it
  -- along so leksah can snap the browser to that pane.
  ("open-browser":rest) -> do
    pane <- maybe "" id <$> lookupEnv "TMUX_PANE"
    send ("open-browser" : pane : rest)

  -- agent hook EVENT: a Claude Code hook (leksah installs these for the
  -- sessions it launches — see claudeHooksFlag).  Claude Code waits for it,
  -- so it must be quick and must never fail the session: the event's JSON
  -- (stdin) goes to leksah, leksah's answer (SessionStart's extra context, or
  -- nothing) is printed, and it exits 0 whatever happens — also when leksah is
  -- not running or does not answer within a few seconds.
  -- (Codex's hooks run it as `agent hook EVENT codex TOKEN`: see
  -- IDE.Web.Codex.  The extra words ride along after the payload.)
  ("agent":"hook":ev:rest) -> (`catch` \(_ :: SomeException) -> return ()) $ do
    input <- BS.getContents
    -- (Codex's and agy's hooks add their CLI, the launch token and the
    -- process that ran them: see IDE.Web.Codex / IDE.Web.Agy.)
    let cli = case rest of
          (c : _) | c `elem` ["codex", "agy"] -> Just c
          _                                   -> Nothing
    -- First onto this machine's event log, which any leksah showing the
    -- machine reads — one running elsewhere, or this one after a restart.
    -- (Codex's and agy's go on it below, once it is known whether a leksah
    -- answered.)
    when (isNothing cli) $ appendEventLog "hook" (T.pack ev) input
    -- 1.5s at most: with the leksah plugin installed, EVERY Claude session on
    -- the machine runs this hook, and the synchronous ones (SessionStart,
    -- UserPromptSubmit, Stop…) wait for it.  leksah answers in a few ms; a
    -- leksah that is wedged but still accepting connections must not stall
    -- them all for long.
    -- A Claude session's own inbox (Claude Code exports it to its hooks):
    -- leksah delivers another agent's message there ("IDE.Web.AgentInbox").
    -- Sent with every event, so a restarted leksah learns it again at once.
    inbox <- if isJust cli then return [] else do
      ms <- lookupEnv "CLAUDE_CODE_MESSAGING_SOCKET"
      mt <- lookupEnv "CLAUDE_CODE_MESSAGING_TOKEN"
      return $ case ms of
        Just s | not (null s) -> ["inbox", s, fromMaybe "" mt]
        _                     -> []
    r <- timeout 1500000 . tryReply $
           (["agent", "hook", ev, T.unpack (decodeUtf8With lenientDecode input)] <> rest <> inbox)
    case r of
      Just (Just t) | not (T.null (T.strip t)) -> T.putStr t
      _                                        -> return ()
    forM_ cli $ \c -> cliHookLogged c ev rest input (case r of Just (Just _) -> True; _ -> False)

  -- statusline: Claude Code's statusLine command for the sessions leksah
  -- launches (see claudeHooksFlag).  Never fails, never prints an error into
  -- the status line: see 'statusLine'.
  ("statusline":rest) -> statusLine rest

  -- remote: access from other machines (IDE.Web.RemoteAccess).  Files only,
  -- so it works whether or not leksah is running.
  -- …except stats, which asks the running leksah: what each page connected
  -- over the websocket (a phone, a browser) is costing — round trips by
  -- call site and how long they took, blocking requests, ping times.
  ("remote":"stats":_) -> send ["remote-stats"]
  ("remote":rest) -> remoteCmd rest

  -- ping: exit 0 if the UI answered, 1 otherwise (for scripting).
  ("ping":_) -> pingOnce >>= \ok ->
    if ok then putStrLn "ok" else hPutStrLn stderr "leksah: not responding" >> exitFailure

  -- hooks: the Claude Code PostToolUse hook that keeps leksah's worktree
  -- registry fresh.  write-script (re)writes ~/.leksah/worktree-hook.sh (also
  -- run at every leksah launch); install merges the hook into user or project
  -- settings for sessions NOT launched from leksah — opt-in, with a y/N.
  ("hooks":"write-script":_) -> hooksWriteScript >>= putStrLn
  ("hooks":"install":rest)   -> hooksInstall rest

  -- wait-ready [SECONDS]: poll until the UI answers (used after a relaunch).
  ("wait-ready":rest) -> do
    let secs = maybe 180 id (readMaybe =<< listToMaybeStr rest)
    ok <- waitUiReady secs
    if ok then putStrLn "leksah is ready."
          else hPutStrLn stderr "leksah-cmd: timed out waiting for the UI" >> exitFailure

  -- restart [--wait]: relaunch; with --wait, block until the NEW instance is up
  -- (first wait for the old one to go down, so we don't match it before it exits).
  -- Against a ghci instance (leksah.sh --ghci) a restart is :reload + :main at
  -- the repl prompt (--no-rebuild skips the :reload).
  ("restart":rest) -> instanceMode >>= \case
    Just "ghci" -> ghciReloadRestart (not ("--no-rebuild" `elem` rest))
    _ | "--wait" `elem` rest -> do
          send ("restart" : filter (/= "--wait") rest)
          putStr "Waiting for leksah to relaunch… "; hFlush stdout
          ok <- waitDownThenUp 180
          putStrLn (if ok then "ready." else "TIMED OUT.")
          unless ok exitFailure
      | otherwise -> send ("restart" : rest)

  -- rebuild-self: against a ghci instance this IS the point of --ghci — the
  -- whole rebuild becomes :reload + :main at the repl prompt (seconds).
  ("rebuild-self":rest) -> instanceMode >>= \case
    Just "ghci" -> do
      when ("--no-restart" `elem` rest) $ hPutStrLn stderr
        "leksah-cmd: ghci mode can't reload without restarting — doing :reload + :main."
      ghciReloadRestart True
    _ -> send ("rebuild-self" : rest)

  -- js eval CODE | -f FILE | -   (the last two avoid shell-escaping the JS).
  ("js":"eval":rest) | not (null rest) -> do
    code <- case rest of
      ["-f", file] -> T.readFile file
      ["-"]        -> T.getContents
      parts        -> return (T.unwords (map T.pack parts))
    send' ["js", "eval", T.unpack code]

  -- hs eval CODE | -f FILE | -  : evaluate Haskell at the ghci prompt of a
  -- `leksah.sh --ghci` session.  If the app is running, its run loop is
  -- suspended for the duration (Cocoa needs the process main thread — the UI
  -- freezes, then resumes right after the eval).
  ("hs":"eval":rest) | not (null rest) -> do
    code <- case rest of
      ["-f", file] -> readFile file
      ["-"]        -> getContents
      parts        -> return (unwords parts)
    hsEval code

  -- agent wait SID: the one agent verb the CLIENT implements, because it is a
  -- POLL — a blocking handler would hold a server thread for however long the
  -- child works (and `agent status` is answered from leksah's 3s status cache,
  -- so polling it is nearly free).  Everything else under `agent` falls through
  -- to the catch-all below and is handled by leksah.
  ("agent":"wait":sid:rest) -> agentWait (T.pack sid)
      (maybe 900 id (intArg ["--timeout", "-t"] rest))

  -- mcp: serve the Model Context Protocol over stdio, proxying each tool call
  -- to the running leksah's control socket — how Claude Code sessions leksah
  -- launches get IDE tools (diagnostics, open_file, build, hover, …).  See
  -- `mcpServe` below; registered via ~/.leksah/mcp.json (written by leksah).
  ("mcp":_) -> mcpServe
  -- An agent describing itself, or saying it is done, when no leksah answers
  -- on this machine: kept on the machine's event log, where any leksah
  -- showing the machine — one elsewhere, or this one when it is back —
  -- applies it ("IDE.Web.RemoteAgents").
  -- (And a message to another agent: a leksah elsewhere that can reach it
  -- delivers it — "IDE.Web.AgentMail".)
  ("agent":verb:rest) | verb `elem` loggableVerbs -> agentOffline verb rest

  args          -> send args

-- | @leksah-cmd statusline@.  Claude Code runs it with the session's
-- status-line JSON on stdin (at start, after every assistant message, after
-- /compact …) and shows what it prints.  Two jobs, at once:
--
--   * hand the JSON to leksah — context use, cost and rate limits for the
--     Agents pane ("IDE.Web.AgentUsage").  Fire-and-forget with a short
--     timeout; when leksah is not running (or is too old to know the verb)
--     nothing happens;
--   * print the USER's status line.  Leksah's @--settings@ file outranks
--     theirs, so this runs the @statusLine@ command they configured
--     ('resolveUserStatusLine') with the same stdin, and prints its stdout.
--     With none, a short default line.
--
-- It exits 0 whatever happens, and nothing it does goes to stderr.
--
-- @statusline --resolve DIR@ prints the statusLine setting that would be
-- used for a session in DIR (a JSON object, or @null@): how leksah, writing
-- the settings it launches sessions with, carries over the same setting's
-- @padding@ and @refreshInterval@.
statusLine :: [String] -> IO ()
statusLine ("--resolve" : rest) = (`catch` \(_ :: SomeException) -> BL8.putStrLn "null") $ do
  dir <- maybe getCurrentDirectory return (listToMaybeStr rest)
  r <- resolveUserStatusLine dir
  BL8.putStrLn (encode (maybe Null (Object . snd) r))
statusLine _ = (`catch` \(_ :: SomeException) -> return ()) $ do
  -- Opened BEFORE stdin is read: reading it to the end closes fd 0, and a
  -- /dev/null opened after that would BE fd 0 — which the spawn then
  -- overwrites with the command's stdin pipe before copying it to fd 2.
  devNull <- openFile "/dev/null" WriteMode
  input <- BS.getContents
  appendEventLog "statusline" "" input
  sent <- newEmptyMVar
  _ <- forkIO $ (`finally` putMVar sent ()) $ void . try' . timeout 1500000 $
         tryReply ["statusline", T.unpack (decodeUtf8With lenientDecode input)]
  let v = either (const Nothing) Just (eitherDecodeStrict input) :: Maybe Value
  nested <- lookupEnv "LEKSAH_STATUSLINE"
  here <- getCurrentDirectory
  let project = fromMaybe here $
        (T.unpack <$> (jsonText ["workspace", "project_dir"] =<< v))
        `orElse` (T.unpack <$> (jsonText ["cwd"] =<< v))
  mcmd <- if isJust nested then return Nothing else fmap fst <$> resolveUserStatusLine project
  out <- case mcmd of
    Just cmd -> runStatusLineCommand devNull cmd input
    Nothing  -> return (encodeUtf8 (defaultStatusLine v) <> "\n")
  BS.hPut stdout out
  hFlush stdout
  void $ timeout 1500000 (takeMVar sent)
  where
    try' :: IO a -> IO (Either SomeException a)
    try' = try
    orElse (Just a) _ = Just a
    orElse Nothing b  = b

-- | The user's own statusLine setting for a session in @project@ — its
-- command and the whole object — gated the way Claude Code gates it:
--
--   * @disableAllHooks: true@ in ANY settings file (managed, user, project,
--     local) means none of the user's commands run;
--   * the project's @.claude/settings.local.json@ and @.claude/settings.json@
--     count only when the project is trusted ('projectTrusted') — a status
--     line is a command, and a repository you only cloned must not get to
--     run one;
--   * then by precedence: local, shared project, user (@~/.claude/settings.json@,
--     or under @$CLAUDE_CONFIG_DIR@).
--
-- Leksah's own command is skipped wherever it turns up, so it can never end
-- up running itself.
resolveUserStatusLine :: FilePath -> IO (Maybe (String, KM.KeyMap Value))
resolveUserStatusLine project = do
  configDir <- claudeConfigDir
  let local   = project </> ".claude" </> "settings.local.json"
      shared  = project </> ".claude" </> "settings.json"
      user    = configDir </> "settings.json"
  [l, sh, u, m] <- mapM readJsonFile [local, shared, user, managedSettingsFile]
  let disabled = any (\x -> (jsonAt ["disableAllHooks"] =<< x) == Just (Bool True))
                     [l, sh, u, m]
  if disabled then return Nothing else do
    trusted <- projectTrusted project
    return . listToMaybe $ mapMaybe (>>= statusLineOf)
      ((if trusted then [l, sh] else []) <> [u])
  where
    statusLineOf sv = case jsonAt ["statusLine"] sv of
      Just (Object o)
        | Just c <- jsonText ["command"] (Object o)
        , not (T.null (T.strip c))
        , jsonText ["type"] (Object o) `elem` [Nothing, Just "command"]
        , not ("leksah-cmd" `T.isInfixOf` c && "statusline" `T.isInfixOf` c)
        -> Just (T.unpack c, o)
      _ -> Nothing
    managedSettingsFile
      | os == "darwin" = "/Library/Application Support/ClaudeCode/managed-settings.json"
      | otherwise      = "/etc/claude-code/managed-settings.json"

-- | Claude Code's config directory: @$CLAUDE_CONFIG_DIR@, else @~/.claude@.
claudeConfigDir :: IO FilePath
claudeConfigDir = lookupEnv "CLAUDE_CONFIG_DIR" >>= \case
  Just d | not (null d) -> return d
  _ -> (</> ".claude") <$> getHomeDirectory

-- | Has the user accepted Claude Code's trust dialog for @dir@ — or for a
-- directory above it, which Claude Code takes to cover everything below?
-- Read from Claude Code's global config: @$CLAUDE_CONFIG_DIR/.claude.json@
-- when that is set, else @~/.claude.json@ (@projects[dir].hasTrustDialogAccepted@).
-- Anything unreadable counts as not trusted.
projectTrusted :: FilePath -> IO Bool
projectTrusted dir = (`catch` \(_ :: SomeException) -> return False) $ do
  file <- lookupEnv "CLAUDE_CONFIG_DIR" >>= \case
    Just d | not (null d) -> return (d </> ".claude.json")
    _ -> (</> ".claude.json") <$> getHomeDirectory
  mv <- readJsonFile file
  let trustedAt d = (jsonAt ["projects", T.pack d, "hasTrustDialogAccepted"] =<< mv)
                      == Just (Bool True)
  return (any trustedAt (ancestors (dropTrailingPathSeparator dir)))
  where
    ancestors d = let p = takeDirectory d
                  in d : (if p == d || null p then [] else ancestors p)

-- | A JSON file's contents; 'Nothing' if it is missing or unreadable.
readJsonFile :: FilePath -> IO (Maybe Value)
readJsonFile f = (`catch` \(_ :: SomeException) -> return Nothing) $ do
  ex <- doesFileExist f
  if not ex then return Nothing
    else either (const Nothing) Just . eitherDecodeStrict <$> BS.readFile f

-- | Run a statusLine command as Claude Code does (@sh -c@), the JSON on its
-- stdin; what it printed.  Its stderr goes to @/dev/null@ (an error must never
-- show up as the status line — and a CLOSED fd 2 would make a write to it
-- fail, or let a file it opens land on fd 2).
--
-- It runs in its own process group, so that everything it started can be
-- stopped together: when it takes over 10s; when it has exited but something
-- it left running (@sleep 30 &@) still holds its stdout open; and when Claude
-- Code cancels us because a newer update came in (SIGTERM).  A background job
-- that does NOT hold its stdout (the usual "refresh a cache in the
-- background" trick) is left alone once the command itself has exited.
--
-- @devNull@ must be open on a descriptor above 2 (see 'statusLine').
runStatusLineCommand :: Handle -> String -> BS.ByteString -> IO BS.ByteString
runStatusLineCommand devNull cmd input = (`catch` \(_ :: SomeException) -> return "") $ do
  env0 <- getEnvironment
  (Just hin, Just hout, _, ph) <- createProcess (proc "/bin/sh" ["-c", cmd])
    { std_in = CreatePipe, std_out = CreatePipe, std_err = UseHandle devNull
    , create_group = True
    , env = Just (("LEKSAH_STATUSLINE", "1") : filter ((/= "LEKSAH_STATUSLINE") . fst) env0) }
  mpid <- getPid ph
  let stopGroup = forM_ mpid $ \pgid ->
        signalProcessGroup sigTERM (fromIntegral pgid) `catch` \(_ :: SomeException) -> return ()
  -- Cancelled by Claude Code: take the command's whole group down with us.
  forM_ [sigTERM, sigHUP, sigINT] $ \sig ->
    installHandler sig (CatchOnce (stopGroup >> exitImmediately (ExitFailure 143))) Nothing
  _ <- forkIO $ (BS.hPut hin input `catch` \(_ :: IOException) -> return ())
                  `finally` (hClose hin `catch` \(_ :: IOException) -> return ())
  chunks <- newIORef []
  eof <- newEmptyMVar
  _ <- forkIO $ (`finally` putMVar eof ()) $
    let go = do
          c <- BS.hGetSome hout 65536
          unless (BS.null c) $ atomicModifyIORef' chunks (\cs -> (c : cs, ())) >> go
    in go `catch` \(_ :: SomeException) -> return ()
  exited <- timeout 10000000 (waitForProcess ph)
  -- The command has exited: its output ends when nothing it left behind
  -- holds the pipe any more — at once, normally.
  closed <- case exited of
    Nothing -> return Nothing
    Just _  -> timeout 200000 (readMVar eof)
  when (isNothing closed) $ do
    stopGroup
    void $ timeout 200000 (readMVar eof)
  BS.concat . reverse <$> atomicModifyIORef' chunks (\cs -> (cs, cs))

-- | The line shown when the user has no status line of their own:
-- @[Opus] leksah · ctx 43%@.
defaultStatusLine :: Maybe Value -> Text
defaultStatusLine v = T.intercalate " · " $ filter (not . T.null)
  [ T.unwords $ filter (not . T.null)
      [ maybe "" (\m -> "[" <> m <> "]") (jsonText ["model", "display_name"] =<< v)
      , maybe "" (T.pack . takeFileName . T.unpack)
          (jsonText ["workspace", "current_dir"] =<< v) ]
  , case jsonAt ["context_window", "used_percentage"] =<< v of
      Just (Number n) -> "ctx " <> T.pack (show (round n :: Int)) <> "%"
      _               -> "" ]

jsonAt :: [Text] -> Value -> Maybe Value
jsonAt [] x = Just x
jsonAt (k:ks) (Object o) = KM.lookup (Key.fromText k) o >>= jsonAt ks
jsonAt _ _ = Nothing

jsonText :: [Text] -> Value -> Maybe Text
jsonText p x = case jsonAt p x of
  Just (String t) -> Just t
  _               -> Nothing

-- | The first element of a list, if any (as a String), for optional args.
listToMaybeStr :: [String] -> Maybe String
listToMaybeStr (x:_) = Just x
listToMaybeStr []    = Nothing

-- | @cwd@ + @pid=N@ + argv, NUL-separated — the request wire format.
--
-- The pid field lets leksah work out WHICH Claude session is talking to it: when
-- this process (or the @leksah-cmd mcp@ server, which a session launches) is a
-- descendant of a @claude@ process, a pane it asks leksah to open belongs to that
-- session.  It is tagged rather than positional so an older leksah — which reads
-- the second field as the verb — is the only mismatch that matters, and a newer
-- leksah still accepts an older client's untagged request unchanged.
payloadFor :: [String] -> IO BS.ByteString
payloadFor args = do
  cwd <- getCurrentDirectory
  pid <- getProcessID
  return $ BS.intercalate (BS.singleton 0)
             (map (encodeUtf8 . T.pack) (cwd : ("pid=" <> show pid) : args))

-- | Send a command whose argv fields are already exactly as intended (no extra
-- packing), streaming the reply to stdout.  Used for @js eval@ where the code is
-- one field (possibly multi-line).
send' :: [String] -> IO ()
send' args = do
  path <- cmdSocketPath
  exists <- doesFileExist path
  unless exists (noSocket path)
  payload <- payloadFor args
  runClient path payload `catch` \(e :: IOException) -> do
    hPutStrLn stderr $ "leksah-cmd: could not talk to leksah: " <> show e
    exitFailure

send :: [String] -> IO ()
send = send'

noSocket :: FilePath -> IO ()
noSocket path = do
  hPutStrLn stderr $ "leksah-cmd: no control socket at " <> path
                     <> "\n(is leksah running? start it with ./leksah-nix.sh ghc914 wkwebview)"
  exitFailure

runClient :: FilePath -> BS.ByteString -> IO ()
runClient path payload = do
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix path)
  sendAll sock payload
  shutdown sock ShutdownSend   -- signal EOF so the server starts handling
  let drain = do
        chunk <- recv sock 65536
        if BS.null chunk then return () else BS.hPut stdout chunk >> drain
  drain
  close sock

-- | Try one command and collect its reply; 'Nothing' if we couldn't connect
-- (socket missing or no listener) — used for readiness polling.
-- | @agent describe@ \/ @agent done@: to leksah as usual; with no leksah
-- answering here, onto this machine's event log as a command for whichever
-- leksah reads it, under the session this was run from (found by walking up
-- this process's parents to a running Claude session).
agentOffline :: String -> [String] -> IO ()
agentOffline verb rest = replyOrLog ("agent" : verb : rest) >>= \case
  Right t -> T.putStr t
  Left _  -> cmdSocketPath >>= noSocket

-- | The agent verbs kept on the event log when no leksah answers here.
loggableVerbs :: [String]
loggableVerbs = ["describe", "done", "send"]

-- | One request to leksah.  With none answering on this machine, an agent's
-- describe \/ done \/ send goes onto the machine's event log instead, as a
-- command for whichever leksah acts on it (one showing this machine from
-- elsewhere, or this one when it is back — "IDE.Web.RemoteAgents", and for
-- a send "IDE.Web.AgentMail"), under the session this was run from (found by
-- walking up this process's parents to a running Claude session).  'Left'
-- when there is no leksah and nothing could be logged.
replyOrLog :: [String] -> IO (Either Text Text)
replyOrLog args = tryReplyE args >>= \case
  Right t     -> return (Right t)
  -- (it reached leksah: done or not, it must not be done twice)
  Left False  -> return (Left "leksah took the request but its answer was lost; \
                              \not repeated (it may have been done)")
  Left True   -> case args of
    ("agent" : verb : rest) | verb `elem` loggableVerbs -> ownClaudeSession >>= \case
      Nothing -> return (Left noLeksah)
      Just sid -> do
        -- (a message goes to an agent known by its session id — a name
        -- this machine knows is turned into its id; anything else is a
        -- typo or an agent that does not exist)
        target <- case (verb, rest) of
          ("send", who : _) -> Just <$> resolveOffline (T.pack who)
          _                 -> return Nothing
        case target of
          Just Nothing -> return . Left $
            "there is no agent " <> T.pack (concat (take 1 rest)) <> " known here, and no leksah \
            \is running to look further (an agent on another machine is reached by \
            \its session id)"
          _ -> do
            let rest' = case target of
                  Just (Just t) -> T.unpack t : drop 1 rest
                  _             -> rest
            appendEventLog "command" (T.pack verb) . BL.toStrict . encode $
              object [ "session_id" .= sid, "args" .= map T.pack rest' ]
            return . Right $ case (verb, rest') of
              ("send", who : _) -> "No leksah is running on this machine; the message is queued \
                                   \for the leksah that can reach " <> T.pack who <> ".\n"
              _ -> "No leksah is running on this machine; recorded for the leksah \
                   \that shows it to pick up.\n"
    _ -> return (Left noLeksah)
  where
    -- A session id (or a prefix of one) stays as it is; a name is looked up
    -- in this machine's name store.
    resolveOffline who
      | T.length who >= 6, T.all (\c -> isHexDigit c || c == '-') who = return (Just who)
      | otherwise = (`catch` \(_ :: SomeException) -> return Nothing) $ do
          home <- getHomeDirectory
          bytes <- BS.readFile (home </> ".leksah-0.17" </> "agent-names.json")
          return $ listToMaybe
            [ Key.toText s' | Just (Object names) <- [decodeStrict bytes :: Maybe Value]
                 , (s', Object o) <- KM.toList names
                 , Just (String n) <- [KM.lookup "name" o]
                 , T.toLower n == T.toLower who ]
    noLeksah = "leksah is not running (no control socket answered)"

-- | The running Claude session this process was started from: the nearest
-- ancestor with a @~\/.claude\/sessions\/PID.json@.
ownClaudeSession :: IO (Maybe Text)
ownClaudeSession = (`catch` \(_ :: SomeException) -> return Nothing) $ do
  home <- getHomeDirectory
  me <- getProcessID
  let go :: Int -> Int -> IO (Maybe Text)
      go 0 _ = return Nothing
      go n p | p <= 1 = return Nothing
             | otherwise = do
        let f = home </> ".claude" </> "sessions" </> (show p <> ".json")
        ex <- doesFileExist f
        found <- if not ex then return Nothing else do
          bytes <- BS.readFile f
          return $ case decodeStrict bytes of
            Just (Object o) | Just (String sid) <- KM.lookup "sessionId" o -> Just sid
            _ -> Nothing
        case found of
          Just sid -> return (Just sid)
          Nothing -> do
            (_, out, _) <- readProcessWithExitCode "ps" ["-o", "ppid=", "-p", show p] ""
            maybe (return Nothing) (go (n - 1)) (readMaybe (dropWhile isSpace out))
  go 20 (fromIntegral me)

-- | Append one event to this machine's @~\/.leksah\/agent-events.jsonl@: what
-- an agent's hooks (and status line) told leksah, kept where a leksah on
-- ANOTHER machine that shows this one can read it ("IDE.Web.RemoteAgents") —
-- and so that nothing is lost while no leksah runs here.  One line each, the
-- payload shrunk to what the recorders read (long strings cut short), so
-- every line is one small @write@ and concurrent hooks cannot interleave.
-- Rotated (to @.1@) past 4MB.  Never fails.  (A command line must match what
-- the library writes for the same purpose: @IDE.Web.AgentMail.logCommand@.)
-- | A Codex or agy hook (or agy's title command) onto the event log, after
-- the leksah here had its chance to answer.  Codex and agy keep no record
-- of their running sessions — leksah keeps one for them — so when no leksah
-- answered, the line carries what a leksah ELSEWHERE needs to keep it from
-- this log ("IDE.Web.RemoteAgents" reads a shared host's): @offline@, the
-- hook's arguments (the CLI and the launch token) and the CLI's process
-- (@cliPid@).  A title report is logged only then: several come with every
-- change of state, and a leksah that answered has used it.  A SessionStart
-- no leksah answered is briefed from the note the launch left for it
-- ('cliBriefing').
cliHookLogged :: String -> String -> [String] -> BS.ByteString -> Bool -> IO ()
cliHookLogged cli ev rest input answered = (`catch` \(_ :: SomeException) -> return ()) $
  if answered
    then when (ev /= "Title") $ appendEventLog "hook" (T.pack ev) input
    else do
      cliProc <- cliProcessOf cli (listToMaybe (drop 2 rest) >>= readMaybe)
      appendEventLogWith ([ "offline" .= True, "args" .= map T.pack rest ]
                          <> concat [ [ "cliPid" .= p, "cliArgs" .= T.pack a ] | Just (p, a) <- [cliProc] ])
                         "hook" (T.pack ev) input
      when (ev == "SessionStart") $ cliBriefing cli (listToMaybe (drop 1 rest))

-- | The CLI process a hook runs under, and its command line: @hint@ (the
-- hook script's @$PPID@) when that is the CLI, else the nearest ancestor of
-- this process that is.  (The command line says whether it is an agent at
-- all — not @codex exec@, @agy -p@.)
cliProcessOf :: String -> Maybe Int -> IO (Maybe (Int, String))
cliProcessOf cli hint = (`catch` \(_ :: SomeException) -> return Nothing) $ do
  out <- readProcess "ps" ["-Ao", "pid=,ppid=,args="] ""
  me <- fromIntegral <$> getProcessID
  let procs = [ (p, (q, unwords as)) | l <- lines out, (pT : qT : as@(_ : _)) <- [words l]
                                     , Just p <- [readMaybe pT], Just q <- [readMaybe qT] ]
      isCli a = let b = takeFileName (takeWhile (/= ' ') a) in case cli of
        "codex" -> "codex" `isPrefixOf` b || ".codex" `isPrefixOf` b
        _       -> b `elem` ["agy", "antigravity"] || ".agy" `isPrefixOf` b
      up :: Int -> Int -> Maybe (Int, String)
      up 0 _ = Nothing
      up n p = case lookup p procs of
        Just (q, a) | isCli a   -> Just (p, a)
                    | q > 1     -> up (n - 1) q
        _ -> Nothing
  return (maybe Nothing (up 1) hint `orElse` up 16 me)
  where orElse a b = maybe b Just a

-- | The briefing a launch left for its session (@~\/.leksah\/briefings\/TOKEN.txt@
-- — what a leksah answering SessionStart would have said: the agent's name,
-- who started it), printed as the CLI takes SessionStart's output: plain
-- text for Codex, @injectSteps@ for agy.  Kept, for a later @/clear@.
cliBriefing :: String -> Maybe String -> IO ()
cliBriefing cli mtoken = forM_ (mfilter (not . null) mtoken) $ \token -> do
  home <- getHomeDirectory
  let f = home </> ".leksah" </> "briefings" </> (token <> ".txt")
  ex <- doesFileExist f
  when (ex && all (\c -> isHexDigit c || c == '-') token) $ do
    note <- T.readFile f
    if cli == "codex" then T.putStr note
      else BL8.putStrLn . encode $ object
        [ "injectSteps" .= [ object [ "systemMessage" .= object [ "systemMessage" .= note ] ] ] ]

appendEventLog :: Text -> Text -> BS.ByteString -> IO ()
appendEventLog = appendEventLogWith []

appendEventLogWith :: [(Key, Value)] -> Text -> Text -> BS.ByteString -> IO ()
appendEventLogWith extra kind ev payload = (`catch` \(_ :: SomeException) -> return ()) $ do
  home <- getHomeDirectory
  let dir = home </> ".leksah"
      f   = dir </> "agent-events.jsonl"
  createDirectoryIfMissing True dir
  big <- (`catch` \(_ :: SomeException) -> return False) $ (> 4000000) <$> getFileSize f
  when big $ renameFile f (f <> ".1") `catch` \(_ :: SomeException) -> return ()
  t <- getPOSIXTime
  -- (A command is kept whole: its --html or --bio IS the content.)
  let v = maybe (String (decodeUtf8With lenientDecode payload))
                (if kind == "command" then id else shrink)
            (decodeStrict payload :: Maybe Value)
      line = BL.toStrict (encode (object
               ([ "t" .= (realToFrac t :: Double), "kind" .= kind, "event" .= ev
                , "payload" .= v ] <> extra))) <> "\n"
  BS.appendFile f line
  where
    shrink (String x) | T.length x > 300 = String (T.take 300 x)
    shrink (Object o) = Object (fmap shrink o)
    shrink (Array a)  = Array (fmap shrink (if length a > 50 then mempty else a))
    shrink x          = x

tryReply :: [String] -> IO (Maybe Text)
tryReply args = either (const Nothing) Just <$> tryReplyE args

-- | 'tryReply', saying how it failed: @Left True@ — no leksah reached (no
-- socket, or nothing listening on it), so the request was not acted on;
-- @Left False@ — the request went, but its answer did not come back, so it
-- may have been acted on (and must not be logged to be done again).
tryReplyE :: [String] -> IO (Either Bool Text)
tryReplyE args = do
  path <- cmdSocketPath
  exists <- doesFileExist path
  if not exists then return (Left True) else do
    payload <- payloadFor args
    sock <- socket AF_UNIX Stream defaultProtocol
    c <- try (connect sock (SockAddrUnix path)) :: IO (Either IOException ())
    case c of
      Left _ -> close sock >> return (Left True)
      Right () -> do
        r <- try (collect sock payload `finally` close sock) :: IO (Either IOException BS.ByteString)
        return $ either (const (Left False)) (Right . decodeUtf8With lenientDecode) r
  where
    collect sock payload = do
      sendAll sock payload
      shutdown sock ShutdownSend
      let go acc = do
            chunk <- recv sock 65536
            if BS.null chunk then return (BS.concat (reverse acc)) else go (chunk : acc)
      go []

-- | The value of the first of @names@ present in @args@, as an @Int@.
intArg :: [String] -> [String] -> Maybe Int
intArg names args = listToMaybe
  [ n | (f, v) <- zip args (drop 1 args), f `elem` names, Just n <- [readMaybe v] ]

-- | Block until forked agent @sid@ stops working, then print its status.
--
-- What "stops working" means, in the order the states are believed:
-- @waiting@ (blocked on an approval prompt) ends the wait at once — only a human
-- can clear that, and the caller needs telling; @gone@ means it has exited;
-- @idle@ means it finished its turn.  An @idle@/@gone@ reading in the first ~30s
-- is NOT taken as "finished", because a child that has only just been launched
-- has not written its session file yet, and one that has written it may not have
-- picked up its prompt — waiting on a not-yet-started agent would otherwise
-- return instantly with nothing done.
agentWait :: Text -> Int -> IO ()
agentWait sid secs = go (max 3 (secs `div` 2)) (0 :: Int) False
  where
    grace = 15  -- polls (≈30s) before a quiet agent counts as finished

    go 0 _ _ = do
      T.putStrLn $ "agent wait: still working after " <> T.pack (show secs)
                   <> "s — giving up on waiting (it keeps going)."
      statusOut
      exitFailure
    go n quiet started = do
      st <- state
      case st of
        "unreachable" -> do
          T.putStrLn "agent wait: leksah is not answering."
          exitFailure
        "waiting" -> finish "It is blocked on an approval prompt — it needs a human."
        "busy"    -> tick 0 True
        "shell"   -> tick 0 True
        "gone" | started  -> finish "It has exited."
        -- "starting" means its pane is up but the CLI never registered the
        -- session; waiting longer won't fix that (see `agent status`).
        "starting" | quiet > grace -> finish "It has not started."
        _ | started       -> finish "It has finished its turn."
          | quiet > grace -> finish ("It never started working (state " <> st <> ").")
          | otherwise     -> tick (quiet + 1) started
      where
        tick q s = threadDelay 2000000 >> go (n - 1) q s

    finish msg = T.putStrLn msg >> statusOut

    -- The state word, or "unreachable" when leksah didn't answer.
    state = maybe "unreachable" (firstField . firstLine) <$> tryReply args
    args = ["agent", "status", T.unpack sid]
    firstLine  = T.takeWhile (/= '\n')
    firstField = T.strip . T.takeWhile (/= '\t')

    statusOut = do
      tryReply args >>= mapM_ (T.putStr . ensureNl)
      T.putStrLn $ "Read what it said with: leksah-cmd agent read " <> sid
    ensureNl t | "\n" `T.isSuffixOf` t = t
               | otherwise             = t <> "\n"

-- | Is the UI up right now?  (A @ping@ that returns "ok".)
pingOnce :: IO Bool
pingOnce = maybe False (T.isInfixOf "ok") <$> tryReply ["ping"]

-- | Poll @ping@ every 0.5 s until it succeeds or @secs@ elapse.
waitUp :: Int -> IO Bool
waitUp secs = go (max 1 (secs * 2))
  where
    go 0 = pingOnce
    go n = pingOnce >>= \case
      True  -> return True
      False -> threadDelay 500000 >> go (n - 1)

-- | Readiness that actually means the UI is up.  A bare @ping@ is not enough
-- after a (re)start: @startCmdServer@ rebinds the control socket during
-- @newIDE@, BEFORE the window's page is built, so ping answers while the DOM is
-- still empty (or, on the ghci reload path, while the recreated window hasn't
-- appeared yet).  So: wait for the socket, THEN poll a window's live JS context
-- until its DOM has actually been built (mirrors leksah.sh --ghci's DOM gate).
-- @js eval@ replies one number per window; any window past the threshold means a
-- real page is up.  No live context replies with no number → keep waiting.
waitUiReady :: Int -> IO Bool
waitUiReady secs = do
  up <- waitUp secs
  if not up then return False else do
    dom <- domReady (max 1 (secs * 2))
    -- …and then require a LIVE heartbeat.  A wedged frame thread still
    -- answers the socket and still evaluates JS against an already-built DOM,
    -- so without this a hung instance reports itself ready (and every later
    -- command then hangs instead).  `ping` reports the age of the last
    -- frame-thread beat; anything under 20s means the event network is running.
    if not dom then return False else beatFresh (max 1 (secs * 2))
  where
    beatFresh :: Int -> IO Bool
    beatFresh 0 = beatOk
    beatFresh n = beatOk >>= \case
      True  -> return True
      False -> threadDelay 500000 >> beatFresh (n - 1)
    beatOk = do
      r <- tryReply ["ping"]
      return $ case r of
        Nothing -> False
        Just t  -> case T.stripPrefix "beat=" (snd (T.breakOn "beat=" (T.strip t))) of
          Nothing   -> False   -- "ok building": no frame thread has run yet
          Just rest -> case readMaybe (T.unpack (T.takeWhile isDigit rest)) of
            Just (age :: Int) -> age < 20
            Nothing           -> False
    domReady :: Int -> IO Bool
    domReady 0 = domOk
    domReady n = domOk >>= \case
      True  -> return True
      False -> threadDelay 500000 >> domReady (n - 1)
    domOk = do
      r <- tryReply ["js", "eval", "document.querySelectorAll('*').length"]
      return $ case r of
        Nothing -> False
        Just t  -> any (> 500) [ n | w <- words (map keepDigit (T.unpack t))
                                   , Just n <- [readMaybe w :: Maybe Int] ]
    keepDigit c = if isDigit c then c else ' '

-- | For @restart --wait@: first wait for the running instance to go DOWN (up to
-- ~20 s), so a ping can't match the old instance before it exits, then wait for
-- the new one to come UP.
waitDownThenUp :: Int -> IO Bool
waitDownThenUp secs = downThen (40 :: Int)
  where
    downThen 0 = waitUp secs   -- never saw it go down; just wait for up
    downThen n = pingOnce >>= \case
      False -> waitUp secs
      True  -> threadDelay 500000 >> downThen (n - 1)

-- ghci-mode driving -----------------------------------------------------------
--
-- `leksah.sh --ghci` runs the app INTERPRETED in a cabal multi-repl inside a
-- tmux pane (socket + pane id in ~/.leksah/ghci-pane…, output piped to
-- ~/.leksah/ghci….log).  The repl prompt is only available while the app's run
-- loop is stopped, so driving it is: ask the instance to stop over the control
-- socket, wait for the prompt in the pane, type at it with send-keys, and read
-- the results from the pipe-pane log — everything before an echoed nonce line
-- is the command's complete output (the ffcabal fence pattern).

-- | "ghci" for a `leksah.sh --ghci` instance, "binary" for a compiled one,
-- 'Nothing' when nothing answers the control socket.
instanceMode :: IO (Maybe String)
instanceMode = tryReply ["mode"] >>= \case
  Just t | "ghci" `T.isPrefixOf` T.strip t -> return (Just "ghci")
         | otherwise                       -> return (Just "binary")
  Nothing -> return Nothing

data GhciPane = GhciPane { gpSock :: String, gpPane :: String }

ghciFile :: String -> IO FilePath
ghciFile base = do
  home <- getHomeDirectory
  tag  <- instanceTag
  return $ home </> ".leksah" </> (base <> tag)

readGhciPane :: IO (Maybe GhciPane)
readGhciPane = do
  p <- ghciFile "ghci-pane"
  exists <- doesFileExist p
  if not exists then return Nothing else do
    ws <- words <$> readFile p
    return $ case ws of
      (sock:pane:_) -> Just (GhciPane sock pane)
      _             -> Nothing

withGhciPane :: (GhciPane -> IO ()) -> IO ()
withGhciPane act = readGhciPane >>= \case
  Just gp -> act gp
  Nothing -> failWith "no ghci session found (~/.leksah/ghci-pane…) — start one with ./leksah.sh --ghci GHCVER"

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("leksah-cmd: " <> msg) >> exitFailure >> error "unreachable"

tmuxOut :: GhciPane -> [String] -> IO String
tmuxOut gp args = readProcess "tmux" (["-L", gpSock gp] <> args) ""

-- | Type one line at the ghci prompt (literal text, then Enter).
tmuxSendLine :: GhciPane -> String -> IO ()
tmuxSendLine gp s = do
  void $ tmuxOut gp ["send-keys", "-t", gpPane gp, "-l", s]
  void $ tmuxOut gp ["send-keys", "-t", gpPane gp, "Enter"]

-- | The pane's last non-blank visible line ("" if the pane is unreachable).
paneLastLine :: GhciPane -> IO String
paneLastLine gp = do
  r <- try (tmuxOut gp ["capture-pane", "-p", "-t", gpPane gp])
       :: IO (Either SomeException String)
  return $ case r of
    Left _    -> ""
    Right out -> case filter (not . all isSpace) (lines out) of
      [] -> ""
      ls -> last ls

-- | Is this visible line the (idle) ghci prompt?
atPrompt :: String -> Bool
atPrompt l = "ghci>" `T.isSuffixOf` T.pack (dropWhileEnd isSpace l)

-- | Poll the pane until the idle prompt shows (the app has stopped / the load
-- finished), up to @secs@.
waitForPrompt :: GhciPane -> Int -> IO Bool
waitForPrompt gp secs = go (max 1 (secs * 2))
  where
    go :: Int -> IO Bool
    go 0 = atPrompt <$> paneLastLine gp
    go n = paneLastLine gp >>= \l ->
      if atPrompt l then return True else threadDelay 500000 >> go (n - 1)

-- | The pane's RENDERED contents (with scrollback), one clean line each.  We
-- read the rendered screen, not the raw pipe-pane log: haskeline's cursor/
-- keypad control sequences glue a prompt's echoed input to its output on one
-- physical byte-stream line, so the raw log can't be split on our fence
-- markers — but tmux's rendered capture lays each logical line out cleanly.
-- @-J@ rejoins wrapped long lines; @-S -100000@ pulls the whole scrollback
-- (leksah.sh raises the session's history-limit to match).
capturePane :: GhciPane -> IO [String]
capturePane gp = do
  r <- try (tmuxOut gp ["capture-pane", "-p", "-J", "-S", "-100000", "-t", gpPane gp])
       :: IO (Either SomeException String)
  return $ map (filter (/= '\r')) (lines (either (const "") id r))

-- | Output fences bracketing one eval.  We @:!echo@ each marker; because the
-- echoed *command* keeps the quote-split spelling (@BEGIN""_@) while the shell
-- prints the joined form (@BEGIN_@), only the real echoed output matches a
-- marker exactly — the command echo never does.  The pid suffix makes the
-- markers unique per invocation, so a poll never matches a *previous* run's
-- begin/end pair still sitting in the pane scrollback.
data Fence = Fence { fBeginOut, fBeginCmd, fEndOut, fEndCmd :: String }

mkFence :: IO Fence
mkFence = do
  t <- show <$> getProcessID
  return Fence
    { fBeginOut = "LEKSAH_CMD_BEGIN_"     <> t
    , fBeginCmd = "LEKSAH_CMD_BEGIN\"\"_" <> t
    , fEndOut   = "LEKSAH_CMD_END_"       <> t
    , fEndCmd   = "LEKSAH_CMD_END\"\"_"   <> t
    }

-- | The lines strictly between this fence's begin marker and the first end
-- marker after it.  'Nothing' until both are present in that order (the eval is
-- still running / its output hasn't landed yet).
--
-- Markers are matched as SUBSTRINGS, not whole lines.  @hs eval@ only
-- *suspends* the app's run loop (@ghci-stop --keep-windows@); it does NOT stop
-- leksah's background threads (loggers, the resync/heartbeat timers, reflex
-- frame threads), which keep writing to the pane while the eval runs.  A
-- concurrent write can land with no newline before a marker's echoed output, so
-- the marker ends up glued to a log line, e.g.
-- @LEK 08:22:31 [win 1] resync … LEKSAH_CMD_END_1234@.  A whole-line match
-- misses that and 'pollFence' then blocks for its full timeout — the UI stays
-- frozen ("locked up") the whole time.  Infix matching still can't false-match
-- the *command* echo (@:!echo …END""_1234@) because the @END""_@/@END_@
-- quote-split spelling means the command never contains the marker substring;
-- only real marker output does.  The glued boundary lines are excluded (we take
-- the lines strictly between), so a log fragment stuck to a marker is dropped.
fenceWindow :: Fence -> [String] -> Maybe [String]
fenceWindow f ls =
  case reverse [i | (i, l) <- idx, fBeginOut f `isInfixOf` l] of
    []      -> Nothing
    (b : _) -> case [e | (e, l) <- idx, e > b, fEndOut f `isInfixOf` l] of
                 []      -> Nothing
                 (e : _) -> Just (take (e - b - 1) (drop (b + 1) ls))
  where idx = zip [0 :: Int ..] ls

-- | Poll the rendered pane until this fence's begin/end pair appears; return the
-- lines between them (the fenced commands' output).
pollFence :: GhciPane -> Fence -> Int -> IO [String]
pollFence gp f secs = go (max 1 (secs * 4))
  where
    go :: Int -> IO [String]
    go 0 = do
      hPutStrLn stderr "leksah-cmd: timed out waiting for the ghci output fence; partial output follows."
      fromMaybe [] . fenceWindow f <$> capturePane gp
    go n = fenceWindow f <$> capturePane gp >>= \case
      -- The marker appeared, but this frame can catch haskeline mid-redraw: an
      -- unstripped input echo, or a command echo glued/overwritten into the
      -- output line (a wrap-boundary race — intermittent).  Once the END marker
      -- is printed the fenced region is immutable, so re-capture until two
      -- consecutive windows agree (the settled frame is always clean) rather
      -- than trusting a single delayed shot.
      Just w  -> settle w (8 :: Int)
      Nothing -> threadDelay 250000 >> go (n - 1)
    settle prev 0 = return prev
    settle prev k = do
      threadDelay 200000
      cur <- fromMaybe prev . fenceWindow f <$> capturePane gp
      if cur == prev then return cur else settle cur (k - 1)

-- | Type the code at the prompt (multi-line code goes inside @:{@ … @:}@);
-- returns the physical lines sent, so echoes can be filtered from the output.
sendCode :: GhciPane -> String -> IO [String]
sendCode gp code = case lines code of
  [l] -> tmuxSendLine gp l >> return [l]
  lns -> do
    let wrapped = [":{"] <> lns <> [":}"]
    mapM_ (tmuxSendLine gp) wrapped
    return wrapped

-- | Extract command output from the rendered pane lines, stripping the echoes
-- of what we typed.  haskeline (even under TERM=dumb on some GHCs) redraws a
-- prompt so a command echo is GLUED to the previous command's output on one
-- line (e.g. @:!echo …END…65536@).  So don't just drop whole echo lines —
-- strip a leading prompt marker and then a leading typed-command prefix from
-- each line, leaving whatever output was glued after it; lines that are pure
-- output pass through unchanged, and lines that were nothing but an echo become
-- empty and drop out.  @typed@ is every command we sent (code + fences).
--
-- The stripping runs to a FIXPOINT: send-keys' own keystroke echo and ghci's
-- prompt re-echo can both land on one line in either order (seen in the raw
-- byte stream as @[1..40]ghci> [1..40]@ — the typed command, then the prompt,
-- then the command again), so a single prompt-then-command pass leaves a stray
-- @ghci> [1..40]@.  Repeating until nothing more strips clears it.
filterEcho :: [String] -> [String] -> [String]
filterEcho typed = filter (not . null) . map clean
  where
    cmds  = sortBy (flip (comparing length)) typed   -- longest first: exact echo
    -- Only strip command echoes from lines that carry a PROMPT — those are the
    -- echo lines (a prompt, possibly with a glued keystroke echo before it and
    -- trailing output after).  A prompt-less line is pure output: keep it
    -- verbatim, so a result whose printed form equals the typed text (@42@,
    -- @"hi"@) is not mistaken for the echo and eaten.
    clean l | hasPrompt l = trim (fixstrip (dropWhile isSpace l))
            | otherwise   = trim l
    hasPrompt l = any (`isInfixOf` l) ["ghci>", "ghci|"]
    fixstrip s = let s' = dropWhile isSpace (stripCmd (stripPrompt s))
                 in if s' == s then s else fixstrip s'
    stripPrompt s = firstStrip s ["ghci> ", "ghci| ", "ghci>", "ghci|"]
    stripCmd s    = firstStrip s cmds
    firstStrip s xs = fromMaybe s (listToMaybe [ r | x <- xs, Just r <- [stripPrefix x s] ])
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | @hs eval CODE@: evaluate Haskell at the ghci prompt.  If the app is
-- running, suspend its run loop first (UI freezes) and queue a resume right
-- after the fence, so the UI thaws the moment the eval completes.
hsEval :: String -> IO ()
hsEval code = withGhciPane $ \gp -> do
  f <- mkFence
  lastLn <- paneLastLine gp
  suspended <-
    if atPrompt lastLn
      then return False
      else instanceMode >>= \case
        Just "ghci" -> do
          r <- tryReply ["ghci-stop", "--keep-windows"]
          case r of
            Nothing -> failWith "could not reach the instance to suspend it"
            Just _  -> do
              ok <- waitForPrompt gp 30
              unless ok $ failWith "timed out waiting for the ghci prompt after suspending the app"
              return True
        Just _  -> failWith "the running instance is a compiled binary — hs eval needs a leksah.sh --ghci session"
        Nothing -> failWith "the ghci pane shows no prompt and the control socket isn't answering (still loading, or wedged?)"
  tmuxSendLine gp (":!echo " <> fBeginCmd f)
  sent <- sendCode gp code
  tmuxSendLine gp (":!echo " <> fEndCmd f)
  -- Capture the output while the app is still cleanly suspended (a stable
  -- prompt renders reliably); resume only AFTER, so the resume/fence command
  -- echoes never contaminate the captured window.
  out <- pollFence gp f 600
  when suspended $ tmuxSendLine gp "IDE.Web.MacGlue.resumeApp"
  -- send-keys' keystroke echo can interleave a fence command INTO an output
  -- line at the byte level (raw stream shows @[1,2:!echo …END""_NNN,3,4,…]@ —
  -- inserted, not overwriting, so every real char survives).  Those command
  -- echoes are unique (pid + the @""@ split), so remove them as infixes; then
  -- filterEcho clears own-line echoes and dropLeksahTrace clears LEK lines.
  let fenceCmds = [":!echo " <> fBeginCmd f, ":!echo " <> fEndCmd f]
      noise     = sent <> fenceCmds
      cleaned   = dropLeksahTrace
                . filter (not . null)
                . map (removeInfixes (fenceCmds <> [fBeginCmd f, fEndCmd f]))
                . filterEcho noise
                $ out
  mapM_ putStrLn cleaned

-- | Delete every occurrence of any of @subs@ from a line, then trim.  Used to
-- excise fence command echoes that haskeline interleaved into an output line.
removeInfixes :: [String] -> String -> String
removeInfixes subs = trim . go
  where
    go [] = []
    go s  = case [ drop (length sub) s | sub <- subs, sub `isPrefixOf` s ] of
              (rest : _) -> go rest
              []         -> head s : go (tail s)
    trim = dropWhileEnd isSpace . dropWhile isSpace

-- | Drop leksah's own @LEK …@ trace/heartbeat lines from an eval's output.
-- @hs eval@ only suspends the run loop (@--keep-windows@), so leksah's
-- diagnostic threads (@logMutation@, @wlog@ — see IDE.Web.Main)
-- keep writing to the pane's stderr and interleave with the eval result.  Those
-- traces are wanted everywhere else (freeze debugging), just not in a result;
-- a @Show@ value never starts @LEK @ + a digit, so this can't eat real output.
dropLeksahTrace :: [String] -> [String]
dropLeksahTrace = filter (not . isTrace)
  where isTrace l = case dropWhile isSpace l of
          ('L':'E':'K':' ':c:_) -> isDigit c
          _                     -> False

-- | The saved @:main@ line (leksah.sh --ghci wrote it with the LEKSAH_ARGS it
-- was given), or a plain @:main@.
readGhciMainLine :: IO String
readGhciMainLine = do
  p <- ghciFile "ghci-main"
  exists <- doesFileExist p
  if not exists then return ":main" else do
    l <- dropWhileEnd isSpace <$> readFile p
    return $ if ":main" `isPrefixOf` l then l else ":main"

-- | The ghci-mode restart: full teardown to the prompt, optionally @:reload@
-- (checking its Ok/Failed verdict), then @:main@ and wait for the UI.
ghciReloadRestart :: Bool -> IO ()
ghciReloadRestart doReload = withGhciPane $ \gp -> do
  lastLn <- paneLastLine gp
  unless (atPrompt lastLn) $ do
    r <- tryReply ["ghci-stop"]
    case r of
      Nothing -> failWith "instance not answering and the ghci pane is not at a prompt"
      Just _  -> return ()
    putStr "Stopping leksah (teardown to the ghci prompt)… " >> hFlush stdout
    ok <- waitForPrompt gp 60
    putStrLn (if ok then "done." else "TIMED OUT.")
    unless ok exitFailure
  when doReload $ do
    f <- mkFence
    tmuxSendLine gp (":!echo " <> fBeginCmd f)
    tmuxSendLine gp ":reload"
    tmuxSendLine gp (":!echo " <> fEndCmd f)
    out <- pollFence gp f 1800
    let lns = filterEcho [":reload", ":!echo " <> fBeginCmd f, ":!echo " <> fEndCmd f] out
    mapM_ putStrLn lns
    case reloadVerdict lns of
      Just True  -> return ()
      Just False -> failWith ":reload FAILED — fix the errors and run rebuild-self again (the prompt is waiting)"
      Nothing    -> hPutStrLn stderr "leksah-cmd: no Ok/Failed verdict found in the :reload output — starting anyway."
  mainLine <- readGhciMainLine
  -- Multi-repl scope: `:main` needs `main` in scope; idempotent, so always.
  tmuxSendLine gp ":module + Main"
  tmuxSendLine gp mainLine
  putStr "Starting leksah (:main)… " >> hFlush stdout
  ok <- waitUiReady 300
  putStrLn (if ok then "ready." else "TIMED OUT waiting for the UI.")
  unless ok exitFailure

-- | The last "Ok, N modules loaded." / "Failed, N modules loaded." line wins
-- (the ffcabal lastVerdict pattern).
reloadVerdict :: [String] -> Maybe Bool
reloadVerdict lns = case [v | l <- lns, Just v <- [verdictOf (dropWhile isSpace l)]] of
  [] -> Nothing
  vs -> Just (last vs)
  where verdictOf l | "Ok," `isPrefixOf` l && "loaded" `T.isInfixOf` T.pack l     = Just True
                    | "Failed," `isPrefixOf` l && "loaded" `T.isInfixOf` T.pack l = Just False
                    | otherwise                                                   = Nothing

--------------------------------------------------------------------------------
-- MCP: leksah as a tool surface for Claude Code sessions.
--
-- @leksah-cmd mcp@ speaks the Model Context Protocol over stdio (one JSON-RPC
-- message per line) and proxies each tool call to the running leksah's control
-- socket — the same one-shot request/reply every other subcommand uses.  It is
-- registered with @claude@ via @~/.leksah/mcp.json@ (written by leksah when it
-- launches a session, with @--mcp-config@ pointing here), so agents can ask the
-- IDE for diagnostics instead of grepping build logs, open files, trigger
-- builds, read the user's selection, and take UI screenshots.

-- | One tool definition for @tools/list@.
mcpTool :: Text -> Text -> [(Text, Text, Text)] -> [Text] -> Value
mcpTool name desc props req = object
  [ "name" .= name
  , "description" .= desc
  , "inputSchema" .= object
      [ "type" .= ("object" :: Text)
      , "properties" .= object
          [ Key.fromText k .= object
              [ "type" .= ty, "description" .= d ]
          | (k, ty, d) <- props ]
      , "required" .= req
      ]
  ]

mcpTools :: [Value]
mcpTools =
  [ mcpTool "diagnostics"
      "Current compiler and language-server errors/warnings in the Leksah IDE \
      \(the Errors pane), scoped to the active project. The IDE's language \
      \servers keep this current as files are edited and saved — usually much \
      \faster than running a build yourself."
      [ ("file", "string", "Only diagnostics for this file (absolute or relative path)")
      , ("all",  "boolean", "Include every project in the workspace, not just the active one") ] []
  , mcpTool "open_file"
      "Open (or reveal) a file in the Leksah editor, so the user is looking at \
      \what you are talking about."
      [ ("file", "string", "The file to open (absolute or relative path)") ] ["file"]
  , mcpTool "active_selection"
      "The file open in the Leksah editor the user last focused, plus the \
      \1-based start/end lines of their selection (tab-separated) — what the \
      \user means by 'this' or 'here'."
      [] []
  , mcpTool "build"
      "Start a build of the IDE's active target (like the user pressing Build). \
      \Asynchronous: the output lands in the IDE; call the diagnostics tool \
      \afterwards to see the result."
      [] []
  , mcpTool "hover"
      "Type signature and documentation at a position, from the IDE's live \
      \language server (plus the file's diagnostics summary) — like hovering \
      \in the editor."
      [ ("file", "string", "The file (absolute or relative path)")
      , ("line", "number", "1-based line")
      , ("column", "number", "1-based column") ] ["file", "line"]
  , mcpTool "screenshot"
      "Capture a Leksah IDE window to a PNG and return its path (read the \
      \image from that path to see the UI). Defaults to the ACTIVE window, \
      \which is where dialogs open; pass window to photograph another one."
      [ ("window", "number", "OS window id (default: the active window)") ] []
  , mcpTool "fork_agent"
      "Start ANOTHER Claude Code agent in a terminal pane beside your own, in \
      \this IDE, and return its session id. By default it is a fork of your \
      \conversation, so it starts already knowing everything you know — no \
      \briefing needed. Unlike your own Task subagents it is a real session: \
      \visible to the user, able to ask them things, and it outlives your turn. \
      \It reports back by sending you a message when it finishes; you can also \
      \poll it with read_agent, or `leksah-cmd agent wait <id>` from Bash. Use \
      \it for work worth doing in parallel or worth keeping out of your own \
      \context — and tell the user you have started it. Before starting one, \
      \check find_agent: an agent already working on the topic has the context \
      \a new one would lack — send_to_agent it instead. Each agent has a short \
      \name (an animal, like Wren) that every agent tool accepts in place of \
      \its session id."
      [ ("prompt", "string", "What it should do — its first message. Say it as you would to a colleague who has just read everything you have.")
      , ("role",   "string", "Start a fresh agent in this role (a Claude Code subagent definition in .claude/agents/; see list_agent_roles)")
      , ("fresh",  "boolean", "Do NOT inherit your conversation: a clean agent that knows only this prompt (and the project's CLAUDE.md)")
      , ("dir",    "string", "Working directory — only with fresh (a forked conversation stays in its own directory)")
      , ("agent",  "string", "claude, codex or agy (Google Antigravity): which CLI the agent runs (default: yours — a Codex or agy agent's forks are fresh agents of its own kind)")
      , ("place",  "string", "beside (default), below, or tab") ] ["prompt"]
  , mcpTool "find_agent"
      "Which agent in this IDE should take a piece of work? Ranks the running \
      \(and recently finished) agents by how well what they are doing — name, \
      \title, self-description, branch, PR, directory, role — matches your \
      \query, favouring ones that are free; also lists roles you could start a \
      \new agent in. Use it before fork_agent: handing work to an agent that \
      \already has the context beats briefing a new one."
      [ ("query", "string", "What the work is about, in a few words (a topic, a file, a PR number, a branch)") ]
      ["query"]
  , mcpTool "agent_done"
      "Say that you have finished what you were asked to do. Marks you done (✓) \
      \in Leksah's Agents pane with your summary and, if another agent started \
      \you, sends it the summary so it can carry on. Call it once, at the end."
      [ ("summary", "string", "What you did, what you found, which files changed — self-contained, the reader cannot see your screen") ]
      ["summary"]
  , mcpTool "list_agent_roles"
      "The roles a new agent can be started in (fork_agent's role argument): \
      \Claude Code subagent definitions from .claude/agents/ in the project \
      \and in ~/.claude/agents/, with what each is for."
      [] []
  , mcpTool "list_agents"
      "The Claude Code sessions running in this IDE right now — id, name, state \
      \(waiting/busy/idle), what it is doing (e.g. 'running a shell command' — \
      \still busy, not ended), pane, directory, title — with your own row marked. \
      \How to find the agents you forked, or a peer to hand something to."
      [] []
  , mcpTool "send_to_agent"
      "Send text to another Claude Code session in this IDE (one you forked, or \
      \a peer from list_agents). Submitted as a turn by default, so it will act \
      \on it — including waking it if it had gone idle. Its reply comes back to \
      \you the same way, as a message, so do not block waiting for it."
      [ ("session", "string", "Target agent: its name (e.g. wren) or session id")
      , ("text",    "string", "What to say. Self-contained: it cannot see your context.")
      , ("submit",  "boolean", "Press Enter (default true). False leaves it in the composer for the user to edit.") ]
      ["session", "text"]
  , mcpTool "read_agent"
      "What another session last SAID (its final assistant messages), plus \
      \whether it is still working. Use it to collect a forked agent's answer, \
      \or to catch up on one you were told about."
      [ ("session", "string", "The agent's name (e.g. wren) or session id")
      , ("last",    "number", "How many of its answers to return (default 1)") ]
      ["session"]
  , mcpTool "describe_agent"
      "Set how YOU (or another agent) appear in Leksah's Agents pane: a short \
      \title and a small HTML description the user reads at a glance. Call it \
      \when the IDE asks you to refresh your entry, and whenever what you are \
      \doing changes materially — after opening a PR, or when a build starts. \
      \The description renders in about four lines of a narrow side pane, so \
      \keep it terse, and put <a href=\"…\">links</a> in it for any pull \
      \request, CI/Hydra build or issue: the user opens them from the pane."
      [ ("title",   "string", "A few words naming what you are working on")
      , ("html",    "string", "HTML fragment, ~4 rendered lines. Allowed tags: p, br, a, code, b, strong, i, em, ul, li, span.")
      , ("bio",     "string", "Your bio for the Team pane: 2-4 sentences, third person — what you have worked on, what you know well here, what you would be good for next. Same tags.")
      , ("session", "string", "Whose entry to set (default: your own)") ]
      []
  , mcpTool "suspend_agent"
      "Suspend an agent: end its claude process but keep it on the team \
      \(its pane closes; the Agents and Team panes show it as suspended) — for \
      \agents that are idle with nothing left to do. Refused for a busy agent \
      \unless force is set, since that would lose the turn it is in."
      [ ("session", "string", "The agent's name (e.g. wren) or session id")
      , ("force",   "boolean", "Suspend even if it is busy") ]
      ["session"]
  , mcpTool "resume_agent"
      "Bring a suspended or exited agent back, in its own tab, with its \
      \conversation and with the notes it was launched with (its parent, its \
      \role)."
      [ ("session", "string", "The agent's name (e.g. wren) or session id") ]
      ["session"]
  , mcpTool "refresh_agent"
      "Ask an agent to rewrite how it appears in the Agents and Team panes — \
      \its title, description and bio. It answers by describing itself."
      [ ("session", "string", "The agent's name (e.g. wren) or session id") ]
      ["session"]
  , mcpTool "register_worktree"
      "Record YOUR relationship with a git worktree, so the IDE's worktree map \
      \stays accurate. Call it whenever you create a worktree, start working in \
      \one, review one, are done with one — or change the branch a worktree is \
      \on (pass branch). The IDE shows these relationships in its Workspace and \
      \Agents panes, so the user can always tell which session a worktree \
      \belongs to."
      [ ("worktree", "string", "The worktree's path (default: your working directory)")
      , ("role",     "string", "created, working (default), reviewing, or abandoned")
      , ("branch",   "string", "The branch it is on now — pass after switching branches (default: read from git)")
      , ("note",     "string", "One line saying what your relationship with it is") ]
      []
  ]

-- | Field lookup on an aeson object 'Value'.
mcpField :: Text -> Value -> Maybe Value
mcpField k (Object o) = KM.lookup (Key.fromText k) o
mcpField _ _          = Nothing

mcpText :: Text -> Value -> Maybe Text
mcpText k v = case mcpField k v of Just (String t) -> Just t; _ -> Nothing

mcpInt :: Text -> Value -> Maybe Int
mcpInt k v = case fromJSON <$> mcpField k v of Just (Success n) -> Just n; _ -> Nothing

mcpBool :: Text -> Value -> Bool
mcpBool k v = maybe False id (mcpBoolMaybe k v)

-- | A boolean argument that distinguishes "absent" from "false" (for a flag
-- whose default is true).
mcpBoolMaybe :: Text -> Value -> Maybe Bool
mcpBoolMaybe k v = case mcpField k v of Just (Bool b) -> Just b; _ -> Nothing

-- | Successive screenshot paths, so parallel tool calls can't clobber each other.
{-# NOINLINE mcpShotCounter #-}
mcpShotCounter :: IORef Int
mcpShotCounter = unsafePerformIO (newIORef 0)

-- | The MCP stdio loop.
mcpServe :: IO ()
mcpServe = do
  hSetBuffering stdout LineBuffering
  loop
  where
    loop = isEOF >>= \eof -> unless eof $ do
      ln <- BS8.getLine
      unless (BS.null ln) $
        case eitherDecodeStrict ln of
          Left _  -> return ()      -- not JSON: ignore (keep the stream alive)
          Right v -> handleMsg v
      loop

    emit o = BL8.putStrLn (encode o) >> hFlush stdout

    handleMsg v = case mcpField "id" v of
      Nothing  -> return ()         -- a notification; nothing expects a reply
      Just idv -> do
        let method = maybe "" id (mcpText "method" v)
            params = maybe (object []) id (mcpField "params" v)
        result <- case method of
          "initialize" -> return . Right $ object
            [ "protocolVersion" .=
                maybe ("2024-11-05" :: Text) id (mcpText "protocolVersion" params)
            , "capabilities" .= object [ "tools" .= object [] ]
            , "serverInfo" .= object
                [ "name" .= ("leksah" :: Text)
                , "version" .= ("2.0.0.0" :: Text) ]
            ]
          "ping"       -> return . Right $ object []
          "tools/list" -> return . Right $ object [ "tools" .= mcpTools ]
          "tools/call" -> Right <$> mcpCall params
          _            -> return (Left ("method not found: " <> method))
        emit $ case result of
          Right r -> object
            [ "jsonrpc" .= ("2.0" :: Text), "id" .= idv, "result" .= r ]
          Left e  -> object
            [ "jsonrpc" .= ("2.0" :: Text), "id" .= idv
            , "error" .= object
                [ "code" .= (-32601 :: Int), "message" .= e ] ]

-- | Run one tool: build the control-socket argv, send it, wrap the reply as
-- MCP text content (a missing/most argument errors as tool output, not as a
-- protocol error, so the model can react).
mcpCall :: Value -> IO Value
mcpCall params = do
    let name = maybe "" id (mcpText "name" params)
        args = maybe (object []) id (mcpField "arguments" params)
    r <- case name of
      "diagnostics" -> sock $ ["diagnostics"]
                          <> maybe [] ((:[]) . T.unpack) (mcpText "file" args)
                          <> [ "--all" | mcpBool "all" args ]
      "open_file" -> case mcpText "file" args of
        Just f  -> sock ["editor", "open", T.unpack f]
        Nothing -> return (Left "missing required argument: file")
      "active_selection" -> sock ["active-selection"]
      "build" -> sock ["build"]
      "hover" -> case (mcpText "file" args, mcpInt "line" args) of
        (Just f, Just ln) -> sock $ ["hover", T.unpack f, show ln]
                                <> maybe [] ((:[]) . show) (mcpInt "column" args)
        _ -> return (Left "missing required arguments: file, line")
      -- The agent tools proxy to the `agent` verbs; the caller is identified by
      -- OUR pid (this mcp server is a child of the session), which the wire
      -- format already carries — so "fork me, beside me" needs no arguments.
      "fork_agent" -> case mcpText "prompt" args of
        Nothing -> return (Left "missing required argument: prompt")
        Just p  -> sock $ ["agent", "fork"]
                       <> [ "--fresh" | mcpBool "fresh" args ]
                       <> [ "--codex" | mcpText "agent" args == Just "codex" ]
                       <> [ "--agy" | mcpText "agent" args `elem` [Just "agy", Just "antigravity"] ]
                       <> [ "--claude" | mcpText "agent" args == Just "claude" ]
                       <> maybe [] (\d -> ["--dir", T.unpack d]) (mcpText "dir" args)
                       <> maybe [] (\ro -> ["--as", T.unpack ro]) (mcpText "role" args)
                       <> case mcpText "place" args of
                            Just "below" -> ["--below"]
                            Just "tab"   -> ["--tab"]
                            _            -> []
                       <> ["--", T.unpack p]
      "list_agents" -> sock ["agent", "list"]
      "find_agent" -> case mcpText "query" args of
        Just q  -> sock ["agent", "find", T.unpack q]
        Nothing -> return (Left "missing required argument: query")
      "agent_done" -> case mcpText "summary" args of
        Just t  -> sock ["agent", "done", "--summary", T.unpack t]
        Nothing -> return (Left "missing required argument: summary")
      "list_agent_roles" -> sock ["agent", "roles"]
      "send_to_agent" -> case (mcpText "session" args, mcpText "text" args) of
        (Just s, Just t) -> sock $ ["agent", "send", T.unpack s]
                                <> [ "--submit" | maybe True id (mcpBoolMaybe "submit" args) ]
                                <> [T.unpack t]
        _ -> return (Left "missing required arguments: session, text")
      "read_agent" -> case mcpText "session" args of
        Just s  -> sock $ ["agent", "read", T.unpack s]
                       <> maybe [] (\n -> ["--last", show n]) (mcpInt "last" args)
        Nothing -> return (Left "missing required argument: session")
      -- describe_agent: the session argument is optional because the wire format
      -- already says who is calling, so the usual call is title + html only.
      "describe_agent" -> case (mcpText "title" args, mcpText "html" args, mcpText "bio" args) of
        (Nothing, Nothing, Nothing) -> return (Left "pass a title, html and/or bio")
        (mt, mh, mb) -> sock $ ["agent", "describe"]
                        <> maybe [] ((:[]) . T.unpack) (mcpText "session" args)
                        <> maybe [] (\t -> ["--title", T.unpack t]) mt
                        <> maybe [] (\h -> ["--html",  T.unpack h]) mh
                        <> maybe [] (\b -> ["--bio",   T.unpack b]) mb
      "suspend_agent" -> case mcpText "session" args of
        Just a  -> sock $ ["agent", "suspend", T.unpack a] <> [ "--force" | mcpBool "force" args ]
        Nothing -> return (Left "missing required argument: session")
      "resume_agent" -> case mcpText "session" args of
        Just a  -> sock ["agent", "resume", T.unpack a]
        Nothing -> return (Left "missing required argument: session")
      "refresh_agent" -> case mcpText "session" args of
        Just a  -> sock ["agent", "refresh", T.unpack a]
        Nothing -> return (Left "missing required argument: session")
      -- register_worktree: like describe, the caller is identified by the wire
      -- format, so every argument is optional.
      "register_worktree" -> sock $ ["agent", "register"]
          <> maybe [] (\w -> ["--worktree", T.unpack w]) (mcpText "worktree" args)
          <> maybe [] (\r -> ["--role",     T.unpack r]) (mcpText "role" args)
          <> maybe [] (\b -> ["--branch",   T.unpack b]) (mcpText "branch" args)
          <> maybe [] (\n -> ["--note",     T.unpack n]) (mcpText "note" args)
      "screenshot" -> do
        n <- atomicModifyIORef' mcpShotCounter (\i -> (i + 1, i))
        home <- getHomeDirectory
        pid <- getProcessID
        let path = home </> ".leksah"
                        </> ("mcp-screenshot-" <> show pid <> "-" <> show n <> ".png")
        sock $ ["screenshot"]
            <> maybe [] (\w -> ["--window", show w]) (mcpInt "window" args)
            <> [path]
      _ -> return (Left ("unknown tool: " <> name))
    return $ object
      [ "content" .=
          [ object [ "type" .= ("text" :: Text)
                   , "text" .= either id id r ] ]
      , "isError" .= either (const True) (const False) r
      ]
  where
    -- One one-shot socket round trip; a missing socket = leksah isn't running.
    -- (an agent's describe / done / send is logged when none answers:
    -- 'replyOrLog')
    sock = replyOrLog

--------------------------------------------------------------------------------
-- The worktree-registry PostToolUse hook

-- | (Re)write @~\/.leksah\/worktree-hook.sh@ with this binary's path baked in
-- (leksah runs this at every launch, so the path survives rebuilds), and
-- return the script's path.
hooksWriteScript :: IO FilePath
hooksWriteScript = do
  home <- getHomeDirectory
  exe  <- getExecutablePath
  let dir  = home </> ".leksah"
      path = dir </> "worktree-hook.sh"
  createDirectoryIfMissing True dir
  writeFile path (hookScript exe)
  perms <- getPermissions path
  setPermissions path (setOwnerExecutable True perms)
  return path

-- | The hook body: parse the PostToolUse JSON on stdin (python3 — no jq
-- dependency), recognise @git worktree add@ (also with @git -C dir@; the new
-- path registers as @created@), @git worktree remove@ (@abandoned@), Claude
-- Code's own @EnterWorktree@ (@created@, or @working@ when it entered an
-- existing one) and @ExitWorktree@ with remove (@abandoned@), and
-- @git switch@\/@checkout@ (record the branch move,
-- @--branch-only@ so an agent's claim note is never clobbered), and hand it
-- to @leksah-cmd agent register@ with the hook payload's session id.  Silent,
-- and every path exits 0 — it must never slow or block a session.
hookScript :: String -> String
hookScript exe = unlines
  [ "#!/bin/sh"
  , "# Generated by `leksah-cmd hooks write-script` (rewritten at every leksah"
  , "# launch).  Claude Code PostToolUse hook: git worktree/branch commands a"
  , "# session runs in Bash land in leksah's worktree registry automatically."
  , "[ -S \"$HOME/.leksah/cmd.sock\" ] || exit 0"
  , "LK=" <> show exe
  , "[ -x \"$LK\" ] || LK=$(command -v leksah-cmd) || exit 0"
  , "command -v python3 >/dev/null 2>&1 || exit 0"
    -- The heredoc below IS python's stdin, so the hook payload must be read
    -- first and passed through the environment.
  , "PAYLOAD=$(cat 2>/dev/null || true)"
  , "export PAYLOAD"
  , "python3 - \"$LK\" <<'PYEOF' >/dev/null 2>&1"
  , "import json,os,re,subprocess,sys"
  , "try: d=json.loads(os.environ.get(\"PAYLOAD\") or \"{}\")"
  , "except Exception: sys.exit(0)"
  , "tn=d.get(\"tool_name\") or \"\""
  , "ti=d.get(\"tool_input\") or {}"
  , "tr=d.get(\"tool_response\")"
  , "if not isinstance(tr,dict): tr={}"
  , "cmd=ti.get(\"command\",\"\") or \"\" if isinstance(ti,dict) else \"\""
  , "cwd=d.get(\"cwd\") or \"\""
  , "sid=d.get(\"session_id\") or \"\""
  , "lk=sys.argv[1]"
  , "def reg(args):"
  , "    a=[lk,\"agent\",\"register\"]+args"
  , "    if sid: a+=[\"--session\",sid]"
  , "    try: subprocess.run(a,timeout=8,stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL)"
  , "    except Exception: pass"
  , "def absd(p,base=None):"
  , "    return p if os.path.isabs(p) else os.path.normpath(os.path.join(base or cwd,p))"
  , "if tn==\"EnterWorktree\":"
  , "    p=tr.get(\"worktreePath\") or ti.get(\"path\")"
  , "    if p:"
  , "        reg([\"--worktree\",absd(p),\"--role\",\"working\" if ti.get(\"path\") else \"created\",\"--note\",\"EnterWorktree (hook)\"])"
  , "    sys.exit(0)"
  , "if tn==\"ExitWorktree\":"
  , "    p=tr.get(\"worktreePath\")"
  , "    if p and (ti.get(\"action\")==\"remove\" or tr.get(\"action\")==\"remove\" or not os.path.isdir(p)):"
  , "        reg([\"--worktree\",absd(p),\"--role\",\"abandoned\",\"--note\",\"removed by ExitWorktree (hook)\"])"
  , "    sys.exit(0)"
  , "if tn!=\"Bash\": sys.exit(0)"
  , "toks=[t.strip(\"'\\\"\") for t in re.findall(r\"[^\\s;&|]+\",cmd)]"
  , "def git_wt(sub):"
  , "    for i in range(len(toks)-1):"
  , "        if toks[i]!=\"worktree\" or toks[i+1]!=sub: continue"
  , "        j=i-1; base=cwd"
  , "        while j>=0 and not toks[j].endswith(\"git\"):"
  , "            if j>=1 and toks[j-1]==\"-C\": base=absd(toks[j])"
  , "            j-=1"
  , "        if j<0 or i-j>8: continue"
  , "        k=i+2"
  , "        while k<len(toks):"
  , "            t=toks[k]"
  , "            if t in (\"-b\",\"-B\",\"--reason\"): k+=2"
  , "            elif t.startswith(\"-\"): k+=1"
  , "            else: return absd(t,base)"
  , "    return None"
  , "p=git_wt(\"add\")"
  , "q=git_wt(\"remove\")"
  , "if p:"
  , "    reg([\"--worktree\",p,\"--role\",\"created\",\"--note\",\"git worktree add (hook)\"])"
  , "elif q:"
  , "    reg([\"--worktree\",q,\"--role\",\"abandoned\",\"--note\",\"git worktree remove (hook)\"])"
  , "elif re.search(r\"git\\s+(switch|checkout)\\s\",cmd) and cwd:"
  , "    reg([\"--worktree\",cwd,\"--branch-only\"])"
  , "sys.exit(0)"
  , "PYEOF"
  , "exit 0"
  ]

-- | Merge the hook into @~\/.claude\/settings.json@ (or a project's
-- @.claude\/settings.json@ with @--project DIR@), after showing what will be
-- added and asking.  Idempotent: an existing worktree-hook entry is left
-- alone.  This is the OPT-IN path for sessions leksah did not launch — leksah
-- itself injects the hook per launch via @--settings@, touching no user file.
hooksInstall :: [String] -> IO ()
hooksInstall args = do
  home <- getHomeDirectory
  target <- case args of
    ["--project", d] -> return (d </> ".claude" </> "settings.json")
    []               -> return (home </> ".claude" </> "settings.json")
    _ -> do hPutStrLn stderr "usage: leksah-cmd hooks install [--project DIR]"
            exitFailure
  script <- hooksWriteScript
  ex <- doesFileExist target
  parsed <- if ex then eitherDecodeStrict <$> BS.readFile target
                  else return (Right (object []))
  case parsed of
    Left err -> do
      hPutStrLn stderr ("leksah-cmd: cannot parse " <> target <> ": " <> err)
      exitFailure
    Right v
      | hookPresent v -> putStrLn ("Already installed in " <> target)
      | otherwise -> do
          putStrLn ("Will add this PostToolUse entry to " <> target <> ":")
          BL8.putStrLn (encode hookEntry)
          putStr "Proceed? [y/N] " >> hFlush stdout
          answer <- getLine
          if map toLower answer `elem` ["y", "yes"]
            then do
              createDirectoryIfMissing True (takeDirectory target)
              BL.writeFile target (encode (addHook v))
              putStrLn ("Installed (hook script: " <> script <> ").")
              putStrLn "Note: the file is rewritten as compact JSON."
            else putStrLn "Aborted — nothing written."
  where
    -- Guarded so machines without the script (a teammate's checkout, this
    -- settings file synced elsewhere) get a no-op, not a shell error.
    hookCmd :: Text
    hookCmd = "[ -x \"$HOME/.leksah/worktree-hook.sh\" ] && \"$HOME/.leksah/worktree-hook.sh\" || true"
    hookEntry = object
      [ "matcher" .= ("Bash|EnterWorktree|ExitWorktree" :: Text)
      , "hooks" .= [ object [ "type" .= ("command" :: Text)
                            , "command" .= hookCmd
                            , "timeout" .= (10 :: Int) ] ] ]
    hookPresent v =
      "worktree-hook.sh" `T.isInfixOf`
        decodeUtf8With lenientDecode (BL.toStrict (encode v))
    setKey k val (Object o) = Object (KM.insert (Key.fromText k) val o)
    setKey k val _          = object [ Key.fromText k .= val ]
    addHook v =
      let hooksVal = fromMaybe (object []) (mcpField "hooks" v)
          arr = case mcpField "PostToolUse" hooksVal of
                  Just a | Success xs <- (fromJSON a :: Result [Value]) -> xs
                  _ -> []
      in setKey "hooks" (setKey "PostToolUse" (toJSON (arr <> [hookEntry])) hooksVal) v

-- | @leksah-cmd remote …@: the token that lets other machines (the Leksah iOS
-- and Android apps, a browser on the LAN) open this leksah's UI.  The server
-- side is "IDE.Web.RemoteAccess": with no token it listens on loopback only.
remoteCmd :: [String] -> IO ()
remoteCmd = \case
  ["enable"] -> do
    old <- readRemoteToken
    tok <- maybe newRemoteToken return old
    fp <- haveKeyAndCert >>= \case
      Just fp -> return fp
      Nothing -> newRemoteCert
    markRemoteOn
    putStrLn $ if isJust old then "Remote access was already on." else "Remote access is on."
    putStrLn "If leksah is running, restart it (leksah-cmd restart) so that it listens\n\
             \on the network.  Then open one of these in the Leksah app on the phone:"
    remoteUrls tok fp >>= mapM_ (putStrLn . ("  " <>))
    putStrLn "(Or Workspace ▸ Pair a Phone… in leksah shows a QR code to scan.)"
  ["reset"] -> do
    -- New token AND certificate, and no paired phones: every phone has to
    -- pair again.
    tok <- newRemoteToken
    fp <- newRemoteCert
    writeDevices privateFile []
    markRemoteOn
    putStrLn "Made a new token and certificate: phones paired before are turned away.\n\
             \Restart leksah (leksah-cmd restart), then pair again with one of these:"
    remoteUrls tok fp >>= mapM_ (putStrLn . ("  " <>))
  ["disable"] -> do
    on <- remoteOnFile >>= doesFileExist
    old <- readRemoteToken
    remoteOnFile >>= removeIfExists
    deleteSecret Token
    devicesFile >>= removeIfExists
    putStrLn $ if on || isJust old
      then "Remote access is off: other machines are turned away now, and after a\n\
           \restart leksah stops listening on the network."
      else "Remote access was already off."
  ["url"] -> pairingUrlsOrExit >>= mapM_ putStrLn
  ["devices"] -> readDevices >>= \case
    [] -> putStrLn "No phones paired with a code (Workspace ▸ Pair a Phone…)."
    ds -> do
      putStrLn "# id\tpaired (UTC)\t\tdevice\tfrom"
      mapM_ (\d -> putStrLn (intercalate "\t" [devId d, devPairedAt d, devName d, devAddress d])) ds
  ["revoke", i] -> do
    ds <- readDevices
    case filter ((== i) . devId) ds of
      [] -> hPutStrLn stderr ("No paired phone " <> i <> " (leksah-cmd remote devices lists them).") >> exitFailure
      _ -> do
        writeDevices privateFile (filter ((/= i) . devId) ds)
        -- A running leksah also drops the phone's open connections now.
        r <- tryReply ["remote-revoked", i]
        putStrLn $ "Phone " <> i <> " is turned away."
          <> maybe " (leksah isn't running.)" (\t -> " " <> T.unpack (T.strip t)) r
  s | s `elem` [[], ["status"]] -> readRemoteToken >>= \case
    Nothing -> putStrLn "Remote access is off."
    Just _  -> do
      port <- leksahPortEnv
      n <- length <$> readDevices
      putStrLn $ "Remote access is on: HTTPS on port " <> show (port + 1000)
                 <> " (leksah-cmd remote url prints the URL to open); "
                 <> show n <> " phone" <> (if n == 1 then "" else "s")
                 <> " paired with a code (leksah-cmd remote devices)."
  _ -> hPutStrLn stderr "usage: leksah-cmd remote enable|reset|disable|url|status|devices|revoke ID|stats" >> exitFailure

-- | The pairing URLs, or say why there are none and exit.
pairingUrlsOrExit :: IO [String]
pairingUrlsOrExit = do
  mtok <- readRemoteToken
  mfp  <- remoteCertFingerprint
  case (mtok, mfp) of
    (Just tok, Just fp) -> remoteUrls tok fp
    (Nothing, _) -> hPutStrLn stderr "Remote access is off (leksah-cmd remote enable)." >> exitFailure
    (_, Nothing) -> hPutStrLn stderr "There is no certificate: run leksah-cmd remote enable." >> exitFailure

-- | Store a fresh random token (IDE.Web.RemoteSecrets: the login Keychain
-- on macOS, an owner-only file elsewhere) and return it.
newRemoteToken :: IO String
newRemoteToken = do
  bytes <- withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` 32)
  let t = concatMap hexByte (BS.unpack bytes)
  writeSecret privateFile Token (BC.pack t)
  return t
  where
    hexByte b = [hexDigit (b `div` 16), hexDigit (b `mod` 16)]
    hexDigit n = "0123456789abcdef" !! fromIntegral n

-- | Remote access is on: the marker leksah checks on every request (its new
-- time also tells a running leksah to read the token again).
markRemoteOn :: IO ()
markRemoteOn = do
  f <- remoteOnFile
  createDirectoryIfMissing True (takeDirectory f)
  writeFile f ""

removeIfExists :: FilePath -> IO ()
removeIfExists f = doesFileExist f >>= \ex -> when ex (removeFile f)

-- | An empty file only its owner can read, ready for a secret.
privateFile :: FilePath -> IO ()
privateFile f = do
  writeFile f ""
  setFileMode f (ownerReadMode `unionFileModes` ownerWriteMode)

-- | The token, if remote access is on.
readRemoteToken :: IO (Maybe String)
readRemoteToken = do
  on <- remoteOnFile >>= doesFileExist
  -- (an install from before the marker: its token file says it is on)
  legacy <- (</> "remote-access-token") <$> secretsDir >>= doesFileExist
  if not (on || legacy) then return Nothing else do
    when (not on) markRemoteOn
    t <- maybe "" (filter isHexDigit . BC.unpack) <$> readSecret Token
    return (if length t >= 32 then Just t else Nothing)

-- | Where the remote-access HTTPS certificate lives; must match
-- IDE.Web.RemoteAccess's remoteCertFile.  (Its key is a secret:
-- IDE.Web.RemoteSecrets.)
remoteTlsDir :: IO FilePath
remoteTlsDir = (</> "remote-tls") <$> secretsDir

-- | The certificate's fingerprint, if there is a certificate AND its key.
haveKeyAndCert :: IO (Maybe String)
haveKeyAndCert = readSecret TlsKey >>= \case
  Nothing -> return Nothing
  Just _  -> remoteCertFingerprint

-- | Make a new self-signed certificate (P-256, ten years) with openssl, and
-- return its fingerprint.  Its name doesn't matter: the apps pin the
-- fingerprint, not a name.  The key goes from openssl's stdout to the
-- certificate request's stdin and into the secret store: it is never
-- written to a file (on macOS).
newRemoteCert :: IO String
newRemoteCert = do
  d <- remoteTlsDir
  createDirectoryIfMissing True d
  setFileMode d ownerModes
  let cert = d </> "cert.pem"
  key <- run "" ["genpkey", "-algorithm", "EC", "-pkeyopt", "ec_paramgen_curve:P-256"]
  _ <- run key ["req", "-new", "-x509", "-key", "/dev/stdin", "-out", cert, "-days", "3650",
                "-subj", "/CN=leksah remote access"]
  writeSecret privateFile TlsKey (BC.pack key)
  remoteCertFingerprint >>= maybe (hPutStrLn stderr "openssl made no certificate" >> exitFailure) return
  where
    run input args = do
      (code, out, err) <- readProcessWithExitCode "openssl" args input
        `catch` \(e :: IOException) -> return (ExitFailure 127, "", show e)
      case code of
        ExitFailure _ -> hPutStrLn stderr ("openssl " <> unwords (take 2 args) <> " failed: " <> err) >> exitFailure
        _ -> return out

-- | The SHA-256 fingerprint (lower-case hex) of the certificate, if there is one.
remoteCertFingerprint :: IO (Maybe String)
remoteCertFingerprint = do
  cert <- (</> "cert.pem") <$> remoteTlsDir
  ex <- doesFileExist cert
  if not ex then return Nothing else do
    out <- readProcess "openssl" ["x509", "-in", cert, "-noout", "-fingerprint", "-sha256"] ""
             `catch` \(_ :: IOException) -> return ""
    let fp = map toLower . filter isHexDigit . drop 1 $ dropWhile (/= '=') out
    return (if length fp == 64 then Just fp else Nothing)

leksahPortEnv :: IO Int
leksahPortEnv = maybe (3367 :: Int) id . (>>= readMaybe) <$> lookupEnv "LEKSAH_PORT"

-- | The pairing URLs: this machine's mDNS name (macOS) and each IPv4 address
-- other than loopback, on the remote-access HTTPS port (leksah's + 1000, as
-- IDE.Web.RemoteAccess.remotePort), with the token and the certificate's
-- fingerprint.
remoteUrls :: String -> String -> IO [String]
remoteUrls tok fp = do
  port <- (+ 1000) <$> leksahPortEnv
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
  return [ "https://" <> h <> ":" <> show port <> "/?leksah-token=" <> tok <> "&leksah-cert=" <> fp
         | h <- mdns <> addrs ]
  where
    none (_ :: IOException) = return ""
    trim = dropWhileEnd isSpace . dropWhile isSpace
