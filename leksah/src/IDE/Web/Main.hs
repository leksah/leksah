{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE LambdaCase #-}
module IDE.Web.Main
  (
#if defined(ghcjs_HOST_OS)
  -- GHC JavaScript backend (the in-browser web demo): no warp server, no
  -- jsaddle websocket transport — jsaddle-warp's `run` drives the page's own
  -- DOM directly, so the server-side entry points don't exist here.
    browserMain
#else
    develMain
  , splitFrontendMain
  , startJSaddle
  , indexHtml
#endif
  , newIDE
  , main
  , css
  , jsMain
  , mintWindowId
  , mintNewWindow
  ) where

import Control.Concurrent
       (tryPutMVar, takeMVar, threadDelay,
        newEmptyMVar, forkIO, killThread, myThreadId,
        rtsSupportsBoundThreads, getNumCapabilities, setNumCapabilities)
import GHC.Conc (getNumProcessors)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, withMVar)
import System.IO.Unsafe (unsafePerformIO)
import Control.Concurrent.STM (atomically, readTChan, readTVarIO)
import GHC.Conc.Sync (labelThread)
import IDE.Web.RestartRequest (setRestartHandler)
import Control.Exception (SomeException, catch, evaluate, finally, try)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import GHC.Stats
       (getRTSStats, getRTSStatsEnabled, RTSStats(..), GCDetails(..))
#if defined(ghcjs_HOST_OS)
import qualified System.IO as IO
       (hPutStrLn, stderr, stdout, hSetBuffering, BufferMode(..))
#else
import qualified System.IO as IO (hPutStrLn, stderr, hSetBuffering, BufferMode(..))
import GHC.Profiling (requestHeapCensus)
#endif
import Control.Lens (view, (^.), (^..), (^?), (?~), (.~), (%~), (<&>), _Just)
import Control.Applicative ((<|>), optional)
import Control.Monad (foldM, forever, forM, forM_, guard, mfilter, unless, when, void)
import Control.Monad.IO.Class (MonadIO(..))

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS (readFile)
import qualified Data.ByteString.Char8 as BS (unlines)
import qualified Data.ByteString.Lazy as BS (toStrict)
import qualified Data.ByteString.Lazy as LBS (fromStrict, readFile)
import Data.Char (isAlphaNum, isDigit)
import qualified Data.Dependent.Map as DM (singleton, fromList, lookup, union)
import Data.Dependent.Sum (DSum(..))
import Data.Foldable (Foldable(..))
import Data.Function ((&))
import Data.Functor.Identity (Identity(..))
import Data.Functor.Misc (Const2(..))
import Data.IORef (IORef, newIORef, atomicModifyIORef', writeIORef, readIORef)
import Data.Map (mapKeys)
import qualified Data.Map as M
       (Map, keys, elems, toList, toAscList, fromList, fromListWith, union,
        findWithDefault, lookup, insert, insertWith, adjust, delete,
        member, filter, filterWithKey, keysSet, singleton, mapWithKey, mapMaybe, empty, size, null, partition)
import Data.Map (Map)
import qualified Data.Set as S
       (filter, Set, fromList, delete, null, singleton, empty, insert, member, toList, toAscList, union)
import Data.Time.Clock (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime, posixSecondsToUTCTime, utcTimeToPOSIXSeconds)
import System.Timeout (timeout)
import Data.Text (Text)
import qualified Data.Text as T (pack, unpack, unlines, isPrefixOf, null, intercalate, breakOn, breakOnEnd, drop, dropEnd, length, take, stripPrefix, takeWhile, all, splitOn, replace, concatMap, singleton, dropWhile)
import Data.Text.Encoding (encodeUtf8, decodeUtf8)
import qualified Data.Text.Lazy as LT (Text)
import qualified Data.Text.Lazy.Encoding as LT (encodeUtf8)
import Text.Read (readMaybe)

import System.Directory
       (createDirectoryIfMissing, doesFileExist, doesDirectoryExist,
        getDirectoryContents, removeFile,
        getHomeDirectory, makeRelativeToCurrentDirectory,
        getFileSize, getModificationTime)
import IDE.Utils.Spawn (readProcessWithExitCode)
import Data.Aeson (Value, decodeStrict', encode, withObject, (.:))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AT (Parser, parseMaybe)
import Data.List
       (nub, sort, isPrefixOf, isInfixOf, isSuffixOf, find, elemIndex,
        findIndex)
#if defined(ghcjs_HOST_OS)
import Data.List (sortOn)              -- 'demoSplitCandidates' only
#endif
-- nubOrd, not nub: the workspace file enumeration is big enough for O(n^2)
-- to be a boot-time hang (see 'enumerateWorkspaceFiles').
import Data.List.Extra (nubOrd)
import Data.Maybe (fromMaybe, catMaybes, listToMaybe, isJust, isNothing, mapMaybe)
import System.Exit (ExitCode(..))
import System.FilePath
       (takeFileName, takeExtension, takeDirectory, (</>),
        dropTrailingPathSeparator)
import System.Environment (getArgs, setEnv)
import IDE.Utils.ExitImmediately (exitImmediately)
#if !defined(ghcjs_HOST_OS)
import System.FSNotify (eventPath, watchDir)
#endif

#if !defined(ghcjs_HOST_OS)
import Network.Socket
       (withSocketsDo, socket, bind, listen, socketPort, setSocketOption,
        SocketOption(ReuseAddr), SockAddr(SockAddrInet), Family(AF_INET),
        SocketType(Stream), defaultProtocol, tupleToHostAddress)
import qualified Network.HTTP.Types as H (status200, status504)
import qualified Network.Wai as W
       (responseLBS, pathInfo, requestMethod, strictRequestBody, isSecure)
import Network.Wai.Application.Static
       (defaultWebAppSettings, staticApp)
import Network.Wai.Handler.Warp
       (defaultSettings, setTimeout, runSettingsSocket)
import Network.WebSockets
       (ConnectionOptions(..), CompressionOptions(..), defaultConnectionOptions,
        defaultPermessageDeflate)

import Criterion.Measurement (initializeTime)
#endif

import Clay
       (height, pct, width, fontFaceSrc, fontWeight, fontStyle,
        fontFace, render, (?), margin, nil, px, fontFamily, background,
        color, fontSize, normal, FontFaceFormat(..),
        FontFaceSrc(..))

import Language.Javascript.JSaddle
       (JSM, eval, syncPoint, jsg, js, js0, js1, js2, js3, js4, jss, fun, asyncFunction, valToText, valToBool, valToNumber, liftJSM, runJSM)
import IDE.Web.Dom (focusElement)
#if defined(ghcjs_HOST_OS)
-- Under the JS backend jsaddle-warp is a base-only shim whose `run` executes
-- the JSM directly against the page (no port, no server) — the websocket
-- transport (jsaddleJs/jsaddleOr/debugWrapper) doesn't exist there.
import qualified Language.Javascript.JSaddle.Warp as JSW (run)
#else
import Language.Javascript.JSaddle.Warp
       (jsaddleJs, jsaddleOr, debugWrapper)
import Language.Javascript.JSaddle.Terminal.Bootstrap (bootstrapHtml)
import IDE.Web.WarpJSaddle (jsaddleOrWatched, notePageBuilt)
import IDE.Web.RemoteAccess (localGate, serveLeksah, serveRemoteWhenFree)
import Language.Javascript.JSaddle.Types (JSContextRef(contextId))
import IDE.Web.JsaddleTunnel (tunnelSyncRequest)
import GHCJS.DOM.Debug (addDebugMenu)
#endif
import GHCJS.DOM.Types (askJSM)

import Reflex
       (switchDyn, switchHold, foldDyn, ffor,
        Dynamic, Event, holdDyn, merge, newTriggerEvent, leftmost, never, getPostBuild, select, fan, fanMap,
        fmapMaybe, ffilter, attachWith, attachWithMaybe, attach, current, updated, holdUniqDyn, tag, gate, zipDyn,
        sample, constDyn, mergeWith,
        tagPromptlyDyn, attachPromptlyDynWithMaybe, debounce, delay, headE, tickLossyFromPostBuildTime)
import Reflex.Dom.Core
       (dyn, dyn_, dynText, el, elAttr, elAttr', elDynAttr, elDynAttr', divClass,
        simpleList, text, blank, domEvent, EventName(..),
        _element_raw, (=:))

import IDE.Web.Attach (mainWidgetWithCssGuarded)
import IDE.Web.WindowScope
       (newWindowScope, registerWindowScope, registerContextWindow, onCurrentScopeClose, onScopeClose,
        forkInCurrentScope)

import IDE.App
       (App(..), AppAction, RunState(..), appNote, getGlobalApp, newApp,
        registerJsContext, setGlobalApp, withApp)
import IDE.Builder (buildActiveTarget)
import IDE.Config
       (AiC(..), BuildC(..), Config(..), Editor(..), EditorC(..), FontC(..),
        RemoteC(..), TerminalC(..), ThemeC(..), UiC(..), WakeOnLan(..),
        currentConfig, saveConfig)
import IDE.Web.WakeOnLan (wakeFor, wakeAndWait)
import IDE.Web.AddServerRequest (requestAddServer)
#if defined(ghcjs_HOST_OS)
import IDE.Config (configCell)
#endif
import IDE.DebugLog (focusLog, metaLog)
import IDE.Paths (getDataDir)
import IDE.Problems.Types
       (Pos(..), Problem(..), Range(..), Severity(..))
import IDE.Reactive (modifyCell, readCell, stateCell, writeCell)
import IDE.Watch (WatchService(..))
import IDE.Web.Ctx (Ctx(..), newCtx)
import IDE.Web.Model
       (TallVisibility(..), WindowId(..), WebWindow(..), webWindows,
        activeWindow, nextWindowId, leksahWindows, nextLeksahWin,
        hiddenWindows, LeksahWindow(..), PaneContent(..), PaneKind(..),
        LeafId(..), SplitOrientation(..), SplitTree(..), WebUi(..),
        flipMirror, flipMru, AIPaneRef(..), paneAISession, tabFontSize,
        dragPreview, tabKeyPath)
import IDE.Workspace
       (WorkspaceService(..), activePackage, activeProject, prDir,
        workspaceFollowPath, workspaceSweepTemporary, wsOpenFile, wsPath,
        wsProjects)
import IDE.Ws.Types (Package(..), Project(..))
import IDE.Web.HostFlags (setBrowserHosted, getBrowserHosted, flipHintText)
import IDE.Web.Bridge
       (Bridge, BridgeError, BridgeValue(..), HelloInfo(..), Side(..),
        bridgeProtocolVersion, call, callJSON, encodeValue1, expose,
        exposeJSON, helloHandshake, newDirectBridge, newJsBridge)
import IDE.Web.BridgeStore
       (getBackendBridge, getFrontendBridge, setBackendBridge,
        setFrontendBridge)
#if defined(ghcjs_HOST_OS)
import IDE.Web.DemoTerminals (demoTerminals)
#endif
import IDE.Git (runGit)
import IDE.Utils.RemotePath (isRemotePath)
import IDE.Utils.RemoteExec (remoteInFlight, dupRemoteInFlight)
import IDE.Web.FS (fsListFilesRecursive, fsReadFile)
import IDE.Web.RemoteRefresh (registerRemoteRefresh)
import IDE.Web.TerminalRefresh (registerTerminalRefresh, ensureTerminalMonitor, requestTerminalRefresh)
import IDE.Web.Instance (leksahPort)
import IDE.Web.ModifierProbe (cmdHeldNow)
import IDE.Web.Handoff
       (handoffEnabled, isHandoffSuccessor, requestHandoff, handingOff, signalHandoffReady,
        registerSessionFlush, signalSessionFlushDone)
import IDE.Web.CmdServer (startCmdServer, suppressNextRestart)
import IDE.Web.OpenFileRequest (deliverOpenedFile)
import IDE.Web.OpenPanel (runOpenFilePanel)
import IDE.Ws.File (isWorkspaceFile)
import IDE.Web.OpenWorkspace
       (createPickedWorkspace, newWorkspaceToken, openPickedWorkspace,
        openWorkspaceToken)
import IDE.Web.Theme (themeVarsCss, paletteCss, contrastCss, bgColor, fgColor)
import IDE.Web.WindowBridge
       (WindowBridge(..), registerWindowBridge, unregisterWindowBridge,
        startWindowBridgeDrains, setFocusedLeaf)
import IDE.Web.ScreenshotRequest (requestScreenshotRegion)
import IDE.Web.RegionCapture
       (screenCaptureAllowed, grabRegionToTarget, grabRegionToFile,
        sendPathToTarget, sendTextToTarget, nextRegionFile,
        resolveTmuxSessionId)
import IDE.Web.AIContextRequest (AIAction(..))
import IDE.Web.RemoteTermRequest
       (dupTermRequests, nextTermRequest, requestLocalTerm, requestRemoteTerm)
import IDE.Web.SplitLayout
       (readLeksahWindows, saveSessionLayouts, reconcileWindows,
        reconcileRemoteHost, windowServer,
        encodeLayoutOption, splitLeaf, closeLeaf, treeLeafIds,
        viewLeafAllowed, singlePaneWindow, lwIdText, lwIdNum, lwWindowIds,
        ConvertedPath(..), spliceConverted, setPaneFont,
        DropSpec(..), detachLeaf, insertLeafAt, moveLeafInWindow,
        pickDropTarget, successorLeaf, windowOwner, subtreeRects,
        MergeGroup(..), consolidateGroups, collapseGroup)
import IDE.Web.SplitOpenRequest
       (SplitTarget(..), requestSplitOpen)
import IDE.Web.RecentFiles (updateRecentFiles)
import IDE.Web.Heartbeat (beat)
import IDE.Web.GhciMode
       (ghciMode, recordPreRunThreads, registerGhciCleanupNamed, stopForGhci)
import IDE.LSP (shutdownServers)
import IDE.Web.ThreadPriority (ThreadPriority(..), raiseCurrentThreadPriority)
import IDE.Web.ReplTmux
       (tmuxCmd, tmuxSupported, activePaneIdOfSession, activePaneIdOfWindow,
        openTerminalInDir, openTerminalInDirFor, splitPane, newSessionWindow, newWindowInSession,
        shellCommandForDir, freshSessionName, tmuxOut, paneCountOfWindow, agentsSessionName,
        runInTerminal, prefixedCmdLine)
import IDE.Web.SaveRequest (requestSaveActiveFileWait)
import IDE.Web.Claude
       (runClaudeCmd, claudeCommandLine, ClaudeCmd(..), ClaudeLive(..),
        claudeLiveBySession, paneCurrentPath, paneForSession, sendToSession,
        showLiveSession, showLiveSessionHere, raiseTabOfPane, prepareAgentLaunchFiles,
        setRemoteClaudeLauncher)
import IDE.Web.AISession
       (AIChoice(..), AIRow(..), activeAIPaneRef, aiPickerChoices, choiceKey)
#if !defined(ghcjs_HOST_OS)
import IDE.Web.ClaudeStatus
       (ClaudeStatus(..), emptyClaudeStatus, claudeStatusNow,
        claudeStatusRowsJson, registerClaudeStatusPush, startClaudeStatusPoll)
import IDE.Web.AgentInfo (agentTitleSources, agentsHeld, syncAgentLiveness)
import IDE.Web.RemoteAgents
       (setRemoteEventHandler, startAliveWriter, startLocalEventsPoll, startRemoteAgentsPoll)
import IDE.Web.Agent (remoteAgentEvent, runRemoteClaudeCmd)
#endif
-- (every front end: the Workspace tree's server nodes)
import IDE.Web.RemoteAgents (HostStatus(..), remoteHostStatus)
import IDE.Web.ServerState (ServerState(..))
import IDE.Web.NewLwRequest
       (beginConversion, endConversion, conversionActive, consolidateLock,
        setWindowGoneHandler)
import IDE.Web.TmuxLayout
       (TmuxCell(..), parseWindowLayout, printWindowLayout, cellPanes,
        rerootCell, combineCells)
import IDE.Web.TerminalInput
       (setActiveTerminal, setWindowActiveTerminal, setActiveConvertible, setActiveViewSplit,
        setActiveSplitWindow,
        selectSplitActiveTerminal, focusTerminalPane, dispatchTmuxPrefix,
        stopCCFor, focusTerminalPaneAfterMove)
import IDE.Web.SnapRequest (SnapReq(..))
import IDE.Web.TmuxServer
       (TmuxServer(..), serverOfTabKey, rawTmuxId, qualifyTmuxId, tmuxOutOn, tmuxCmdOn,
        tmuxRunOn, installFitScript)
import IDE.Web.Session
       (WebSession(..), WebWindowSession(..), readWebSession, writeWebSession)
import IDE.Web.NewWindowRequest
       (requestOpenWindow, requestRaiseWindow, requestOrderWindowFront,
        requestCloseWindow)
import IDE.Web.Commands (allCommands, duplicateCommandIds)
import IDE.Web.Keybindings (keybindingsFilePath, loadKeybindings)
import IDE.Web.Command
       (commandAction, Command(..), _CommandSelectSplit,
        _CommandSelectSidePane, _CommandSelectBottomPane, clampZoom)
import IDE.Web.Events
       (IDEWidget(..), TabEvents(..), TabKey(..), TerminalEvents(..),
        FindbarEvents(..), FlipItem(..),
        KeymapEvents(..),
        _ToolbarCommand, _ToolbarTitleClick, _WelcomeShowPane, _WelcomeSwitch, _ToolbarMenuClick, _MenubarCommand, _KeymapCommand, _PackageCommand,
        _ProjectPackageEvents, _ProjectCommand, _NewTerminal, _SelectTerminal,
        _CloseTerminal, _SelectTerminalWindow, _SelectTerminalPane,
        _NewRemoteTerminal, _SelectRemoteHost, _ToggleRemoteStartup, _WakeRemoteHost,
        _SelectRemoteTerminal,
        _SelectRemoteTerminalWindow, _SelectRemoteTerminalPane,
        _CloseRemoteTerminal, _NewRemoteTerminalWindow, _KillRemoteTerminalWindow,
        _RenameRemoteTerminalSession, _RenameRemoteTerminalWindow,
        _ZoomRemoteTerminalPane, _BreakRemoteTerminalPane, _KillRemoteTerminalPane)
import IDE.Web.Layout (layoutCss)
import IDE.Web.KittyGraphics (kittyGraphicsJs, installImageBytesBridge)
import IDE.Web.Widget.Changes (changesCss, changesWidget)
import IDE.Web.Widget.GitLog (gitLogCss, gitLogWidget, gitLogSplitJs)
import IDE.Web.Widget.Review (reviewCss, reviewWidget)
import IDE.Web.Widget.NewWorktree (newWorktreeDialog)
import IDE.Web.Widget.Tasks (tasksCss, tasksWidget)
import IDE.Web.Widget.Agents (agentsCss, agentsWidget, agentLinksJs)
import IDE.Web.Widget.Team (teamCss, teamWidget)
import IDE.Web.Widget.Manager (managerCss, managerWidget)
import IDE.Web.Widget.Plan (planCss, planWidget)
import IDE.Web.Widget.Compare (compareCss, compareWidget)
import IDE.Web.ClaudeQueue
       (armQueueScheduler)
import IDE.Web.GitLogRequest (requestGitLog)
import IDE.Web.Widget.Preferences (preferencesCss, preferencesWidget)
import IDE.Web.Widget.Shortcuts (shortcutsCss, shortcutsWidget)
import IDE.Web.Widget.Welcome (nextWelcomeId, welcomeCss, welcomeWidget)
import IDE.Web.GitInfo (openUrl)
import IDE.Web.Widget.Browser
       (browserCss, browserWidget, nextBrowserId, rememberUrl, isOwnUrl)
import IDE.Web.Widget.Flake (flakeCss)
import IDE.Web.Widget.ContextMenu (contextMenuCss)
import IDE.Web.Widget.Editor (editorCss, editorWidget)
import IDE.Web.Widget.Errors (errorsCss, errorsWidget)
import IDE.Web.Widget.Findbar (findbarCss, findbarWidget, findMatcher)
import IDE.Web.Widget.AddProject (addProjectDialog)
import IDE.Web.Widget.PathField (pathFieldKeysJs)
import IDE.Web.ProjectRecents
       (addRecentEntry, emptyProjectRecents, setProjectRecents)
import IDE.Web.Widget.AddServer (addServerDialog)
import IDE.Web.Widget.PairPhone (pairPhoneDialog)
import IDE.Web.Widget.RemoteSettings (remoteSettingsDialog)
import IDE.Web.Widget.Flipper (flipperCss, flipperWidget, overlayKeysJs)
import IDE.Web.Widget.AIPicker (aiPickerCss, aiChoiceLabel, aiPickerKeysJs)
import IDE.Web.Widget.Grep (grepCss, grepWidget, runGrep)
import IDE.Web.Widget.Keymap (keymapWidget)
import IDE.Web.Widget.Log (logCss, logWidget)
import IDE.Web.Widget.Menu (menuCss)
import IDE.Web.Widget.Menubar (menubarCss, menubarWidget)
import IDE.Web.Widget.Statusbar (statusbarCss, statusbarWidget)
import IDE.Web.Widget.Tabs (tabsWidget, tabsCss)
import IDE.Web.Widget.Terminal
       (terminalCss, terminalWidget, listTerminalSessions, killTerminalSession,
        selectTmuxWindow, selectTmuxPane, activePaneId, paneGeometry, sessionOfPane,
        listTerminalTree, createTerminalSession, openFileInEditor, notifyTerminalBell,
        cleanupStaleTwinPanes,
        killTmuxPaneId, breakTmuxPaneId, windowIndexOfPane, paneCountOfSession,
        moveTmuxWindow, selectTmuxWindowId, selectTmuxPaneId,
        panesOfWindow, joinTmuxPane, joinTmuxPaneFull, breakTmuxPaneTo, rehomeAgentWindow,
        windowLayoutString, movePaneToPane, selectWindowLayout, swapTmuxPanes,
        createRemoteSession, selectRemoteTmuxWindow, selectRemoteTmuxPane,
        killRemoteTmuxSession, killRemoteTmuxWindow, killRemoteTmuxPane,
        newRemoteTmuxWindow, zoomRemoteTmuxPane, breakRemoteTmuxPane,
        renameRemoteTmuxSession, renameRemoteTmuxWindow,
        listRemoteTerminalTree, remoteTabHostTarget, resolveRemoteSession,
        reapControlClients, TmuxWindow(..), TmuxPane(..), isClaudePane)
import IDE.Web.Widget.Terminals
       (terminalsCss, terminalsWidget, sessionAlert, windowIconSrc,
        windowTabLabel, paneIconSrc, stripIdxPrefix, windowActivePane)
import IDE.Web.Widget.TerminalCC (terminalCCWidget)
import IDE.Web.Widget.LwView (sessionlessLwWidget, lwGeom)
#if defined(ghcjs_HOST_OS)
import IDE.Web.Widget.LwView (modifyLeksahWindow)  -- the demo's ⌘D
#endif
import IDE.Web.Widget.Toolbar (toolbarCss, toolbarWidget)
import IDE.Web.Widget.Workspace (workspaceCss, workspaceWidget)
import IDE.Web.Frame (MonadWidget, performEvent, performEvent_)

-- > :fork 1 IDE.Web.Main.develMain

-- | 'convertWindowPane' aimed at tmux window @w@'s ACTIVE pane — what the font
-- convert and ⌥-open want, since both act on where the keyboard is.
convertWindowMinimal :: Text -> Text -> IO Bool
convertWindowMinimal lwi w =
    activePaneIdOfWindow w >>= maybe (return False) (convertWindowPane lwi w)

-- | Minimal-ancestor-path conversion: isolate pane @p@ of tmux window @w@
-- by re-hosting every sibling subtree on the root→pane path into its own
-- fresh detached window (single panes via @break-pane@; multi-pane subtrees
-- via break + @join-pane@ + @select-layout@ with the subtree's own geometry,
-- see "IDE.Web.TmuxLayout"), then mirror the path as native split nodes in
-- leksah window @lwi@ ('spliceConverted': the isolated pane keeps the
-- original leaf id so its xterm survives; siblings inherit its font and
-- keep their internal tmux layouts).  Stray adoption is suppressed while
-- the tmux surgery is in flight.  False when there was nothing to convert
-- (single-pane window) or any step failed.
--
-- Because the mirrored splits carry tmux's own cell proportions, the isolated
-- pane ends up exactly where it was on screen — which is why the ⌘-drag pane
-- move can use this to land a pane that CANNOT live inside a tmux window (an
-- editor, a differently-sized terminal) at one tmux pane's edge.
convertWindowPane :: Text -> Text -> Text -> IO Bool
convertWindowPane lwi w actP = do
    beginConversion
    r <- doIt `catch` \(_ :: SomeException) -> return False
    endConversion
    return r
  where
    doIt = do
      mtree <- (>>= parseWindowLayout)
                 <$> tmuxOutOn srv ["display-message", "-p", "-t", rawW
                                   , "#{window_layout}"]
      msid  <- tmuxOutOn srv ["display-message", "-p", "-t", rawW
                             , "#{session_id}"]
      case (,) <$> mtree <*> msid of
        Just (tree, sid) | length (cellPanes tree) > 1
                         , Just pre <- prePath (rawTmuxId actP) tree -> do
            mcp <- realize sid pre
            case mcp of
              Nothing -> return False
              Just cp -> do
                withApp (\app ->
                  modifyCell (appUi app) $ \i ->
                    case [ l | Just lw <- [M.lookup lwi (i ^. leksahWindows)]
                             , l <- treeLeafIds (lwTree lw)
                             , Just pc <- [M.lookup l (lwPanes lw)]
                             , pcKind pc == PaneTmux w ] of
                      (l : _) -> i & leksahWindows
                                     %~ M.adjust (spliceConverted l cp) lwi
                      []      -> i)
                return True
        _ -> return False
    -- On the window's own server, with RAW ids there (the layout string's
    -- pane ids are raw too); new window ids are qualified for the model.
    srv  = serverOfTabKey w
    rawW = T.unpack (rawTmuxId w)
    prePath p c = case c of
      TCPane { tcId = q }      -> if q == p then Just PreLeaf else Nothing
      TCRow  { tcKids = ks }   -> node SplitH tcW ks
      TCCol  { tcKids = ks }   -> node SplitV tcH ks
      where
        node o extent ks = do
          idx <- findIndex (\k -> p `elem` cellPanes k) ks
          sub <- prePath p (ks !! idx)
          let exts  = map (fromIntegral . extent) ks :: [Double]
              total = max 1 (sum exts)
          Just . PreNode o $
            [ (e / total, if j == idx then Right sub else Left k)
            | (j, (e, k)) <- zip [0 :: Int ..] (zip exts ks) ]
    realize _   PreLeaf = return (Just CPLeaf)
    realize sid (PreNode o ks) = do
        mks <- mapM (\(s, ek) -> case ek of
            Left cell -> fmap (fmap ((,) s . Left))  (rehost sid cell)
            Right pp  -> fmap (fmap ((,) s . Right)) (realize sid pp)) ks
        return (CPNode o <$> sequence mks)
    rehost sid cell = case cellPanes cell of
        []         -> return Nothing
        [p]        -> breakPaneTo sid p
        (p : rest) -> breakPaneTo sid p >>= \case
            Nothing -> return Nothing
            Just wn -> do
                -- Join in traversal order, each AFTER the previous pane —
                -- select-layout assigns cells by the window's pane order, so
                -- joining everything onto the window (its active pane) would
                -- swap slots.
                let joinAfter prev [] = prev `seq` return ()
                    joinAfter prev (q : qs) = do
                        tmuxCmdOn srv ["join-pane", "-d", "-s", T.unpack q
                                      , "-t", T.unpack prev]
                        joinAfter q qs
                joinAfter p rest
                tmuxCmdOn srv ["select-layout", "-t", T.unpack (rawTmuxId wn)
                              , T.unpack (printWindowLayout (rerootCell cell))]
                return (Just wn)
    -- The destination session must be EXPLICIT: an untargeted break-pane
    -- lands the new window in the client's current session, not the source
    -- pane's.
    breakPaneTo sid p = fmap (qualifyTmuxId srv) <$>
        tmuxOutOn srv ["break-pane", "-d", "-s", T.unpack p
                      , "-t", T.unpack sid <> ":"
                      , "-P", "-F", "#{window_id}"]

-- | The root→pane path before its sibling subtrees are re-hosted (the
-- 'Left's still carry the tmux cells to move).
data PrePath = PreLeaf | PreNode SplitOrientation [(Double, Either TmuxCell PrePath)]

-- | Group the leksah windows by their backing tmux session (id-ascending
-- within each group) — the unit @\@leksah_layout@ persistence works in.
-- Sessionless windows are absent (they persist in the web session file).
lwsBySession :: M.Map Text LeksahWindow -> M.Map Text [(Text, LeksahWindow)]
lwsBySession lws = M.fromListWith (flip (<>))
  [ (sid, [(i, lw)]) | (i, lw) <- M.toAscList lws, Just sid <- [lwSession lw] ]

-- | The tmux session a terminal-family tab is backed by: a leksah window's
-- backing session, or a remote tab's ssh:// key directly.
tabSessionOf :: M.Map Text LeksahWindow -> TabKey -> Maybe Text
tabSessionOf lws k = case k of
  TerminalKey n  -> Just n
  LeksahWinKey n -> M.lookup n lws >>= lwSession
  _              -> Nothing

-- | The tab key that shows tmux session @s@: its first leksah window's tab,
-- or the remote 'TerminalKey' tab for ssh:// keys.  'Nothing' for a local
-- session with no leksah window yet (the reconcile will mint one and place
-- its tab within a poll tick).  Also accepts a leksah-window id directly.
termTabKey :: M.Map Text LeksahWindow -> Text -> Maybe TabKey
termTabKey lws n
  | n `M.member` lws            = Just (LeksahWinKey (topLw lws n))
  -- A remote session (@ssh://host#$N@) is found like a local one: by the
  -- leksah window bound to it.  An unbound or non-canonical remote key
  -- (@ssh://host@, a session NAME) answers Nothing here; 'openRemoteSession'
  -- resolves it and mints the window.
  | otherwise = listToMaybe
      [ LeksahWinKey (topLw lws i) | (i, lw) <- M.toAscList lws, lwSession lw == Just n ]

-- | Session-name base for a directory: its basename ("shell" when empty).
sessionBase :: FilePath -> Text
sessionBase dir = case T.pack (takeFileName (dropTrailingPathSeparator dir)) of
  "" -> "shell"
  t  -> t

-- | Bind a (sessionless) leksah window to its backing tmux session — the
-- moment its first terminal pane arrives (⌘D beside a materialized view).
bindLwSession :: Text -> Text -> IO ()
bindLwSession lwi sid = withApp $ \app ->
    modifyCell (appUi app) (leksahWindows %~
        M.adjust (\lw -> lw { lwSession = Just sid }) lwi)

-- | Mint a fresh single-pane leksah window in the shared map (advancing the
-- id minter) and return its id.  IO-side — the open paths run in forked
-- handlers; the tab is placed by 'requestLocalTerm' (or the reconcile's tab
-- sync).  'Nothing' before the global 'App' exists.
mintLeksahWindow :: Maybe Text -> PaneContent -> IO (Maybe Text)
mintLeksahWindow = mintLeksahWindowIn Nothing

-- | 'mintLeksahWindow', with the new tab placed in OS window @target@ in the
-- SAME cell write (when that window exists).  Placing it later — via the term
-- request or the reconcile's 'syncLwTabs' — means "whichever window is active
-- by then", which is not necessarily the window that asked.
--
-- A minted window's session is also recorded in 'freshSessionsRef', so a
-- pane-tree poll taken before the session existed can't prune it (see
-- 'freshSessionsFor').
mintLeksahWindowIn :: Maybe WindowId -> Maybe Text -> PaneContent -> IO (Maybe Text)
mintLeksahWindowIn target msess pc = getGlobalApp >>= \case
    Nothing  -> return Nothing
    Just app -> do
      forM_ msess $ \s -> do
        now <- getCurrentTime
        atomicModifyIORef' freshSessionsRef (\m -> (M.insert s now m, ()))
      fmap Just . stateCell (appUi app) $ \i ->
        let n   = i ^. nextLeksahWin
            lwi = lwIdText n
            place = case target of
              Just w | w `M.member` (i ^. webWindows) ->
                webWindows %~ moveTabTo w (LeksahWinKey lwi)
              _ -> id
        in ( i & nextLeksahWin .~ (n + 1)
               & leksahWindows %~ M.insert lwi (singlePaneWindow msess pc)
               & place
           , lwi )

-- | Sessions a leksah window was minted for, with the mint time.
--
-- The eager mint ('mintLeksahWindow') races the reconcile: each OS window
-- polls the pane tree on its own forked thread, so a poll that STARTED before
-- the new tmux session existed can finish after the mint — and
-- 'reconcileWindows' would read the session's absence as "it died", drop the
-- leksah window, then re-adopt the session on the next poll as a stray with a
-- NEW id in whichever OS window is active.  For File ▸ New Window that emptied
-- the new window, and the never-empty-window rule closed it a moment after it
-- appeared.  Polls finish out of order, so seeing the session in one tree
-- doesn't prove later trees are newer; the protection is a fixed grace period.
-- | Serialises 'openRemoteSession''s resolve-then-mint.
{-# NOINLINE remoteOpenLock #-}
remoteOpenLock :: MVar ()
remoteOpenLock = unsafePerformIO (newMVar ())

{-# NOINLINE freshSessionsRef #-}
freshSessionsRef :: IORef (M.Map Text UTCTime)
freshSessionsRef = unsafePerformIO (newIORef M.empty)

-- | The sessions still inside their grace period (expiring the rest).  A
-- session that genuinely dies straight away lingers at most this long.
freshSessionsFor :: IO (S.Set Text)
freshSessionsFor = do
  now <- getCurrentTime
  atomicModifyIORef' freshSessionsRef $ \m ->
    let m' = M.filter (\t -> diffUTCTime now t < 10) m
    in (m', M.keysSet m')

-- | Keep every OS window's tab list consistent with the leksah-window map:
-- prune tabs whose window is gone (falling the active tab back to the next
-- one), and append a tab for any window in the map that no OS window shows.
-- Runs at the end of 'applyReconcile' and after every cross-window pane move
-- (which can dissolve an emptied source window with no tmux change to wake
-- the reconcile).
syncLwTabs :: WebUi -> WebUi
syncLwTabs i0 =
  let -- A nested leaf whose child window has gone (its pane died, or moved
      -- out of it) goes too — whichever pass or move removed the child, and
      -- even when the parent is on another server's reconcile.
      prune lws0 = M.mapMaybe (\lw ->
        let dead = [ l | (l, PaneContent (PaneNested c) _) <- M.toList (lwPanes lw)
                       , not (c `M.member` lws0) ]
        in if null dead then Just lw else foldM (flip withoutLeaf) lw dead) lws0
      i = i0 & leksahWindows %~ prune
      lws = i ^. leksahWindows
      -- A CHILD window (shown inside another window's 'PaneNested' leaf) has
      -- no tab of its own; an orphaned child (its parent leaf gone) is an
      -- ordinary window again and gets one.
      nested = S.fromList [ c | lw <- M.elems lws, PaneContent (PaneNested c) _ <- M.elems (lwPanes lw) ]
      liveTab k = case k of LeksahWinKey n -> n `M.member` lws && not (n `S.member` nested)
                            _              -> True
      pruneWin ww =
        let w0 = filter liveTab (_wwWide0 ww)
            act = case _wwActive ww of
              Just a | liveTab a -> Just a
              Just _             -> listToMaybe w0
              Nothing            -> Nothing
        in ww { _wwWide0 = w0, _wwActive = act }
      pruned = fmap pruneWin (i ^. webWindows)
      placed = S.fromList
        [ n | ww <- M.elems pruned, LeksahWinKey n <- _wwWide0 ww ]
      -- First OS window (id order) showing each session.
      sessionHome = M.fromListWith (\_ old -> old)
        [ (s, osW)
        | (osW, ww) <- M.toAscList pruned
        , LeksahWinKey n <- _wwWide0 ww
        , Just s <- [M.lookup n lws >>= lwSession] ]
      targetFor lw = case lwSession lw >>= (`M.lookup` sessionHome) of
        Just osW -> Just osW
        Nothing  -> case i ^. activeWindow of
          Just osW | osW `M.member` pruned -> Just osW
          _ -> listToMaybe (M.keys pruned)
      place ws (n, lw) = case targetFor lw of
        Nothing  -> ws
        Just osW -> M.adjust (\ww -> ww
          { _wwWide0  = _wwWide0 ww <> [LeksahWinKey n]
          , _wwActive = case _wwActive ww of
              Nothing -> Just (LeksahWinKey n)
              a       -> a
          }) osW ws
      final = foldl' place pruned
        [ (n, lw) | (n, lw) <- M.toAscList lws
        , not (n `S.member` placed), not (n `S.member` nested) ]
  in i & webWindows .~ final

-- | The ⌘-drag pane move's payload (leafDragJs delivers it as one JSON blob
-- on release or Escape): what was dragged, and where it was let go.
data LeafDragSrc = LDPane Text Int   -- ^ pane @leaf@ of leksah window @lw@
                 | LDTmuxPane Text Int Text
                     -- ^ ONE tmux pane (@%N@) of a multi-pane window living
                     -- in pane @leaf@ of leksah window @lw@ — joined into a
                     -- same-font destination window with tmux, broken out
                     -- into a fresh window + leaf otherwise
                 | LDTab Text        -- ^ a plain wide0 tab (its @show@-key)
  deriving (Eq, Show)

-- | One tmux PANE of a multi-pane window as the drop target — the thing a
-- 'DropSpec' cannot say, since a leksah leaf is a whole tmux window.  Picked in
-- the DOM by 'leafDragJs' (from the pane marker boxes, whose geometry is tmux's,
-- not the split tree's) and only ever trusted after the commit side has checked
-- that leaf @ttLeaf@ still holds a tmux window and that @ttPane@ is still one of
-- its panes; the pointer travels with it, so a stale pick degrades to the
-- ordinary leaf-level recompute.
data TmuxTarget = TmuxTarget
  { ttLeaf   :: Int
  , ttPane   :: Text                 -- ^ @%N@ — server-global
  , ttOrient :: SplitOrientation     -- ^ side-by-side or above/below
  , ttAfter  :: Bool                 -- ^ right\/below it, rather than left\/above
  } deriving (Eq, Show)

data LeafDragDst
  = LDDstPane Text (Double, Double) (Double, Double) (Maybe TmuxTarget)
      -- ^ inside leksah window @lw@: pointer px, container (w, h) px — the
      -- drop target is RECOMPUTED from these against the live tree — plus the
      -- tmux pane the pointer was aimed at, when it was aimed at one
  | LDDstTab Text                    -- ^ on a tab button (its @show@-key)
  | LDDstForeign                     -- ^ over ANOTHER OS window: that window
                                     --   commits the drop itself (it is the
                                     --   only one that knows its own geometry)
  | LDDstWindow                      -- ^ on an OS window's editor area but not
                                     --   on any leksah window — open the source
                                     --   as a NEW tab there.  The only way into
                                     --   a window that has no tabs at all.
  | LDDstNone (Maybe Text)           -- ^ nowhere / cancelled; the tab that was
                                     --   showing when the drag began (its
                                     --   @show@-key), to go back to
  deriving (Eq, Show)

parseLeafDrop :: Value -> Maybe (LeafDragSrc, LeafDragDst)
parseLeafDrop = AT.parseMaybe $ withObject "leafDrop" $ \o -> do
    src <- o .: "src" >>= withObject "src" (\s ->
             -- pane-carrying sources also have lw/leaf keys: try first
             (LDTmuxPane <$> s .: "lw" <*> s .: "leaf" <*> s .: "pane")
             <|> (LDPane <$> s .: "lw" <*> s .: "leaf")
             <|> (LDTab <$> s .: "tab"))
    dst <- o .: "dst" >>= dropDstP
    return (src, dst)

-- | The @dst@ half on its own — the shape a foreign window reports through
-- @leksahLeafDragCandidate@, which is the same object the owner would have sent.
dropDstP :: Value -> AT.Parser LeafDragDst
dropDstP = withObject "dst" (\d -> d .: "kind" >>= \k ->
             case k :: Text of
               "pane" -> LDDstPane <$> d .: "lw"
                           <*> ((,) <$> d .: "px" <*> d .: "py")
                           <*> ((,) <$> d .: "cw" <*> d .: "ch")
                           <*> optional (TmuxTarget
                                 <$> d .: "tleaf" <*> d .: "tpane"
                                 <*> ((\v -> if v then SplitV else SplitH)
                                        <$> d .: "tv")
                                 <*> d .: "tafter")
               "tab"  -> LDDstTab <$> d .: "tab"
               "foreign" -> pure LDDstForeign
               "window"  -> pure LDDstWindow
               _      -> LDDstNone <$> optional (d .: "restore"))

-- | The cross-window pane move — ONE pure step, so no intermediate state (an
-- unowned tmux window ripe for stray adoption, an emptied source window) is
-- ever observed by the reconcile or the persistence debounce.  The moved
-- pane's id is REMINTED in the destination ('LeafId's are per-window) and its
-- flip-MRU entry follows; a tmux pane landing in a SESSIONLESS destination
-- binds it to the source's session (when the sessions genuinely differ the
-- caller has already run 'moveTmuxWindow' under the conversion guard).  The
-- destination un-zooms so the arrival is visible; source focus falls to the
-- leaf absorbing the space.  Returns @i@ unchanged whenever a piece vanished
-- under the drag.  Callers compose 'syncLwTabs' after it.
moveLeafAcross :: Text -> LeafId -> Text -> DropSpec -> WebUi -> WebUi
moveLeafAcross srcLwId srcLeaf dstLwId spec i = fromMaybe i $ do
    guard (srcLwId /= dstLwId)
    slw <- M.lookup srcLwId lws
    dlw <- M.lookup dstLwId lws
    pc  <- M.lookup srcLeaf (lwPanes slw)
    let newId   = LeafId (lwNext dlw)
        dstTree = insertLeafAt spec newId (lwTree dlw)
    guard (newId `elem` treeLeafIds dstTree)
    let dlw' = dlw
          { lwTree    = dstTree
          , lwPanes   = M.insert newId pc (lwPanes dlw)
          , lwFocused = Just newId
          , lwZoomed  = Nothing
          , lwNext    = lwNext dlw + 1
          , lwSession = case pcKind pc of
              PaneTmux _ | isNothing (lwSession dlw) -> lwSession slw
              _                                      -> lwSession dlw
          }
        srcRes = withoutLeaf srcLeaf slw
        lws' = M.insert dstLwId dlw' $
          maybe (M.delete srcLwId lws) (\s -> M.insert srcLwId s lws) srcRes
        moveFlip fi = case (fi, newId) of
          (FlipView n l, LeafId newN)
            | n == srcLwId, LeafId l == srcLeaf -> FlipView dstLwId newN
          _ -> fi
    return $ i & leksahWindows .~ lws'
               & flipMru %~ map moveFlip
  where lws = i ^. leksahWindows

-- | The window whose leaf really has the focus: window @n@, or — when its
-- focused leaf is a nested child window — that child's (recursively).  What
-- the active terminal, ⌘D and the other focused-pane commands act on, so
-- that in a nested pane they go to the child's own session and connection.
focusedLwOf :: M.Map Text LeksahWindow -> Text -> Text
focusedLwOf lws = go (4 :: Int)
  where
    go 0 n = n
    go d n = case M.lookup n lws >>= \lw -> lwFocused lw >>= (`M.lookup` lwPanes lw) of
      Just (PaneContent (PaneNested c) _) | c `M.member` lws -> go (d - 1) c
      _ -> n

-- | Wrap tmux leaf @l@ of window @lwi@ into a fresh CHILD window on the same
-- session, leaving a 'PaneNested' leaf (same id, same font) in its place —
-- the content of that leaf can then move anywhere, even to a window on
-- another tmux server.  'False' (nothing changed) unless @l@ is a tmux leaf.
nestLeaf :: Text -> LeafId -> WebUi -> (WebUi, Bool)
nestLeaf lwi l i = case M.lookup lwi (i ^. leksahWindows) of
  Just lw | Just pc@(PaneContent (PaneTmux _) f) <- M.lookup l (lwPanes lw) ->
    let n = i ^. nextLeksahWin
        c = lwIdText n
        lw' = lw { lwPanes = M.insert l (PaneContent (PaneNested c) f) (lwPanes lw) }
    in ( i & nextLeksahWin .~ (n + 1)
           & leksahWindows %~ (M.insert lwi lw' . M.insert c (singlePaneWindow (lwSession lw) pc))
       , True )
  _ -> (i, False)

-- | A fresh child window for tmux window @w@ (on @lwi@'s session), shown by a
-- new 'PaneNested' leaf split off leaf @l@ of @lwi@; returns that leaf.
nestNewWindow :: Text -> LeafId -> Text -> WebUi -> (WebUi, Maybe LeafId)
nestNewWindow lwi l w i = case M.lookup lwi (i ^. leksahWindows) of
  Just lw | l `M.member` lwPanes lw ->
    let n = i ^. nextLeksahWin
        c = lwIdText n
        f = M.lookup l (lwPanes lw) >>= pcFontSize
        (newL, lw') = splitLeaf l SplitH True (PaneContent (PaneNested c) f) lw
        child = singlePaneWindow (lwSession lw) (PaneContent (PaneTmux w) f)
    in ( i & nextLeksahWin .~ (n + 1)
           & leksahWindows %~ (M.insert lwi lw' . M.insert c child)
       , Just newL )
  _ -> (i, Nothing)

-- | One leksah window without leaf @l@: focus falls to the leaf absorbing its
-- space, and 'Nothing' means that was the last pane, so the whole leksah window
-- dissolves (compose 'syncLwTabs' to prune its tab).  The source half of
-- 'moveLeafAcross' — also what a drop that empties a tmux window needs, since
-- tmux deletes the window under us and the leaf has nothing left to show.
withoutLeaf :: LeafId -> LeksahWindow -> Maybe LeksahWindow
withoutLeaf l lw = detachLeaf l (lwTree lw) <&> \t' -> lw
  { lwTree    = t'
  , lwPanes   = M.delete l (lwPanes lw)
  , lwFocused = if lwFocused lw == Just l
      then successorLeaf (/= l) l (lwTree lw) <|> listToMaybe (treeLeafIds t')
      else lwFocused lw
  , lwZoomed  = if lwZoomed lw == Just l then Nothing else lwZoomed lw
  }

-- | Merge every run of adjacent same-font tmux windows in one leksah
-- window's split tree into single tmux windows ('consolidateGroups'): the
-- first window of each run survives, the others' panes are moved into it,
-- and the combined tmux layout — each old window's internal layout re-fitted
-- to its leaf's share — is applied in one 'selectWindowLayout'.  Runs after
-- ⌘-drag drops, after leaf font changes (the complement of the font
-- convert's isolate-first step), and once over every window at session
-- restore, upholding the invariant: leksah splits exist only at font
-- boundaries and around view panes.  Serialized by 'consolidateLock'
-- (drop handlers, font changes and the restore sweep would otherwise
-- interleave surgery on one window); the tmux moves + the model edit run
-- under the conversion guard so the reconcile never sees the half-moved
-- state (a drained window dies with its last pane).  Skipped while zoomed —
-- restructuring under a zoom would yank the zoomed pane around.
consolidateLw :: Text -> IO ()
consolidateLw lwId = withMVar consolidateLock $ \_ ->
  withApp (\app -> do
    lws0 <- view leksahWindows <$> readCell (appUi app)
    defFont <- fcMonoSize . cfgFont <$> currentConfig (appConfig app)
    case M.lookup lwId lws0 of
      Just lw | Nothing <- lwZoomed lw ->
        forM_ (consolidateGroups defFont (lwPanes lw) (lwTree lw)) $ \g ->
          case mgLeaves g of
            allLs@((survivorLeaf, survivorWin) : rest@(_ : _)) -> do
              mlays <- forM allLs $ \(l, w) ->
                  fmap ((,) l) . (parseWindowLayout =<<)
                    <$> windowLayoutString w
              case buildCombined . M.fromList =<< sequence mlays of
                Nothing -> return ()   -- a window vanished under the pass
                Just combined -> do
                  -- Where the keyboard is (the session's active pane):
                  -- re-selected below so focus can't drift.
                  mact <- maybe (return Nothing) activePaneId (lwSession lw)
                  beginConversion
                  forM_ rest $ \(_, w) ->
                      panesOfWindow w >>= mapM_ (`movePaneToPane` survivorWin)
                  -- A custom select-layout assigns its cells to the window's
                  -- panes by INDEX ORDER — the pane ids in the string are
                  -- informational — and move-pane splices arrivals next to
                  -- the target's active pane, so first force the pane order
                  -- to the combined layout's leaf order or every pane lands
                  -- in some other pane's cell.
                  actual <- panesOfWindow survivorWin
                  let sortSwaps _ [] = []
                      sortSwaps [] _ = []
                      sortSwaps (cur : acts) (want : wants)
                        | cur == want = sortSwaps acts wants
                        | otherwise   = (cur, want) : sortSwaps
                            (map (\p -> if p == want then cur else p) acts)
                            wants
                  -- (the layout string's pane ids are RAW; 'panesOfWindow'
                  -- answers in the model's server-qualified form)
                  forM_ (sortSwaps actual
                           (map (qualifyTmuxId (serverOfTabKey survivorWin))
                                (cellPanes combined)))
                        (uncurry swapTmuxPanes)
                  selectWindowLayout survivorWin (printWindowLayout combined)
                  -- Land tmux focus BEFORE the model edit: the focus
                  -- reconciler resolves the window's active pane when
                  -- lwFocused changes, and must already see the user's pane
                  -- active (selecting afterwards raced it, and losing that
                  -- race dropped the keyboard on the wrong pane).
                  forM_ mact selectTmuxPaneId
                  modifyCell (appUi app) $ leksahWindows %~
                    M.adjust (\lw' -> lw'
                      { lwTree    = collapseGroup (map fst allLs) (lwTree lw')
                      , lwPanes   = foldr (M.delete . fst) (lwPanes lw') rest
                      , lwFocused = case lwFocused lw' of
                          Just f | f `elem` map fst rest -> Just survivorLeaf
                          x -> x }) lwId
                  endConversion
                  -- The moved panes' xterms REBUILD under the survivor's
                  -- widget; the reconciler's bounded retry can expire
                  -- against the OLD (still-registered) xterm and drop the
                  -- keyboard on <body>.  The sticky focus request's ladder
                  -- (0.15–5s, gated on this being the on-screen terminal)
                  -- keeps trying until the keyboard actually lands.
                  focusTerminalPane lwId
              where
                buildCombined lays = build (mgTree g)
                  where
                    build (SplitLeaf l)    = M.lookup l lays
                    build (SplitNode o cs) = do
                        ks <- mapM (\(s, c) -> (,) s <$> build c) cs
                        pure (combineCells (o == SplitH) ks)
            _ -> return ()
      _ -> return ())

-- | Run 'consolidateLw' over every leksah window (a drop or restore can
-- create same-font adjacency anywhere, and the pass is idempotent and free
-- when nothing matches).
consolidateAll :: IO ()
consolidateAll = withApp $ \app -> do
    lws <- view leksahWindows <$> readCell (appUi app)
    mapM_ consolidateLw (M.keys lws)


#if defined(ghcjs_HOST_OS)
-- | The JS backend has no sockets (and no Network.Socket import above); the
-- native no-op wrapper is reproduced here so 'newIDE' reads the same.
withSocketsDo :: IO a -> IO a
withSocketsDo = id

-- | No criterion-measurement on the JS backend (its cycle-counter cbits
-- don't build); nothing in the browser reads the timer it would initialise.
initializeTime :: IO ()
initializeTime = return ()
#endif

-- | Background-build trigger: the editors' change events drop a token here
-- (coalescing into an already-set slot); a drain forked in 'newIDE' runs
-- 'buildActiveTarget' for each token while the background-build setting is
-- on.  Process-global so the reflex fold can reach it without threading.
{-# NOINLINE triggerBuildVar #-}
triggerBuildVar :: MVar ()
triggerBuildVar = unsafePerformIO newEmptyMVar

-- | The editors' change events run this 'AppAction': poke the background
-- build (the drain reads the config and refuses while one runs).
triggerBackgroundBuild :: AppAction
triggerBackgroundBuild _ = void (tryPutMVar triggerBuildVar ())

-- | Shape a pure UI-model edit as an 'AppAction' — what the shared-state
-- mutation arms of the reflex action fold produce.
overUi :: (WebUi -> WebUi) -> AppAction
overUi f app = modifyCell (appUi app) f

-- | First 'Bool': whether to render the web menu bar (hidden for
-- @leksah-wkwebview@, which has a native macOS menu).  Second 'Bool':
-- develop-leksah mode — exit with code 2 when the leksah package is rebuilt in
-- the IDE, so a wrapper (leksah-nix.sh) can rebuild and relaunch.
newIDE :: Bool -> Bool -> Bool -> (JSM () -> IO ()) -> IO ()
newIDE showMenubar macTitlebar developLeksah runJs = do
  metaLog "boot: newIDE enter"
#if !defined(ghcjs_HOST_OS)
  -- Both ways this runs default to ONE capability — ghci (no way to hand the
  -- repl RTS options; see leksah.sh) and the compiled exe (-with-rtsopts has
  -- no -N) — so the reflex frame threads, the tmux readers and the boot-time
  -- metadata scan all time-share a single core: measured 48s from skeleton to
  -- first terminal content, all of it the (interpreted) metadata scan starving
  -- the frame thread.  Spread out at runtime instead; skip when -N was given
  -- explicitly (numCapabilities > 1) so a user override still wins.
  when rtsSupportsBoundThreads $ do
    caps <- getNumCapabilities
    when (caps == 1) $ do
      n <- getNumProcessors
      let caps' = min 8 (max 2 n)
      setNumCapabilities caps'
      metaLog ("boot: setNumCapabilities " <> show caps'
               <> " (of " <> show n <> " processors)")
#endif
  -- Before anything is forked: remember which threads pre-date this run, so a
  -- ghci teardown can reap exactly the ones this run creates (and never ghci's
  -- own).  This is what stops each :reload leaking the previous run's whole IDE
  -- state — see 'IDE.Web.GhciMode.killAppThreads'.
  recordPreRunThreads
  -- Browser-hosted (warp / web demo) exactly when the web menu bar shows;
  -- recorded process-globally for deeply nested readers (tab flip hints).
  setBrowserHosted showMenubar
  -- The Changes / file-tree / workspace panes poll `git status` and `git diff`
  -- every few seconds; those refresh the index and so take .git/index.lock,
  -- contending with git commands the user (or an agent) runs in a terminal.
  -- GIT_OPTIONAL_LOCKS=0 makes git skip that optional index-refresh lock for
  -- read-only operations (write locks for commit/add etc. are unaffected), so
  -- the pollers no longer fight foreground git.  Inherited by every child git.
  setEnv "GIT_OPTIONAL_LOCKS" "0"
  -- The bundled JS (cm6, xterm) is UTF-8 and read with locale-dependent
  -- readFile; force UTF-8 so a C/POSIX locale (headless/CI) can't break it.
  setLocaleEncoding utf8
  -- stderr defaults to NoBuffering, so concurrent diagnostic writes from many
  -- threads (wlog, [MUT], [meta], focus) interleave char-by-char.  LineBuffering
  -- makes each hPutStrLn atomic under GHC's handle lock, keeping log lines whole.
  IO.hSetBuffering IO.stderr IO.LineBuffering
#if defined(ghcjs_HOST_OS)
  -- In the browser stdout is BLOCK-buffered: putStrLn diagnostics sit in the
  -- buffer until it fills, so console ordering lies and a crash swallows the
  -- tail.  LineBuffering flushes each line as one console write (NoBuffering
  -- would emit one console line PER CHARACTER).
  IO.hSetBuffering IO.stdout IO.LineBuffering
#endif
  initializeTime
  withSocketsDo $ do
      -- The services: config (settings.json already loaded, with any parse
      -- error carried in 'appConfigError'), build log, problems, workspace,
      -- builder, watch, the UI cell — one 'App' wires them together.
      app <- newApp developLeksah
      setGlobalApp app   -- so the native menus / socket verbs can run commands
      metaLog "boot: app services created"
#if defined(ghcjs_HOST_OS)
      -- Browser demo tweak: ⌘-held shortcut badges on (the default config has
      -- them off, and there is no settings file to turn them on).  Cell-only —
      -- there is no disk to save to in the browser.
      do cfg0 <- currentConfig (appConfig app)
         writeCell (configCell (appConfig app))
             cfg0 { cfgUi = (cfgUi cfg0) { uiShortcutBadges = True } }
#endif
      -- Resolve keybindings.json against the command registry; problems land
      -- in the build log below (with the settings-file error, if any).
      (_, kbWarns) <- loadKeybindings allCommands
      metaLog "boot: keybindings read"
      -- Config problems noticed at boot: broken settings file, keybindings
      -- issues, duplicate registry ids — user-visible one-liners in the log.
      forM_ (appConfigError app) $ \e ->
          appNote app ("Error reading settings (using defaults): " <> e)
      mapM_ (appNote app) kbWarns
      unless (null duplicateCommandIds) $
          appNote app ("Duplicate command ids in the registry: "
                       <> T.intercalate ", " duplicateCommandIds)
#if !defined(ghcjs_HOST_OS)
      -- Saving keybindings.json applies it live (the DOM keymap, the menus
      -- and the Shortcuts pane all follow the table).  Warnings from THESE
      -- reloads go nowhere visible - Edit > Reload Keybindings logs them.
      _ <- liftIO . try $ do
          kbPath <- keybindingsFilePath
          createDirectoryIfMissing True (takeDirectory kbPath)
          void $ watchDir (wManager (appWatch app)) (takeDirectory kbPath)
              ((== kbPath) . eventPath)
              (const . void $ loadKeybindings allCommands)
        :: IO (Either SomeException ())
#endif
      -- Background-build drain: editor changes drop a token on
      -- 'triggerBuildVar' (via the reflex action fold); build the active
      -- target while the background-build setting is on.
      _ <- liftIO . forkIO . forever $ do
          takeMVar triggerBuildVar
          cfg <- currentConfig (appConfig app)
          when (bcBackground (cfgBuild cfg)) $
              buildActiveTarget (appBuilder app)
      -- Frontend↔backend bridge (UI-split stage 1, see IDE.Web.Bridge): here
      -- both halves share this RTS, so the seam is a direct in-process pair.
      -- The backend end serves the proof endpoints; the frontend end's are
      -- registered per window in 'jsMain'.
      liftIO $ do
        (feBr, beBr) <- newDirectBridge
        setFrontendBridge feBr
        setBackendBridge beBr
        exposeBackendProofEndpoints beBr
#if !defined(ghcjs_HOST_OS)
      liftIO $ startCmdServer app   -- control socket for the leksah-cmd CLI
#endif
      -- Single process-wide drains for the "act on the active window" bridges
      -- (close/save/find/prefs/open-file); each window's network registers its
      -- triggers via 'registerWindowBridge' and the drain routes to the frontmost.
      liftIO $ startWindowBridgeDrains app
#if !defined(ghcjs_HOST_OS)
      -- The one poll of the live Claude Code sessions, feeding every status
      -- surface: the in-page traffic light (each window pulls it on its tick,
      -- see 'statusLightJs') and, on macOS, the menu-bar status item (pushed —
      -- IDE.Web.MacMenu registers a handler).  Titles come from 'agentTitles',
      -- so those two and the Agents pane all name a session the way the agent
      -- named itself.  Killed at ghci teardown, or every :reload would leave
      -- another poll running.
      liftIO $ do
        tid <- startClaudeStatusPoll agentTitleSources agentsHeld
        when ghciMode $ registerGhciCleanupNamed "claude-status-poll" (killThread tid)
        -- The agents on the hosts whose leksah tmux server this leksah shares
        -- (remote.tmuxSockets): one ssh snapshot per host every few seconds,
        -- which the status poll and the Agents pane read.
        setRemoteEventHandler remoteAgentEvent
        setRemoteClaudeLauncher runRemoteClaudeCmd
        rtid <- startRemoteAgentsPoll
        ltid <- startLocalEventsPoll
        when ghciMode $ registerGhciCleanupNamed "local-events-poll" (killThread ltid)
        -- …and tell a leksah on another machine showing this one that a
        -- leksah runs here (its Workspace tree's server node).
        atid <- startAliveWriter
        when ghciMode $ registerGhciCleanupNamed "alive-writer" (killThread atid)
        when ghciMode $ registerGhciCleanupNamed "remote-agents-poll" (killThread rtid)
        -- Which agents are running, and — after a restart, or leksah's tmux
        -- server dying — which were interrupted (the Agents pane's ↻ cards
        -- and its "Resume all" offer).  Once now, then on every change of the
        -- live set; off the poll thread, as push handlers must be quick.
        registerClaudeStatusPush (\_ -> void (forkIO syncAgentLiveness))
#endif
#if !defined(ghcjs_HOST_OS)
      -- Detach control-mode clients left over from previous runs BEFORE any
      -- terminal attaches: they wedge on leksah exit, stay counted as attached,
      -- and their stale 80x24 sizes clamp every window they're attached to.
      liftIO reapControlClients
      -- Shared windows get the smallest size any leksah showing one wants
      -- ('IDE.Web.TmuxServer.fitWindowScript'), refitted when a viewer
      -- leaves: on every launch, as the server may outlive many of them.
      liftIO $ do
        installFitScript
        void $ tmuxRunOn LocalServer
          [ "set-hook", "-g", "client-detached", "run-shell -b 'sh ~/.leksah/fit-window.sh >/dev/null 2>&1; true'" ] ""
        -- What a leksah on another machine needs to launch an agent here
        -- with this one's hooks and leksah-cmd ('remoteAgentFlags').
        void $ forkIO prepareAgentLaunchFiles
#endif
#if !defined(ghcjs_HOST_OS)
      -- GC monitor (needs +RTS -T, set via -with-rtsopts): log every major
      -- collection with its pause to stderr, so UI hitches can be correlated
      -- with GC (or ruled out) by watching the leksah-nix.sh window.
      -- (JS backend: getRTSStatsEnabled has no JS-RTS shim.)
      --
      -- It also asks for a heap census every 10 minutes of WALL-CLOCK time.
      -- That is a no-op unless leksah was started with a heap-profiling mode
      -- (leksah.sh passes +RTS -hT; see LEKSAH_HEAP_CENSUS there).  The
      -- RTS's own -i interval counts only the time it is busy, and an IDE is
      -- mostly idle, so on its own it may not sample for hours.
      _ <- liftIO . forkIO $ do
          enabled <- getRTSStatsEnabled
          when enabled $ do
              let loop tick prevMajor = do
                      when (tick > 0 && tick `mod` censusEvery == (0 :: Int)) requestHeapCensus
                      s <- getRTSStats
                      let mg = major_gcs s
                          d  = gc s
                          ms :: Integral n => n -> Double
                          ms n = fromIntegral n / 1e6
                      when (mg /= prevMajor) . IO.hPutStrLn IO.stderr $
                          "RTS: major GC #" <> show mg
                          <> " pause=" <> show (round (ms (gcdetails_elapsed_ns d)) :: Int) <> "ms"
                          <> " live=" <> show (gcdetails_live_bytes d `div` (1024 * 1024)) <> "MB"
                      threadDelay 250000
                      loop (tick + 1) mg
                  censusEvery = 10 * 60 * 4   -- 10 minutes of 250ms ticks
              loop 0 0
#endif
      -- Develop mode: rebuilding the leksah package in the IDE triggers
      -- QuitToRestart.  The Gtk front end handles that via its application; the
      -- web front ends have no such hook, so exit with code 2 and let the
      -- wrapper (leksah-nix.sh) rebuild and relaunch.
      -- Terminate language servers on a rebuild/restart.  In ghci mode this
      -- runs from 'stopForGhci' before the @:reload@ wipes the registry, so a
      -- fresh @:main@ no longer orphans the previous run's HLS/nixd processes
      -- (the pile-up: each rebuild spawned new ones and nothing killed the old,
      -- all under the long-lived ghci process).  NOT gated on develop mode —
      -- the ghci session leaks servers regardless of how it was launched.
      liftIO $ when ghciMode $ registerGhciCleanupNamed "lsp-servers" shutdownServers
      when developLeksah $ do
          liftIO . setRestartHandler $ do
              -- `leksah-cmd rebuild-self --no-restart` (IDE-build path) arms
              -- this so a successful self-build lands on disk without the
              -- restart; the next restart request behaves normally.
              suppress <- atomicModifyIORef' suppressNextRestart (\s -> (False, s))
              if suppress
                then putStrLn "leksah: restart suppressed (rebuild-self --no-restart)"
                -- ghci mode: never exit the process (it IS the ghci
                -- session) — tear down and return to the prompt instead.
                -- Handoff: the in-IDE build already ran, so hand off with no
                -- rebuild and stay up until the successor is ready.
                else if ghciMode then stopForGhci
                     else if handoffEnabled then requestHandoff True
                     else shutdownServers >> exitImmediately (ExitFailure 2)
          -- External relaunch trigger (dev-relaunch.sh): poll for a request
          -- file and exit(2) so leksah-nix.sh's loop rebuilds and relaunches.
          -- We poll rather than catch a signal because the native run loop makes
          -- signal handlers unreliable here, whereas forkIO threads run fine
          -- (the terminals rely on them).
          liftIO $ do
              home <- getHomeDirectory
              let trigger = home </> ".leksah" </> "relaunch-request"
              -- Drop any stale request first, so we don't relaunch in a loop.
              removeFile trigger `catch` \(_ :: SomeException) -> return ()
              void . forkIO . forever $ do
                  threadDelay 400000
                  there <- doesFileExist trigger
                  when there $ do
                      removeFile trigger `catch` \(_ :: SomeException) -> return ()
                      if ghciMode then stopForGhci
                                  else if handoffEnabled then requestHandoff False
                                  else shutdownServers >> exitImmediately (ExitFailure 2)
#if defined(ghcjs_HOST_OS)
      -- The browser demo's workspace lives in the page-seeded mock tree
      -- (window.leksahDemoFiles → IDE.Web.FS).
      let mbWorkspace = Just "/demo/demo.leksah-workspace"
#else
      -- The workspace that was open last time, as remembered in
      -- web-session.json.  Workspace files are per-user (and untracked), so
      -- there is no default: none remembered, or one that has since gone,
      -- starts with no workspace and the Welcome page's Add Project….
      mbWorkspace <- liftIO $ do
        remembered <- (>>= wsWorkspace) <$> readWebSession
        case remembered of
          Nothing -> return Nothing
          Just p | isRemotePath p -> return (Just p)
                 | otherwise -> do
            there <- doesFileExist p
            unless there $ appNote app
              ("The last workspace, " <> T.pack p <> ", no longer exists")
            return (if there then Just p else Nothing)
#endif
      forM_ mbWorkspace $ \filePath -> do
        metaLog ("boot: reading workspace " <> filePath)
        -- The old @.lkshw@ v4 format is dead: a stored session pointing at
        -- one means "no workspace" (plus a visible note); a workspace file
        -- path loads through the workspace service (projects enumerate in
        -- the background, the cell updates as results land).
        liftIO $ if ".lkshw" `isSuffixOf` filePath
            then appNote app (T.pack filePath
                   <> " is the retired .lkshw workspace format — open a"
                   <> " .leksah-workspace workspace instead")
            else (wsOpenFile (appWorkspace app) filePath
                    `catch` \(e :: SomeException) ->
                        appNote app ("Can't load workspace file "
                                     <> T.pack filePath <> ": " <> T.pack (show e)))
        metaLog "boot: workspace read"
      -- Multi-window restore: read the saved session and SEED every saved
      -- window's per-window state (wide0 tabs — terminals filtered to still-live
      -- tmux sessions — plus its side/bottom visibility) into the shared MVar
      -- BEFORE any reflex network attaches, so each window renders its own wide0
      -- directly (editors instantiate via 'makeEditor').  Positions persist
      -- natively (Cocoa per-window frame autosave), so none are stored here.
      liftIO $ do
        mbSession <- readWebSession
#if defined(ghcjs_HOST_OS)
        -- Browser demo: the canned sessions from the page (see
        -- IDE.Web.DemoTerminals) stand in for live tmux sessions.  Seed the
        -- leksah windows directly, all SESSIONLESS where they hold views
        -- (rendered by the shared 'sessionlessLwWidget', draggable with
        -- ⌘-drag):
        --
        --   * the showcase, first and active: a browser pane running the
        --     compiled game, with the canned agent working on it (Otter, a
        --     transcript 34 columns, narrow enough for the home page's embedded demo)
        --     in a terminal leaf beside it;
        --   * the game's source, in a window of its own;
        --   * one single-pane window per remaining canned session.
        --
        -- Owning the canned sessions here also keeps the reconcile's
        -- stray-adoption pass from minting a SECOND window (and tab) for each
        -- of them; the showcase's agent is owned by its terminal VIEW leaf
        -- (see 'viewLeafSessions').
        allTerms <- demoTerminals
        let agentSid = fst <$> find ((== "Otter") . snd) allTerms
            liveTerms = [ t | t@(sid, _) <- allTerms, Just sid /= agentSid ]
        let showcase = case agentSid of
              Nothing -> singlePaneWindow Nothing
                           (PaneContent (PaneView (BrowserKey 1)) Nothing)
              Just sid -> LeksahWindow
                { lwSession = Nothing
                , lwTree    = SplitNode SplitH
                                [ (0.55, SplitLeaf (LeafId 0))
                                , (0.45, SplitLeaf (LeafId 1)) ]
                , lwPanes   = M.fromList
                    [ (LeafId 0, PaneContent (PaneView (BrowserKey 1)) Nothing)
                    , (LeafId 1, PaneContent (PaneView (TerminalKey sid)) Nothing) ]
                , lwFocused = Just (LeafId 0)
                , lwZoomed  = Nothing
                , lwNext    = 2 }
            source = singlePaneWindow Nothing
              (PaneContent (PaneView (EditorKey "/demo/breakout/app/Main.hs")) Nothing)
            termLws  = [ (lwIdText (i + 2), singlePaneWindow (Just sid)
                            (PaneContent (PaneTmux ("@" <> sid)) Nothing))
                       | (i, (sid, _)) <- zip [0 ..] liveTerms ]
            lws0     = M.fromList ((lwIdText 0, showcase) : (lwIdText 1, source) : termLws)
            nextSeed = 2 + length liveTerms
#else
        -- Leksah windows live ON their backing tmux sessions
        -- (@leksah_layout v2, one option per session); read them all in one
        -- call, then merge the SESSIONLESS ones (pure native views) from the
        -- web session file.  Reconciliation against each session's live
        -- windows happens later, once the pane tree has actually answered
        -- (never on "no data yet").
        (optLws, optNext) <- readLeksahWindows
        -- One-time migration cleanup: retire the idle backing-twin panes an
        -- older build left in tmux (their overlays no longer exist).
        void . forkIO $ cleanupStaleTwinPanes
        let sessionless = M.fromList
              [ (i, lw) | Just s <- [mbSession], Just lws <- [wsLeksahWindows s]
              , (i, lw) <- lws ]
            lws0     = M.union optLws sessionless   -- option wins a collision
            nextSeed = maximum (optNext
              : [ n + 1 | i <- M.keys lws0, Just n <- [lwIdNum i] ])
#endif
            -- Restored tab slots: LeksahWinKey tabs keep their place if the
            -- window survived the read; a v5 file's TerminalKey slot expands
            -- into that session's leksah windows (in id order).  Remote
            -- (ssh://) session tabs are session-lived and never restored, as
            -- before.  Sessions with live windows but no restored tab slot
            -- get tabs appended by the reconcile's tab sync.
            expandTab k = case k of
              LeksahWinKey n | n `M.member` lws0 -> [k]
                             | otherwise         -> []
              TerminalKey n  -> [ LeksahWinKey i
                                | (i, lw) <- M.toAscList lws0
                                , lwSession lw == Just n ]
              PreferencesKey -> []   -- transient, never restore
              ShortcutsKey   -> []   -- transient, never restore
              TeamKey        -> []   -- transient, never restore
              WelcomeKey{}   -> []   -- transient; re-minted when a window is empty
              GitLogKey{}    -> []   -- transient, never restore
              ReviewKey{}    -> []   -- transient, never restore
              TasksKey       -> []   -- transient, never restore
              PlanKey{}      -> []   -- transient, never restore
              CompareKey{}   -> []   -- transient, never restore
              _              -> [k]
#if defined(ghcjs_HOST_OS)
            -- One tab per seeded leksah window, the showcase window first and
            -- active (there is no saved web session in the browser).
            demoTabs = map LeksahWinKey (M.keys lws0)
            dfltWin  = WebWindowSession demoTabs (listToMaybe demoTabs)
                                        TallShow TallShow Nothing
            -- Both showcase leaves in the flipper order from the start, so its
            -- tab shows them as pane icons (the game and the agent's face),
            -- as any window with several panes does.
            dfltFlip = [ FlipView (lwIdText 0) l | l <- [0, 1] ]
#else
            dfltWin  = WebWindowSession [] Nothing TallShow TallShow Nothing
            dfltFlip = []
#endif
            wwsList  = case mbSession of
                         Just s | not (null (wsWindows s)) -> wsWindows s
                         _                                 -> [dfltWin]
            seeded   = M.fromList
              [ (WindowId i
                , WebWindow (nub (concatMap expandTab (wwsWide0 w)))
                            (wwsActive w >>= listToMaybe . expandTab)
                            (wwsTall w) (wwsWide1 w) Nothing
                            -- Clamped on the way IN as well as on the way out,
                            -- so a hand-edited or corrupt session file can't
                            -- restore a window at an unusable size.
                            (clampZoom (fromMaybe 100 (wwsZoom w))) False False)
              | (i, w) <- zip [0 ..] wwsList ]
            nWins    = length wwsList
        metaLog $ "boot: session + leksah windows read (" <> show nWins <> " window(s))"
        modifyCell (appUi app) $ \i ->
          i & webWindows .~ seeded & nextWindowId .~ nWins & activeWindow ?~ WindowId 0
            & leksahWindows .~ lws0
            & nextLeksahWin .~ nextSeed
            -- Restore the flipper MRU (buildFlipItems filters out any entries
            -- whose tab/pane no longer exists, so stale ones are harmless).
            & flipMru .~ fromMaybe dfltFlip (mbSession >>= wsFlipMru)
            -- Restore the per-pane AI-session bindings.  Entries for panes that
            -- are gone are pruned as panes close; entries naming a session that
            -- has since exited are KEPT (they get resumed on next use).
            & paneAISession .~ M.fromList (fromMaybe [] (mbSession >>= wsPaneAI))
            -- Restore per-tab font overrides (absent in older files → none).
            & tabFontSize .~ M.fromList (fromMaybe [] (mbSession >>= wsTabFonts))
        -- Ask native to create the windows past the first (the first is created
        -- by the wkwebview AppDelegate / warp connection and attached below).
        -- No-op on warp (no handler), which stays single-window.
        metaLog $ "boot: requesting native windows 1.." <> show (nWins - 1)
        mapM_ requestOpenWindow [1 .. nWins - 1]
      metaLog "boot: entering runJs (window 0 UI)"
      runJs $ jsMain showMenubar macTitlebar (Just (WindowId 0)) app

#if defined(ghcjs_HOST_OS)
-- | Entry point of the JS-backend front end (main/ghcjs/Main.hs): the shared
-- 'newIDE' → 'jsMain' pipeline, run directly against the hosting page's DOM.
-- Web menu bar on (there is no native menu), mac title bar off, develop mode
-- off (there is no wrapper loop to relaunch us).
browserMain :: IO ()
browserMain = newIDE True False False (JSW.run leksahPort)
#else
develMain :: IO ()
develMain = do
  dev <- elem "--develop-leksah" <$> getArgs
  newIDE True False dev (debugJSaddle leksahPort)

-- | Mode-B proof of the UI split (see IDE.Web.Bridge): serve the ghcjs demo
-- page in SPLIT mode — the page runs the frontend half compiled with the GHC
-- JS backend, while THIS native process runs only the backend half of the
-- bridge inside each connecting page's jsaddle context (no jsMain — the
-- frontend owns the DOM).  `leksah-warp --split-frontend`.
splitFrontendMain :: IO ()
splitFrontendMain = do
  dataDir <- getDataDir
  let site = dataDir </> "docs" </> "website"
  IO.hPutStrLn IO.stderr $
    "leksah split-frontend backend on http://127.0.0.1:" <> show leksahPort
    <> "/ (site root " <> site <> ")"
  serveLeksah leksahPort =<<
    jsaddleOr defaultConnectionOptions
              (bridgeBackendMain >> syncPoint)
              (\req sendResponse ->
        case (W.requestMethod req, W.pathInfo req) of
            -- The split page (the ghcjs demo page + the split flag +
            -- jsaddle.js) — served at the root so its root-absolute asset
            -- paths (/cm6, /pics, …) resolve against this server.
            ("GET", []) -> do
                 html <- LBS.readFile (site </> "try" </> "index-split.html")
                 sendResponse
                    $ W.responseLBS H.status200
                        [("Content-Type", "text/html; charset=utf-8")]
                      html
            ("GET", ["jsaddle.js"]) ->
                 sendResponse
                    $ W.responseLBS H.status200
                        [("Content-Type", "application/javascript")]
                    $ jsaddleJs False
            _ -> staticApp (defaultWebAppSettings site) req sendResponse)

-- | The backend half's per-page-context entry: attach the backend bridge
-- end to the page's @window.leksahBridge@, expose the proof endpoints, and
-- (off the jsaddle thread) handshake and push one notification across.
bridgeBackendMain :: JSM ()
bridgeBackendMain = do
  beBr <- newJsBridge BackendSide
  liftIO $ do
    setBackendBridge beBr
    exposeBackendProofEndpoints beBr
    void . forkIO $ do
      r <- helloHandshake beBr (HelloInfo bridgeProtocolVersion "native-backend" [])
      IO.hPutStrLn IO.stderr $ "[Bridge] backend handshake: " <> show r
      case r of
        Right _ -> do
          -- give the frontend's widget postBuild a moment to expose its
          -- showNotification endpoint, then prove backend→frontend push
          threadDelay 2000000
          nr <- call beBr "showNotification" [BText "hello from the native backend"]
          IO.hPutStrLn IO.stderr $ "[Bridge] backend→frontend notify: " <> show nr
        Left _ -> return ()
#endif

-- | The backend half's stage-1 proof endpoints, identical in dev (direct
-- bridge in 'newIDE') and split mode ('bridgeBackendMain').
exposeBackendProofEndpoints :: Bridge -> IO ()
exposeBackendProofEndpoints beBr = do
  exposeJSON beBr "echo" (return :: Value -> IO Value)
  expose beBr "fsReadFile" $ \case
    [BText fp] -> BBytes <$> fsReadFile (T.unpack fp)
    _ -> ioError (userError "fsReadFile: expected one path argument")

-- | The default per-window state a freshly-minted (or adopted-but-unseeded)
-- window inherits: no wide0 tabs, and side/bottom panes shown (visibility is
-- per-window session state; see 'IDE.Web.Model.WebWindow').
defaultWebWindow :: WebWindow
defaultWebWindow = WebWindow
  { _wwWide0 = [], _wwActive = Nothing
  , _wwTall = TallShow, _wwWide1 = TallShow, _wwFrame = Nothing
  , _wwZoom = 100, _wwRemote = False, _wwOffline = False }

-- | Allocate a fresh 'WindowId', seed a default 'WebWindow' for it, and make it
-- the active window if none is yet.  A cell write, so any already-open window
-- observes the new (empty) window immediately (e.g. in its flipper).
--
-- The new window INHERITS the zoom of the window it was opened from: someone
-- working at 125% because of their display wants every window that way, and
-- re-zooming each one by hand is the annoying half of a per-window setting.
mintWindowId :: App -> IO WindowId
mintWindowId app = stateCell (appUi app) $ \ui ->
  let n    = ui ^. nextWindowId
      wid  = WindowId n
      zoom = fromMaybe 100 $ do
               aw <- ui ^. activeWindow
               _wwZoom <$> M.lookup aw (ui ^. webWindows)
      ui'  = ui & nextWindowId .~ (n + 1)
                & webWindows %~ M.insert wid defaultWebWindow { _wwZoom = zoom }
                & activeWindow %~ Just . fromMaybe wid
  in (ui', wid)

-- | File ▸ New Window's 'mintWindowId': the new window starts with the side
-- and bottom panes the way the window it was opened from has them (the
-- toolbar toggle needs no copying — it lives in the shared @localStorage@),
-- and is marked to open a terminal rather than the Welcome pane.
mintNewWindow :: App -> IO WindowId
mintNewWindow app = do
  wid <- mintWindowId app
  modifyCell (appUi app) $ \ui ->
    let parent = do
          aw <- ui ^. activeWindow
          guard (aw /= wid)
          M.lookup aw (ui ^. webWindows)
        inherit ww = maybe ww (\p -> ww { _wwTall = _wwTall p, _wwWide1 = _wwWide1 p }) parent
    in ui & webWindows %~ M.adjust inherit wid
  atomicModifyIORef' freshWindowsRef (\ws -> (S.insert wid ws, ()))
  return wid

-- | Windows minted by 'mintNewWindow' that have not booted yet: an empty one
-- of these opens a terminal where any other empty window shows Welcome.
{-# NOINLINE freshWindowsRef #-}
freshWindowsRef :: IORef (S.Set WindowId)
freshWindowsRef = unsafePerformIO (newIORef S.empty)

-- | A window for a page on another machine (a phone, over the HTTPS
-- remote-access port): one more leksah window.  Never the Mac's window 0: a
-- phone given window 0 would fight the Mac over it (one active tab, one tmux
-- control client between them, each replacing the other's).  It starts at 100%
-- zoom whatever the Mac's window uses.  It is NOT made the key window: a
-- phone that merely connects (or reconnects, waking in a pocket) must not
-- take the Mac's ⌘-keys, menus and "bring here" away from the person at the
-- Mac.  The phone's page claims key when it is touched ('claimKeyWindow').
mintRemoteWindow :: App -> IO WindowId
mintRemoteWindow app = do
  wid <- mintWindowId app
  modifyCell (appUi app) $ \ui ->
    ui & webWindows %~ M.adjust (\ww -> ww { _wwZoom = 100, _wwRemote = True }) wid
  return wid

-- | The window for a phone's connection: the one it had before ('prevRemote',
-- kept in the page's localStorage), if leksah still has it, else a new one.
-- So a phone that went to another app, or to sleep, comes back to its own
-- window, terminals and all.  Each claim gets a new generation: the old
-- connection's 'remoteWindowGone' (often noticed AFTER the new one claims
-- the window) then leaves the window alone.
--
-- Never another client's window.  The id is only taken back from a page
-- told it in THIS run ('remoteRunId': ids start again from 1 after a
-- restart, so a phone remembering window 2 would otherwise claim a window
-- just given to another phone), and a window still connected only by the
-- client that last claimed it (@client@: the phone app's install, or a
-- browser tab — see the page's 'leksahClientId').  A window whose
-- connection has gone is anyone's who remembers it.  Claims are made one
-- at a time ('remoteClaimLock'): two pages arriving together would
-- otherwise both find a window free and both take it.
--
-- (A browser tab DUPLICATED from another copies its sessionStorage, and so
-- is the same client to us: it can share its original's window.  A page
-- has no reliable way to tell a duplicate from a reload.)
claimRemoteWindow :: App -> Maybe WindowId -> Text -> IO (WindowId, Int)
claimRemoteWindow app prev client = withMVar remoteClaimLock $ \_ -> do
  ui <- readCell (appUi app)
  owners <- readIORef remotePagesRef
  wid <- case prev of
    Just w | Just ww <- M.lookup w (ui ^. webWindows), _wwRemote ww
           , _wwOffline ww || M.lookup w owners == Just client -> do
      modifyCell (appUi app) (webWindows %~ M.adjust (\x -> x { _wwOffline = False }) w)
      return w
    _ -> mintRemoteWindow app
  atomicModifyIORef' remotePagesRef (\m -> (M.insert wid client m, ()))
  gen <- atomicModifyIORef' remoteGensRef $ \m ->
    let g = maybe 0 (+ 1) (M.lookup wid m) in (M.insert wid g m, g)
  return (wid, gen)

{-# NOINLINE remoteClaimLock #-}
remoteClaimLock :: MVar ()
remoteClaimLock = unsafePerformIO (newMVar ())

-- | The client that last claimed each remote window ('claimRemoteWindow').
{-# NOINLINE remotePagesRef #-}
remotePagesRef :: IORef (Map WindowId Text)
remotePagesRef = unsafePerformIO (newIORef M.empty)

-- | This run of leksah, as pages are told it with their window id: an id
-- remembered from an earlier run names nothing ('claimRemoteWindow').
{-# NOINLINE remoteRunId #-}
remoteRunId :: Text
remoteRunId = unsafePerformIO $
  T.pack . show . (round :: Double -> Integer) . (* 1000) . realToFrac <$> getPOSIXTime

-- | Generation of each remote window's latest connection ('claimRemoteWindow').
{-# NOINLINE remoteGensRef #-}
remoteGensRef :: IORef (Map WindowId Int)
remoteGensRef = unsafePerformIO (newIORef M.empty)

-- | Window @wid@'s page was touched: make it the key window.  A REMOTE
-- window that takes key from a Mac window remembers that window, and
-- 'remoteWindowGone' gives key back to it — not to whichever Mac window
-- happens to sort first.
claimKeyWindow :: WindowId -> AppAction
claimKeyWindow wid app = do
  (prev, remote) <- stateCell (appUi app) $ \ui ->
    let isRemote w = maybe False _wwRemote (M.lookup w (ui ^. webWindows))
    in (ui & activeWindow ?~ wid, (ui ^. activeWindow, isRemote))
  case prev of
    Just p | remote wid, p /= wid, not (remote p) ->
      atomicModifyIORef' remoteKeyPrevRef (\m -> (M.insert wid p m, ()))
    _ -> return ()

-- | The Mac window each remote window last took key from ('claimKeyWindow').
{-# NOINLINE remoteKeyPrevRef #-}
remoteKeyPrevRef :: IORef (Map WindowId WindowId)
remoteKeyPrevRef = unsafePerformIO (newIORef M.empty)

-- | Who gets key when remote window @wid@ goes: the Mac window it took key
-- from, if that is still open, else any Mac window, else (none left) @wid@.
keyAfterRemote :: WindowId -> Maybe WindowId -> WebUi -> Maybe WindowId
keyAfterRemote wid prev ui =
  let local w = maybe False (not . _wwRemote) (M.lookup w (ui ^. webWindows))
      others = [ w | (w, ww) <- M.toList (ui ^. webWindows), w /= wid, not (_wwRemote ww) ]
  in (prev >>= \p -> if local p then Just p else Nothing) <|> listToMaybe others

-- | How long a phone's window waits for the phone to come back, in seconds.
remoteWindowGrace :: Int
remoteWindowGrace = 10 * 60

-- | Connection generation @gen@ of remote window @wid@ has gone.  The window
-- stops being the key window at once (requests routed there would reach no
-- one), and is dropped after 'remoteWindowGrace' unless the phone has come
-- back to it by then.  (Its terminals' control clients have already gone with
-- the connection's scope; the Mac can take any of its terminals back
-- meanwhile, as from any window.)
remoteWindowGone :: App -> WindowId -> Int -> IO ()
remoteWindowGone app wid gen = do
  latest <- (== Just gen) . M.lookup wid <$> readIORef remoteGensRef
  when latest $ do
    prev <- M.lookup wid <$> readIORef remoteKeyPrevRef
    modifyCell (appUi app) $ \ui0 ->
      let ui = ui0 & webWindows %~ M.adjust (\x -> x { _wwOffline = True }) wid
      in case ui ^. activeWindow of
        Just a | a == wid -> ui & activeWindow .~ (keyAfterRemote wid prev ui <|> Just wid)
        _ -> ui
    void . forkIO $ do
      threadDelay (remoteWindowGrace * 1000000)
      still <- (== Just gen) . M.lookup wid <$> readIORef remoteGensRef
      when still $ do
        atomicModifyIORef' remoteGensRef (\m -> (M.delete wid m, ()))
        dropRemoteWindow app wid

-- | A remote window's connection has gone: forget the window.  Its tabs —
-- the files the phone opened, its terminals — move to the window that is key
-- after it (as File ▸ Close Window's 'closeWindowMerge' does), so nothing
-- opened on the phone vanishes from leksah.  'syncLwTabs' then squares the
-- terminals with their leksah windows (their tmux sessions live on).
dropRemoteWindow :: App -> WindowId -> IO ()
dropRemoteWindow app wid = do
  unregisterWindowBridge wid
  atomicModifyIORef' remotePagesRef (\m -> (M.delete wid m, ()))
  prev <- atomicModifyIORef' remoteKeyPrevRef (\m -> (M.delete wid m, M.lookup wid m))
  modifyCell (appUi app) $ \ui ->
    let rest = M.delete wid (ui ^. webWindows)
        key = case ui ^. activeWindow of
                Just a | a /= wid, M.member a rest -> Just a
                _ -> keyAfterRemote wid prev ui <|> listToMaybe (M.keys rest)
    in case (M.lookup wid (ui ^. webWindows), key) of
         (Just gone, Just target) -> syncLwTabs $
           ui & webWindows .~ M.adjust (mergeWide0 gone) target rest
              & activeWindow ?~ target
         _ -> ui

-- | Window @gone@'s wide0 tabs added to the end of window @tw@'s (a tab is in
-- one window only, so none is listed twice); @tw@ keeps its own active tab.
mergeWide0 :: WebWindow -> WebWindow -> WebWindow
mergeWide0 gone tw =
  tw { _wwWide0 = _wwWide0 tw ++ filter (\k -> k `notElem` _wwWide0 tw && not (isWelcome k)) (_wwWide0 gone)
     , _wwActive = _wwActive tw <|> (mfilter (not . isWelcome) (_wwActive gone)) }
  where isWelcome k = case k of WelcomeKey _ -> True; _ -> False

-- | The windows a session file keeps.  A remote (phone) window is not one of
-- them — the phone gets a new window when it next connects — but its tabs
-- are: they go to the first Mac window, as they would when the phone's
-- window is dropped ('dropRemoteWindow').
sessionWindows :: Map WindowId WebWindow -> [WebWindow]
sessionWindows wins =
  let (remote, local) = M.partition _wwRemote wins
      gone = defaultWebWindow { _wwWide0 = concatMap _wwWide0 (M.elems remote) }
  in case M.elems local of
       [] | M.null remote -> []
          | otherwise -> [gone]
       w : ws -> mergeWide0 gone w : ws

-- | Adopt a 'WindowId' the native side already created, ensuring its 'WebWindow'
-- exists (idempotent: keeps any entry the native seed already inserted).
adoptWindowId :: WindowId -> App -> IO ()
adoptWindowId wid app = modifyCell (appUi app) $ \ui ->
  ui & webWindows %~ M.insertWith (\_ old -> old) wid defaultWebWindow
     & activeWindow %~ Just . fromMaybe wid

-- | The wide0 (editor/terminal) state a window has before it is seeded — used
-- only as a 'M.findWithDefault' fallback (every live window is seeded first).
emptyWebWindow :: WebWindow
emptyWebWindow = WebWindow [] Nothing TallShow TallShow Nothing 100 False False

-- | Move wide0 tab @k@ into window @w@ as its new MRU-front active tab, removing
-- it from whichever window currently owns it.  This is how "open from the shared
-- side panes moves it into the acting window" and cross-window moves both work:
-- a wide0 tab belongs to exactly one window at a time.
moveTabTo :: WindowId -> TabKey -> Map WindowId WebWindow -> Map WindowId WebWindow
moveTabTo w k = M.mapWithKey $ \wid' ww ->
  if wid' == w
    then ww { _wwWide0 = k : filter (/= k) (_wwWide0 ww), _wwActive = Just k }
    else let w0' = filter (/= k) (_wwWide0 ww)
         in ww { _wwWide0 = w0'
               , _wwActive = if _wwActive ww == Just k then listToMaybe w0' else _wwActive ww }

-- | Float an already-owned wide0 tab to the MRU-front of window @w@ and make it
-- active.  No-op if @w@ doesn't own @k@ (so activating a side/bottom tab is safe).
activateWide0 :: WindowId -> TabKey -> Map WindowId WebWindow -> Map WindowId WebWindow
activateWide0 w k = M.adjust
  (\ww -> if k `elem` _wwWide0 ww
            then ww { _wwWide0 = k : filter (/= k) (_wwWide0 ww), _wwActive = Just k }
            else ww) w

-- | Remove wide0 tabs @ks@ from window @w@; if the active tab was among them,
-- fall back to the new MRU-front (the close-reselect rule).
closeWide0 :: WindowId -> [TabKey] -> Map WindowId WebWindow -> Map WindowId WebWindow
closeWide0 w ks = M.adjust
  (\ww -> let w0' = filter (`notElem` ks) (_wwWide0 ww)
          in ww { _wwWide0 = w0'
                , _wwActive = if maybe False (`elem` ks) (_wwActive ww)
                              then listToMaybe w0' else _wwActive ww }) w

-- | The user's pick from the ⌘W terminal pane close menu.
data TermCloseChoice = TCKill | TCHide | TCMove | TCCancel deriving Eq

-- | Each OS window gets its own vivid, stable hue derived from its id (golden-ish
-- step for good separation).  Used for the flipper border and the per-entry
-- window icons — the same formula lives in JS ('flipMirrorJs'), so a window's
-- colour is identical everywhere it appears.
windowHue :: WindowId -> Int
windowHue (WindowId n) = (n * 67) `mod` 360

windowColorCss :: WindowId -> Text
windowColorCss w = "hsl(" <> T.pack (show (windowHue w)) <> ",85%,55%)"

-- | Verbose multi-window diagnostic logging to stderr (lands in
-- ~/.leksah/leksah-nix-wkwebview.log).  Every line is tagged @LEK <time> [win N]@
-- so the two OS windows' event streams can be told apart and correlated; grep
-- @LEK@ to isolate.  Pure Haskell — no JS involved.
wlog :: MonadIO m => WindowId -> String -> m ()
wlog (WindowId n) msg = liftIO $ do
    t <- getCurrentTime
    let tod = takeWhile (/= ' ') . drop 11 $ show t   -- HH:MM:SS.sss
    IO.hPutStrLn IO.stderr ("LEK " <> tod <> " [win " <> show n <> "] " <> msg)

-- | The leksah window OWNING tmux window index @widx@ of session @s@: the
-- tree provides the index→@id mapping, the lw map the ownership.  'Nothing'
-- for windows no lw holds (a just-created stray for one poll tick, remote
-- sessions).  With several leksah windows on one session this is what gives
-- each its own flipper/tab identity — a pane promotes/selects ITS tab, not
-- the session's first.
paneOwnerLw :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> Text -> Int -> Maybe Text
paneOwnerLw lws tree s widx = do
    (_, wins) <- M.lookup s tree
    -- (the tree reports raw ids; a remote session's are qualified in the model)
    wid' <- qualifyTmuxId (serverOfTabKey s) . twId <$> find ((== widx) . twIndex) wins
    -- (a nested child's pane belongs to the window showing the child: the
    -- one with the tab, the button, the flipper identity)
    topLw lws <$> listToMaybe [ i | (i, lw) <- M.toAscList lws
                                  , lwSession lw == Just s
                                  , wid' `elem` lwWindowIds lw ]

-- | A tab key with a nested child window's resolved to its top-level window.
topKey :: WebUi -> TabKey -> TabKey
topKey i (LeksahWinKey n) = LeksahWinKey (topLw (i ^. leksahWindows) n)
topKey _ k                = k

-- | The window showing CHILD window @c@ in a 'PaneNested' leaf, and that leaf.
nestParent :: Map Text LeksahWindow -> Text -> Maybe (Text, LeafId)
nestParent lws c = listToMaybe
  [ (i, l) | (i, lw) <- M.toAscList lws
           , (l, PaneContent (PaneNested c') _) <- M.toAscList (lwPanes lw), c' == c ]

-- | The TOP-LEVEL window window @n@ is shown in — itself, or the window
-- holding it in a nested leaf (recursively).  Only top-level windows have
-- tabs, buttons and flipper identities.
topLw :: Map Text LeksahWindow -> Text -> Text
topLw lws = go (4 :: Int)
  where go 0 n = n
        go d n = maybe n (go (d - 1) . fst) (nestParent lws n)

-- | Focusing leaf @l@ of window @i@: that, plus — in every window enclosing
-- @i@ through nested leaves — the nested leaf that shows it.
focusChain :: Map Text LeksahWindow -> Text -> LeafId -> [(Text, LeafId)]
focusChain lws = go (4 :: Int)
  where go 0 i l = [(i, l)]
        go d i l = (i, l) : maybe [] (uncurry (go (d - 1))) (nestParent lws i)

-- | The (leksah window, leaf) holding a 'FlipPane' target's tmux window: the
-- flip's window INDEX resolved to a window id in the tree, then to the leaf
-- that owns it.  Used by the flip commit to write 'lwFocused' up front.
flipPaneLeaf :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> Text -> Int -> Maybe (Text, LeafId)
flipPaneLeaf lws tree s widx = do
    (_, wins) <- M.lookup s tree
    wid' <- qualifyTmuxId (serverOfTabKey s) . twId <$> find ((== widx) . twIndex) wins
    windowOwner wid' lws

-- | The lw's focused tmux window (or its first one, when the focused leaf is
-- a view pane), resolved in the tree.  What a leksah-window tab's icon and
-- ⌘1…P pane numbering key on.
lwFocusedWindow :: Map Text (Text, [TmuxWindow]) -> LeksahWindow -> Maybe TmuxWindow
lwFocusedWindow tree lw = do
    s <- lwSession lw
    (_, wins) <- M.lookup s tree
    let wids = [ w | l <- maybe [] (:[]) (lwFocused lw) ++ treeLeafIds (lwTree lw)
                   , Just (PaneContent (PaneTmux w) _) <- [M.lookup l (lwPanes lw)] ]
    listToMaybe [ win | w <- wids, win <- wins, twId win == rawTmuxId w ]

-- | Which OS window a flip item currently lives in (the window whose wide0 owns
-- its tab key), if any.  A pane belongs to the window showing its OWNING leksah
-- window when the tree resolves one (falling back to any of its session's tabs,
-- or its remote TerminalKey tab).  Shared side/bottom tabs and panes not open
-- in any window's wide0 have no owner ('Nothing').
-- | How the flipper draws a window's icon: 0 a Mac window, 1 a phone's
-- window, 2 a phone's window while the phone is away.
flipWindowKind :: Map WindowId WebWindow -> WindowId -> Int
flipWindowKind wins w = case M.lookup w wins of
  Just ww | _wwRemote ww -> if _wwOffline ww then 2 else 1
  _ -> 0

flipOwnerWindow :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> Map WindowId WebWindow -> FlipItem -> Maybe WindowId
flipOwnerWindow lws tree wins fi =
  let ks = case fi of
        FlipTab t      -> [t]
        FlipView n _   -> [LeksahWinKey n]
        FlipPane s w _ -> case paneOwnerLw lws tree s w of
          Just i  -> [LeksahWinKey i]
          Nothing -> TerminalKey s
            : [ LeksahWinKey i | (i, lw) <- M.toAscList lws, lwSession lw == Just s ]
  in listToMaybe [ w | (w, ww) <- M.toList wins, any (`elem` _wwWide0 ww) ks ]

-- | How many panes share the TMUX window of a flipper item's pane, when that
-- is more than one.  Narrow mode shows one pane at a time: a leksah window
-- split into several leaves needs nothing special (the narrow CSS shows only
-- the focused leaf, filling the window, and choosing a pane focuses its
-- leaf), but a tmux window is ONE leaf that tmux draws with all its panes
-- side by side — showing just one of them means breaking it out, so choosing
-- such a pane asks to pop it out into its own window.
sharedPaneCount :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> FlipItem -> Maybe Int
sharedPaneCount _ tree fi = case fi of
    FlipPane s w _ -> do
      win <- find ((== w) . twIndex) (maybe [] snd (M.lookup s tree))
      let n = length (twPanes win)
      if n > 1 then Just n else Nothing
    _ -> Nothing

-- | The leksahLeafDrop source (JSON) for popping a flipper item's pane out of
-- its window: its leaf, or the one tmux pane when its tmux window holds
-- several.
popOutSrcJson :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> FlipItem -> Maybe Text
popOutSrcJson lws tree fi = case fi of
    FlipView n l -> Just (obj n l Nothing)
    FlipPane s w p -> do
      (lwi, LeafId l) <- flipPaneLeaf lws tree s w
      win <- find ((== w) . twIndex) (maybe [] snd (M.lookup s tree))
      let pane = [ tpId pn | length (twPanes win) > 1, pn <- twPanes win, tpIndex pn == p ]
      Just (obj lwi l (listToMaybe pane))
    FlipTab _ -> Nothing
  where
    obj lwi l mp = "{lw:" <> jsQuote lwi <> ",leaf:" <> T.pack (show l)
                   <> maybe "" (\pid -> ",pane:" <> jsQuote pid) mp <> "}"

-- | The narrow-mode hook (see 'narrowCss' in "IDE.Web.Layout"): keeps the
-- html.leksah-narrow class in step with the window width (below
-- 'narrowBreakpoint' CSS px, when window.__leksahForceNarrow is set, or in the
-- Leksah iOS/Android apps, whose user agent says @LeksahRemote/@) and
-- reports it through window.leksahNarrowChanged; in narrow mode a tap outside
-- the open flipper or ☰ menu closes it.
narrowModeJs :: Text
narrowModeJs = T.unlines
  [ "(function(){"
  , "  if (window.__leksahNarrowHooked){ window.leksahApplyNarrow(); return; }"
  , "  window.__leksahNarrowHooked = true;"
  , "  var mq = window.matchMedia('(max-width: " <> T.pack (show narrowBreakpoint) <> "px)');"
  , "  var root = document.documentElement;"
  , "  window.leksahApplyNarrow = function(){"
  , "    var on = mq.matches || !!window.__leksahForceNarrow"
  , "      || /\\bLeksahRemote\\//.test(navigator.userAgent);"
  , "    root.classList.toggle('leksah-narrow', on);"
  , "    if (!on) root.classList.remove('narrow-menu-open');"
  -- Told to Haskell on a LATER tick, never synchronously: this first runs
  -- during the window's own build (postBuild), and a call back into Haskell
  -- from inside that eval broke the build batch — a window that STARTED
  -- narrow came up half-built (no classes, no tabs) and never updated.
  , "    setTimeout(function(){ if (window.leksahNarrowChanged) window.leksahNarrowChanged(on); }, 0); };"
  , "  if (mq.addEventListener) mq.addEventListener('change', window.leksahApplyNarrow);"
  , "  else mq.addListener(window.leksahApplyNarrow);"
  , "  document.addEventListener('mousedown', function(e){"
  , "    var t = e.target; if (!t || !t.closest) return;"
  , "    if (root.classList.contains('narrow-menu-open')"
  , "        && !t.closest('.menubar') && !t.closest('.toolbar-menu'))"
  , "      root.classList.remove('narrow-menu-open');"
  , "    var open = [].slice.call(document.querySelectorAll('.flipper')).some(function(f){"
  , "      return f.style.display !== 'none' && !f.closest('.ai-picker-host'); });"
  , "    if (open && !t.closest('.flipper-content') && !t.closest('.toolbar-active-pane')"
  , "        && window.leksahFlipBlurred) window.leksahFlipBlurred();"
  , "  }, true);"
  , "  window.leksahApplyNarrow();"
  , "})();"
  ]

-- | The width (CSS px) at or below which a window uses narrow mode.
narrowBreakpoint :: Int
narrowBreakpoint = 700

-- | The narrow-mode prompt for a pane that shares its window: True = pop it
-- out into its own window, False = cancel.  Same overlay look as the other
-- in-page dialogs (Add Server…).
narrowPopDialog :: MonadWidget t m => Text -> Int -> m (Event t Bool)
narrowPopDialog lbl n =
  elAttr "div" ("class" =: "narrow-pop-overlay"
                <> "style" =: "position:fixed;inset:0;z-index:2000;display:flex;align-items:center;justify-content:center;background:rgba(0,0,0,0.45)") $
    elAttr "div" ("class" =: "narrow-pop-dialog"
                  <> "style" =: "max-width:min(420px,calc(100% - 32px));background:var(--leksah-bg-sunken,var(--leksah-bg));color:var(--leksah-fg);border:1px solid var(--leksah-border-line);border-radius:10px;padding:16px;box-shadow:0 4px 24px rgba(0,0,0,0.5);font-size:15px") $ do
      elAttr "p" ("style" =: "margin:0 0 6px 0;font-weight:bold") $
        text ("\"" <> lbl <> "\" is in a tmux window with " <> T.pack (show n) <> " panes.")
      elAttr "p" ("style" =: "margin:0 0 14px 0;opacity:0.8") $
        text "Narrow mode shows one pane at a time."
      (popEl, _) <- elAttr' "button" ("style" =: "display:block;width:100%;padding:10px;margin-bottom:8px;font-size:15px") $
        text "Pop out into its own window"
      (cancelEl, _) <- elAttr' "button" ("style" =: "display:block;width:100%;padding:10px;font-size:15px") $
        text "Cancel"
      return $ leftmost [ True <$ domEvent Click popEl, False <$ domEvent Click cancelEl ]

-- | A Text as a single-quoted JS string literal.
jsQuote :: Text -> Text
jsQuote t = "'" <> T.concatMap esc t <> "'"
  where esc c | c == '\'' || c == '\\' = T.pack ['\\', c]
              | c == '\n'              = "\\n"
              | otherwise              = T.singleton c

-- | Sessions shown by a terminal VIEW leaf of some leksah window (the browser
-- demo's showcase agent beside the game).  Such a session is OWNED by that
-- leaf: the reconcile must not wrap its tmux window in a leksah window (and
-- tab) of its own as a stray.
viewLeafSessions :: Map Text LeksahWindow -> S.Set Text
viewLeafSessions lws = S.fromList
  [ s | lw <- M.elems lws
      , PaneContent (PaneView (TerminalKey s)) _ <- M.elems (lwPanes lw) ]

-- | The view 'TabKey' a 'FlipView' item points at — the lw's leaf must still
-- hold a native view ('Nothing' once either is gone).
viewKeyOf :: Map Text LeksahWindow -> Text -> Int -> Maybe TabKey
viewKeyOf lws n l = do
  lw <- M.lookup n lws
  pc <- M.lookup (LeafId l) (lwPanes lw)
  case pcKind pc of
    PaneView k -> Just k
    _          -> Nothing

-- | What a terminal VIEW leaf of session @s@ (the browser demo's showcase
-- agent) shows: the session's current tmux window, and that window's active
-- pane — the one its flipper entry, label and face stand for.
viewLeafPane :: Map Text (Text, [TmuxWindow]) -> Text -> Maybe (TmuxWindow, TmuxPane)
viewLeafPane tree s = do
  (_, wins) <- M.lookup s tree
  w <- listToMaybe (filter twActive wins ++ wins)
  p <- windowActivePane w
  pure (w, p)

-- | The tmux windows terminal VIEW leaves show, @(session, window index)@,
-- each to its leaf's 'FlipView'.  Such a window flips as that view, so its
-- panes are left out of the flipper's list, and a recency bump naming one of
-- them is credited to the view ('canonFlipItem').  The session's OTHER
-- windows still flip as panes.
viewLeafWindows :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> Map (Text, Int) FlipItem
viewLeafWindows lws tree = M.fromList
  [ ((s, twIndex w), FlipView n l)
  | (n, lw) <- M.toList lws
  , (LeafId l, PaneContent (PaneView (TerminalKey s)) _) <- M.toList (lwPanes lw)
  , Just (w, _) <- [viewLeafPane tree s] ]

-- | A flipper item as the list holds it: a pane of a window shown by a
-- terminal VIEW leaf becomes that leaf's 'FlipView'.
canonFlipItem :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> FlipItem -> FlipItem
canonFlipItem lws tree fi = case fi of
  FlipPane s w _ | Just v <- M.lookup (s, w) (viewLeafWindows lws tree) -> v
  _ -> fi

-- | The label of a view leaf wherever a pane is named (flipper, the window
-- tab's pane icons, the toolbar strip): a terminal VIEW leaf reads like the
-- pane it shows (agent name and title), any other view like its tab.
flipViewLabel :: Map Text LeksahWindow -> Map Text Text -> Map Text (Text, [TmuxWindow]) -> Text -> Int -> Text
flipViewLabel lws names tree n l = case viewKeyOf lws n l of
  Just (TerminalKey s)
    | Just (w, p) <- viewLeafPane tree s -> flipPaneLabel s (twIndex w) (tpIndex p) tree
  mk -> maybe "(closed view)" (`tabLabelText` names) mk

jsMain :: Bool -> Bool -> Maybe WindowId -> App -> JSM ()
jsMain showMenubar macTitlebar mbWid app = do
  -- enableLogging True -- Uncomment this to add verbose JSaddle logging
  metaLog $ "boot: jsMain enter " <> show mbWid
#if !defined(ghcjs_HOST_OS)
  dataDir <- liftIO getDataDir
#endif
  jsCtx <- askJSM
  -- Resolve this connection's window identity: adopt the id the native side
  -- pre-created (restore / New Window), or mint one (the first wkwebview window
  -- and every leksah-warp browser connection).
#if defined(ghcjs_HOST_OS)
  let remote = False
      pageInfo = [] :: [Text]
#else
  -- Only the remote-access listener is HTTPS (the loopback port is plain
  -- HTTP, and native windows are not served over the network at all).
  --
  -- One round trip asks all this page's questions (each is a wait on a
  -- phone's Wi-Fi): is it remote, which window did it have (a phone coming
  -- back from another app, from sleep, after a restart of its page: see
  -- 'claimRemoteWindow'), and did it load the editor and terminal bundles
  -- itself ('remoteIndexHtml')?
  -- Which client this is ('leksahClientId'), and the window it had.  The
  -- phone apps (one WebView each) keep their id in localStorage, so an app
  -- relaunched — even before leksah notices its old connection has gone —
  -- is the same client and gets its window back; a browser keeps one per
  -- tab, in sessionStorage (kept across a reload).  The window id is kept
  -- per client, so one tab can't overwrite another's.
  pageInfo <- T.splitOn "|" <$> (valToText =<< eval
    ("location.protocol + '|' + (window.leksahBundlesPreloaded ? '1' : '') + '|'"
      <> " + (location.protocol !== 'https:' ? '' : (function(){"
      <> "      var st = /\\bLeksahRemote\\//.test(navigator.userAgent) ? localStorage : sessionStorage;"
      <> "      var id = st.getItem('leksahClientId');"
      <> "      if (!id) { id = Date.now().toString(36) + Math.random().toString(36).slice(2);"
      <> "                 st.setItem('leksahClientId', id); }"
      <> "      window.leksahClientId = id;"
      <> "      return (localStorage.getItem('leksahRemoteWindow:' + id) || '') + '|' + id; })())" :: Text))
  let remote = take 1 pageInfo == ["https:"]
      bundlesPreloaded = take 1 (drop 1 pageInfo) == ["1"]
#endif
  -- "RUN:ID", from 'remoteRunId'; an id from another run (or the old bare
  -- form) is no id at all.
  let prevRemote = if not remote then Nothing else
        case T.splitOn ":" <$> listToMaybe (drop 2 pageInfo) of
          Just [run, n] | run == remoteRunId -> WindowId <$> readMaybe (T.unpack n)
          _ -> Nothing
      clientId = fromMaybe "" (listToMaybe (drop 3 pageInfo))
  (wid, remoteGen) <- liftIO $ if remote
    then claimRemoteWindow app prevRemote clientId
    else (\w -> (w, 0)) <$> maybe (mintWindowId app) (\w -> adoptWindowId w app >> return w) mbWid
  -- This window's lifetime ("IDE.Web.WindowScope"): the native close path
  -- closes it ('closeWindowNetwork'), which unsubscribes the network from the
  -- shared state and ends its frame loop.  Made as soon as the window is
  -- claimed, so a phone that goes away while its page is still being set
  -- up and built (minutes, on a phone) still gives its window up
  -- ('remoteWindowGone') instead of leaving it in every flipper for good.
  scope <- liftIO newWindowScope
  liftIO $ registerWindowScope (case wid of WindowId n -> n) scope
  -- (and which browser connection it is, for the warp front end: a reload
  -- retires the window — 'IDE.Web.WindowScope.connectionClosed')
#if !defined(ghcjs_HOST_OS)
  connCtx <- askJSM
  liftIO $ registerContextWindow (contextId connCtx) scope
#endif
  -- A phone's window outlives its connection for a while
  -- ('remoteWindowGone'), so it can come back to it.
  when remote . liftIO . onScopeClose scope $ remoteWindowGone app wid remoteGen
  -- Remember it, under this client; and forget what other runs left (and
  -- the shared slot of earlier versions), or a browser's tabs would pile up
  -- entries for good.
  when remote . void . eval $ T.unlines
    [ "(function(run, w){"
    , "  try {"
    , "    for (var i = localStorage.length - 1; i >= 0; i--) {"
    , "      var k = localStorage.key(i);"
    , "      if (k === 'leksahRemoteWindow' || (k && k.indexOf('leksahRemoteWindow:') === 0"
    , "          && (localStorage.getItem(k) || '').indexOf(run + ':') !== 0))"
    , "        localStorage.removeItem(k);"
    , "    }"
    , "    localStorage.setItem('leksahRemoteWindow:' + window.leksahClientId, run + ':' + w);"
    , "  } catch (e) {}"
    , "})('" <> remoteRunId <> "', '" <> T.pack (show (case wid of WindowId n -> n)) <> "')" ]
  -- A phone served by the Mac app has neither the Mac's native menu bar nor
  -- its title bar: it gets the web menu (☰), and no room is left for the
  -- traffic-light buttons.
  let showMenubar' = showMenubar || remote
      macTitlebar' = macTitlebar && not remote
  -- Tag this context with its window id, so tooling (leksah-cmd js eval, which
  -- broadcasts to every context) can tell the windows apart.
  _ <- eval ("window.leksahWindowId = " <> T.pack (show (case wid of WindowId n -> n)))
  metaLog $ "boot: jsMain JS bridge live " <> show wid
#if defined(ghcjs_HOST_OS)
  -- Split-bridge mode (UI-split stage 1, see IDE.Web.Bridge): the hosting
  -- page set window.leksahSplitBridge, meaning a NATIVE backend shares this
  -- page through jsaddle.  Replace the in-process frontend end 'newIDE' made
  -- with a JS-glue end (before any widget registers endpoints on it), then —
  -- off this thread — handshake and prove a frontend→backend round trip.
  split <- valToBool =<< eval ("!!window.leksahSplitBridge" :: Text)
  when split $ do
    feBr <- newJsBridge FrontendSide
    liftIO $ do
      setFrontendBridge feBr
      void . forkIO $ do
        hr <- helloHandshake feBr (HelloInfo bridgeProtocolVersion "ghcjs-frontend" [])
        IO.hPutStrLn IO.stderr $ "[Bridge] frontend handshake: " <> show hr
        er <- callJSON feBr "echo" (A.String "hello from the ghcjs frontend")
        IO.hPutStrLn IO.stderr $
          "[Bridge] echo across the split: " <> show (er :: Either BridgeError Value)
  -- JS backend: there is no datadir (and no filesystem) to read the bundles
  -- from — the hosting page loads cm6/leksah-cm6.js, xterm.js and its addons
  -- via <script> tags BEFORE the compiled leksah starts, so window.LeksahCM /
  -- Terminal / FitAddon etc. already exist here.  The xterm CSS however must
  -- come through mainWidgetWithCss like it does natively (page-seeded text,
  -- window.leksahXtermCss), NOT via a page <link>: mainWidgetWithCss rebuilds
  -- <head> with the app's own <style>, dropping any page stylesheet link —
  -- the terminals then render unstyled (.xterm-screen falls to static flow
  -- far below its pane, xterm's IntersectionObserver reports it off-screen
  -- and PAUSES rendering, and the pane shows empty).
  xtermCss <- encodeUtf8 <$> (valToText =<< eval ("window.leksahXtermCss || ''" :: Text))
#else
  -- The editor and terminal bundles, in this order (see 'pageBundles' for
  -- what each is).  A phone's page loaded them itself, as cached <script>
  -- files ('remoteIndexHtml'); everywhere else they are sent over the bridge.
  xtermCss <- liftIO . BS.readFile $ dataDir </> "xterm/xterm.css"
  unless bundlesPreloaded $
    forM_ pageBundles $ \b -> liftIO (readFile $ dataDir </> b) >>= eval
#endif
  metaLog "boot: editor + xterm bundles eval'd"

  -- Makes project-file paths in terminal output Ctrl-clickable (window.LeksahTermLinks).
  _ <- eval terminalLinksJs
  -- Routes clicks on the links in an Agents-pane description (window.LeksahAgentLinks).
  _ <- eval agentLinksJs
  _ <- eval (badgesJs showMenubar')

  -- Defines window.LeksahTmux: the tmux C-b prefix interceptor attached to each
  -- xterm.  Enabled per the tmuxInterceptPrefix pref (mirrored in from reflex).
  _ <- eval leksahTmuxJs

  -- Defines window.LeksahMouseScale: rescales SGR-pixel (DECSET 1016) mouse
  -- reports from xterm's CSS px into the pane's tmux pixel geometry, so
  -- pixel-mouse programs (farsee) see coordinates in the same units as their
  -- TIOCGWINSZ.  Applied in the CC widget's onData path.
  _ <- eval terminalMouseScaleJs
  -- window.LeksahKeyBar: the on-screen terminal keys for phones.
  _ <- eval terminalKeyBarJs
  -- window.LeksahTreeZoom: pinch-zoom for the Workspace and tmux trees.
  _ <- eval treeZoomJs

  -- Builds xterm linkHandlers for OSC 8 hyperlinks (window.LeksahOscLinks): a hover
  -- tooltip with the URL, and click-to-open for http(s) links.
  _ <- eval terminalOscLinksJs

  -- Defines window.LeksahTerm: a registry of live xterm.js terminals plus a
  -- write(id, base64) that decodes straight into a Uint8Array and hands the raw
  -- bytes to xterm.  xterm does its own (stateful) UTF-8 decoding, so this both
  -- avoids decoding shell output on the Haskell side and correctly handles
  -- multibyte sequences split across PTY reads.  base64 keeps the payload to
  -- printable ASCII, so jsaddle doesn't have to escape the control bytes that
  -- pervade terminal output.
  _ <- eval terminalWriteJs

  -- Defines window.LeksahKitty, the filter LeksahTerm.write feeds terminal
  -- output through: it unwraps tmux's DCS passthrough (which a control-mode
  -- pane receives verbatim, so xterm would drop it) and serves the kitty
  -- transmission media the image addon can't (data passed by reference).
  _ <- eval kittyGraphicsJs
  -- ... plus window.LeksahImageBytes, how that filter gets at data a program
  -- passed BY REFERENCE (kitty's t=s shared memory / t=f file transmission),
  -- which is nothing a browser engine can read for itself.
  installImageBytesBridge

  -- Defines window.LeksahJsaddlePane: the per-pane iframe registry of the
  -- jsaddle-terminal tunnels (see IDE.Web.Widget.TerminalCC) — batches go INTO
  -- an iframe via postMessage, and one page-level message listener routes each
  -- iframe's ready/results messages back to its registered Haskell callback.
  _ <- eval jsaddlePaneJs

  -- Defines window.LeksahDividerDrag: drag-to-resize for the CC pane dividers
  -- (the drag itself runs in JS — jsaddle dispatches events asynchronously,
  -- far too laggy for mousemove; Haskell is called back once, on drop).
  _ <- eval dividerDragJs

  -- Defines window.LeksahGitLogSplit: drag-to-resize the git log viewer's panes
  -- (live in JS, for the same async-dispatch reason as the divider drag above).
  _ <- eval gitLogSplitJs

  -- Defines window.LeksahPaneDrag: drag a Terminals-tree pane row onto a window
  -- row to move the pane there (the DnD gesture runs in JS — jsaddle can't do
  -- the synchronous dragover preventDefault a drop needs; see IDE.Web.Widget.Terminals).
  _ <- eval paneDragJs

  -- The ⌘-drag pane move: gesture + drop-target preview live in JS (60fps
  -- mousemove can't round-trip jsaddle); Haskell hears one leksahLeafDrop.
  _ <- eval leafDragJs

  -- Defines window.leksahSetHoles/leksahClearHoles: clips transparent tmux panes
  -- out of the page root so the window shows through (macOS click-through holes).
  _ <- eval transparencyJs

  -- Focus the find bar's text input (called when Edit ▸ Find shows it); deferred
  -- to the next frame so the just-revealed input is laid out and focusable.
  _ <- eval focusFindJs

  -- The Add Project… dialog's fields own Tab/↑/↓ while their drop-down is up.
  -- Has to be JS: jsaddle dispatches asynchronously, so a preventDefault from
  -- the Haskell handler lands after focus has already moved (see
  -- 'IDE.Web.Widget.PathField.pathFieldKeysJs').
  _ <- eval pathFieldKeysJs

  -- Focus a side/bottom list pane when it's activated, and keyboard list
  -- navigation (Up/Down/Enter/arrows) for the focused list pane.
  _ <- eval focusPaneJs
  _ <- eval listNavJs
  _ <- eval focusTabJs
  -- A click inside an iframe pane (browser panes on every non-wkwebview front
  -- end) never reaches this document; replay it as the focusin the pane
  -- activation consumers above expect.
  _ <- eval iframePaneFocusJs
#if defined(ghcjs_HOST_OS)
  -- The demo's ↗ button — opened from the click itself, for the popup blocker.
  _ <- eval demoOpenExternalJs
#endif
  _ <- eval termActivityJs

  -- Helper used to decide whether to reveal a focused file in the workspace
  -- tree: a file can appear there more than once, so if any occurrence is
  -- already on-screen we skip expanding/scrolling.
  _ <- eval revealCheckJs

  -- window.leksahCollapseAutoHide: snap an auto-hidden side/bottom pane shut when
  -- a selection in it activates a file/terminal, even if the cursor is still over
  -- the pane (the CSS reveal is hover-driven; this overrides it).
  _ <- eval collapseAutoHideJs

  -- window.leksahZoom / leksahLocal / leksahLocalRect / leksahZoomChanged: the
  -- window page-zoom helpers.  Eval'd BEFORE the blobs below, which use them.
  _ <- eval zoomJs

  -- No spell checking by default, anywhere (the attribute is inherited): every
  -- text field here takes hosts, paths, commands or identifiers.  Each field
  -- also carries the full 'IDE.Web.TextAssist.noTextAssist' set, which this
  -- cannot give it (autocorrect / autocapitalize / autocomplete are not
  -- inherited).
  _ <- eval ("document.documentElement.setAttribute('spellcheck','false');" :: Text)

  -- Drag-to-resize the side (tall) and bottom (wide1) panes by their divider
  -- edge handles; the widths persist in localStorage across reloads.
  _ <- eval resizeBarsJs
  _ <- eval nativeDragJs

  -- Esc collapses the auto-hidden side/bottom bar when focus is inside it.
  _ <- eval escAutoHideJs

  -- .leksah gets tall-focus / wide1-focus while focus is inside that bar;
  -- the hide-mode focus reveal keys on these (see barFocusJs).
  _ <- eval barFocusJs

  -- window.leksahFlipMirror/Hide: the global flipper mirror overlay (a copy of
  -- another window's open flipper), driven by ideJSM_ broadcasts from main.
  _ <- eval flipMirrorJs

  -- The ⌘W close-menu highlight hooks (the active-pane ring itself is pure
  -- model-driven CSS on the per-pane chrome — see terminalCss).
  _ <- eval paneHlJs
  _ <- eval hintsJs

  -- window.leksahSetColorIcons: swap every SVG icon under /pics between the
  -- monochrome default and the coloured set under /pics/color, per the pref.
  -- (No glob spellings in comments here: CPP reads slash-star as a comment.)
  _ <- eval colorIconsJs

  -- window.leksahRetheme + the matchMedia listener: switch the Monaco/CodeMirror
  -- editors and xterm terminals between their light and dark themes with the OS.
  _ <- eval themeSwitchJs

  -- Keep context menus inside the viewport (they're placed at the click point).
  _ <- eval contextMenuClampJs

  -- The Claude-coordination traffic light (top-right dot): leksahTestStart /
  -- leksahTestEnd / leksahStatus, driven over the cmd socket via `js eval`.
  _ <- eval statusLightJs

  -- Native browser panes: report every .browser-native pane's rect+visibility
  -- to the ObjC glue, which overlays a real WKWebView on each (wkwebview
  -- front end only; elsewhere no such elements exist and this is dormant).
  _ <- eval browserNativeReporterJs

  -- window.leksahSelectRegion: the permission-free region picker for grab-region.
  _ <- eval regionSelectJs

  -- The colour palette (all --leksah-* tokens, dark + light) goes in first, so
  -- every stylesheet below resolves them; see "IDE.Web.Theme".
  metaLog "boot: helper JS eval'd, entering mainWidgetWithCss"
  -- GUARDED attach ("IDE.Web.Attach"): reflex-dom's own frame loop has no
  -- exception handler, so anything escaping a performEvent/dyn body would
  -- end async event processing for this window — a frozen UI that still
  -- answers `leksah-cmd ping`.  Here such a frame is abandoned and reported
  -- (ghci pane + Log pane) and the window keeps running.  The window's
  -- initial BUILD is guarded the same way, though it cannot be survived:
  -- that report says the window is blank for good.  Either report is a BUG —
  -- frame-thread IO is supposed to be total.  The message arrives ready to
  -- log ("FRAME ABORTED …" / "WINDOW BUILD FAILED …"), tagged here with the
  -- window it belongs to.
  mainWidgetWithCssGuarded scope remote
      (\msg -> do
          wlog wid msg
          appNote app (T.pack msg <> " — please report this."))
      (BS.unlines [xtermCss, encodeUtf8 paletteCss, encodeUtf8 contrastCss, BS.toStrict (LT.encodeUtf8 css)]) $ do
      -- This window's view of the shared state: one push-fed Dynamic per
      -- service cell, built once at the window root ('IDE.Web.Ctx') and
      -- threaded to every widget.  This replaced the per-window MVar resync
      -- (signal/ack notifier threads, version guard, 5s fallback poll): a
      -- cell write reaches each window as an async trigger fire into its own
      -- frame queue, so no cross-window lock or serialize dance exists.
      ctx <- newCtx app wid
      appActionE <- main showMenubar' macTitlebar' wid ctx
      performEvent_ $ ffor appActionE $ \act -> do
          wlog wid "ENTER appAction"
          liftIO (act app)
          wlog wid "EXIT appAction"
      -- Register this context so process-wide JS (leksah-cmd js eval,
      -- appJSM fan-outs) reaches this window too.
      unregister <- liftIO $ registerJsContext app wid jsCtx
      -- …until it closes: process-wide JS must not keep evaluating into a
      -- page that is gone.
      liftIO $ onCurrentScopeClose unregister
      wlog wid "network attached"
      pb <- getPostBuild
      -- Leave the start-up state (commands gate on it).
      performEvent_ $ ffor pb $ \_ -> liftIO $ do
          writeCell (appRunState app) IsRunning
          metaLog $ "post-build " <> show wid
      -- Freeze detector: a coarse (5s) keepalive per window.  If a window
      -- stops emitting "alive" lines, its reflex network has frozen.
      heartbeatTick <- tickLossyFromPostBuildTime 5
      performEvent_ $ ffor heartbeatTick $ \_ -> do
          -- Label this window's frame thread (processAsyncEvents) so a
          -- `leksah-cmd threads` dump can tell the windows apart, and raise its
          -- OS-thread priority so UI reactivity keeps CPU when background
          -- compilations saturate the machine.  This handler runs ON the frame
          -- thread (reflex processes a network's effects on its single frame
          -- thread), so the priority sticks to the right OS thread.  Both are
          -- idempotent; the 5s cadence makes the repeat cost negligible.
          liftIO $ do
              myThreadId >>= (`labelThread` ("reflex-frames-" <> show wid))
              raiseCurrentThreadPriority Interactive
          -- Stamp the shared heartbeat too: `leksah-cmd ping` reports its age,
          -- so a wedged frame thread is visible from outside (the socket
          -- answering proves only that ITS thread is alive).
          liftIO beat
          wlog wid "alive"
#if !defined(ghcjs_HOST_OS)
      -- The top-right traffic light shows what the live Claude sessions are
      -- doing — the same states the macOS menu-bar status item draws, off the
      -- same poll ('IDE.Web.ClaudeStatus'), so the two can't disagree.
      -- PULLED here, per window, on this window's own tick: a background thread
      -- pushing JS into every window's context is exactly what wedges
      -- jsaddle-wkwebview, so each network reads the shared value itself.  The
      -- IORef read is free; only a real change reaches the page.
      claudeStatusTick <- tickLossyFromPostBuildTime 3
      claudeStatusE <- performEvent $
          ffor (leftmost [() <$ pb, () <$ claudeStatusTick]) $ \_ ->
              liftIO claudeStatusNow
      claudeStatusD <- holdUniqDyn =<< holdDyn emptyClaudeStatus claudeStatusE
      -- The summary line and the rows (face, state, label, directory) for the
      -- dot's hover list; only a real change gets here (holdUniqDyn), so the
      -- faces aren't re-sent every tick.
      performEvent_ $ ffor (updated claudeStatusD) $ \st -> do
          -- Built once per change for every window (and the menu-bar item):
          -- the poll has already cached it.
          rowsJson <- liftIO (claudeStatusRowsJson st)
          liftJSM . void $ jsg ("window" :: Text)
            ^. js4 ("leksahClaudeStatus" :: Text) (csState st) (csSummary st)
                  (csCount st) rowsJson
      -- A row of that list clicked: show the session HERE — its tab comes to
      -- the window you clicked in, as an agent card's does, rather than
      -- raising whichever OS window holds it (the menu-bar item, which has no
      -- window of its own, does that).  Off the frame thread — it runs tmux
      -- and ps.
      performEvent_ $ ffor pb $ \_ -> liftJSM $ do
          w <- jsg ("window" :: Text)
          void $ w ^. jss ("leksahShowSession" :: Text) (fun $ \_ _ args -> case args of
              (sidV:_) -> do
                  sid <- valToText sidV
                  unless (T.null sid) . liftIO . void . forkIO . void $ showLiveSessionHere sid
              _ -> return ())
#endif
      return ()
#if !defined(ghcjs_HOST_OS)
  -- The window is built and its frame loop running: log what that cost a
  -- browser page on the wire ("IDE.Web.WarpJSaddle"; nothing for the native
  -- windows, which don't use the websocket).
  notePageBuilt ("window " <> T.pack (show (case wid of WindowId n -> n))
                 <> (if remote then " (remote)" else ""))
#endif
  liftIO $ threadDelay 1000000000

#if !defined(ghcjs_HOST_OS)
-- (A list rather than a multi-line string gap: CPP splices the gap's
-- backslash-newlines, mangling the literal.)
indexHtml :: ByteString
indexHtml = BS.unlines
    [ "<!DOCTYPE html>"
    , "<html>"
    , "<head>"
    , "<meta charset=\"utf-8\">"
    -- A phone (the Leksah iOS/Android apps) lays out a page with no viewport
    -- 980 px wide, so narrow mode never came on.  Desktops ignore it.
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1, maximum-scale=1, user-scalable=no\">"
    , "<title>JSaddle</title>"
    , "</head>"
    , "<body>"
    , "</body>"
    , "</html>"
    ]
#endif

-- | All files in the workspace, for the find bar's workspace-tree search.  Uses
-- @git ls-files@ (tracked + untracked, respecting .gitignore — matching what
-- the tree shows) per package directory, falling back to a recursive walk for
-- non-git directories.
--
-- Bounded, deliberately.  With \"show ignored files\" ON, @git ls-files@ drops
-- @--exclude-standard@ and reports the build output too: 1,055 paths become
-- 57,811 in this very repo, and 'withDirs' multiplies that again by each
-- file's directory prefixes.  Two things then went quadratic and ground a
-- fresh boot to a 100% CPU halt — 'nub' (now an ordered-set dedup) and the
-- sheer size of the result, which is marshalled into JS wholesale for the
-- terminal link index.  Hence 'enumFileLimit'.
-- | What a page's terminal link provider is given of the project files
-- (@LeksahTermLinks.setProjectFiles@): for each project root, a line
-- @=ROOT@ and then its entries down to two levels — a file at that depth,
-- or the first two components of a deeper path with a trailing @/@ — and
-- last a line @*EXT,EXT,…@ of the file extensions in use.  Enough to turn
-- most non-project paths away on the page, and to settle shallow ones; the
-- rest are asked of 'resolveLinkToken'.
linkOutline :: [FilePath] -> [FilePath] -> Text
linkOutline roots files = T.intercalate "\n" $
       concat [ T.pack ('=' : r) : map T.pack (S.toAscList ks) | (r, ks) <- M.toAscList byRoot ]
    ++ [ "*" <> T.intercalate "," (map T.pack (S.toAscList exts)) ]
  where
    -- longest first, so a project nested in another is its own root
    rs = map snd . sort $ [ (negate (length r), r) | r <- nubOrd (map dropTrailingPathSeparator roots) ]
    rootOf f = find (\r -> (r <> "/") `isPrefixOf` f) rs
    byRoot = M.fromListWith S.union
      [ (r, S.singleton (key2 (drop (length r + 1) f))) | f <- files, Just r <- [rootOf f] ]
    key2 rel = case break (== '/') rel of
      (a, '/' : rest) -> case break (== '/') rest of
        (b, '/' : _) -> a <> "/" <> b <> "/"
        _            -> rel
      _ -> rel
    exts = S.fromList [ drop 1 e | f <- files, let e = takeExtension f, length e > 1 ]

-- | A path in terminal output, resolved to the project file it names (the
-- same rules the page used when it held the whole list): a path with a @/@
-- is the first file it is, or
-- is the end of; a bare file name only if exactly one file has it.  The map
-- is the project files by file name.
--
-- The token arrives as the page normalised it ('norm' in 'termLinksJs':
-- one leading @./@, or a diff's @a/@ \/ @b/@, already gone).  Stripping
-- again here lost a real directory named @a@ or @b@ (@+++ b/b/src/Foo.hs@).
resolveLinkToken :: Map FilePath [FilePath] -> String -> Maybe FilePath
resolveLinkToken idx tok
  | null tok  = Nothing
  | '/' `elem` tok = find (\c -> c == tok || ('/' : tok) `isSuffixOf` c) cands
  | otherwise = case cands of
      [c] -> Just c
      _   -> Nothing
  where
    cands = M.findWithDefault [] (takeFileName tok) idx

enumerateWorkspaceFiles :: Bool -> Bool -> [FilePath] -> IO [FilePath]
#if defined(ghcjs_HOST_OS)
-- Browser demo: enumerate the mock tree (window.leksahDemoFiles).  Feeds the
-- find bar AND LeksahTermLinks.setProjectFiles — the file set terminal
-- output links/hovers resolve against.
enumerateWorkspaceFiles _ _ dirs =
    capped . nubOrd . concat =<< mapM fsListFilesRecursive (nubOrd dirs)
#else
enumerateWorkspaceFiles showHidden showIgnored dirs =
    capped . nubOrd . concat =<< mapM enumDir (nubOrd dirs)
  where
    enumDir dir
      -- Remote project dir: `git ls-files` over ssh (one round trip per pass,
      -- respects .gitignore like the local path), falling back to one
      -- `find`.  Errors mean an empty list, not a hang.
      | isRemotePath dir =
          (do outs <- forM gitPasses $ \args -> do
                (rc, out, _) <- runGit dir (map T.pack args)
                return (rc, T.unpack out)
              case outs of
                ((ExitSuccess, _) : _) -> return $ concat
                    [ withDirs dir [ l | l <- lines out, not (null l), notHidden l ]
                    | (rc, out) <- outs, rc == ExitSuccess ]
                _ -> filter notHiddenAbs <$> fsListFilesRecursive dir)
            `catch` \(_ :: SomeException) -> return []
      | otherwise = gitFiles dir `catch` \(_ :: SomeException) -> walkFiles dir
    notHiddenAbs p = showHidden || not ("/." `isInfixOf` p)
    -- PRIORITY ORDER, and the reason there can be two passes.  Without
    -- @--exclude-standard@, @--others@ lists ignored files too — and git sorts
    -- the combined list, which puts the build output BEFORE the sources
    -- (@dist-newstyle@ at line 16k of 58k here, @src\/IDE\/Web\/Main.hs@ at
    -- 57.6k).  Since 'capped' keeps a prefix, one combined pass would have
    -- capped away every source file and kept object files: a find bar that
    -- can no longer find what it exists for.  So pass 1 is always the tracked
    -- tree (exactly what show-ignored=off yields, ~1,000 paths), and only when
    -- ignored files are shown does pass 2 add the rest — first come, first
    -- indexed.  Show-ignored off is unchanged at one pass.
    gitArgsBase = ["ls-files", "--cached", "--others"]
    gitPasses = (gitArgsBase ++ ["--exclude-standard"])
              : [ gitArgsBase | showIgnored ]
    gitFiles dir = do
      outs <- forM gitPasses $ \args -> do
        (rc, out, _) <- readProcessWithExitCode "git" (["-C", dir] ++ args) ""
        return (rc, out)
      -- withDirs PER PASS, so the tracked tree's directory entries land in the
      -- kept prefix too rather than behind 57k ignored files.
      case outs of
        ((ExitSuccess, _) : _) -> return $ concat
            [ withDirs dir [ l | l <- lines out, not (null l), notHidden l ]
            | (rc, out) <- outs, rc == ExitSuccess ]
        _ -> walkFiles dir
    -- The tree hides any entry whose name starts with '.', at any depth.
    notHidden rel = showHidden || not ("." `isPrefixOf` rel || "/." `isInfixOf` rel)
    -- Include each file's containing directories (absolute), so a directory can
    -- itself be a find match.
    withDirs dir rels = nubOrd $
      [ dir </> rel | rel <- rels ] ++ [ dir </> d | rel <- rels, d <- dirPrefixes rel ]
    dirPrefixes rel = case reverse (splitSlash rel) of
      (_file : ds@(_:_)) -> scanl1 (</>) (reverse ds)
      _                  -> []
    splitSlash s = case break (== '/') s of
      (a, "")       -> [a]
      (a, _ : rest) -> a : splitSlash rest
    walkFiles dir = (`catch` \(_ :: SomeException) -> return []) $ do
      names <- filter (`notElem` [".", ".."]) <$> getDirectoryContents dir
      fmap concat $ (`mapM` names) $ \name ->
        if (not showHidden && "." `isPrefixOf` name) || name == "dist-newstyle"
          then return []
          else do
            let p = dir </> name
            isDir <- doesDirectoryExist p
            if isDir then (p :) <$> walkFiles p else return [p]
#endif

-- | Every proper ancestor directory of a path, nearest first.  Exactly the
-- @d@ for which @d ++ \"\/\"@ prefixes the path, found by walking up instead
-- of by testing every candidate.
ancestorDirs :: FilePath -> [FilePath]
ancestorDirs p = case takeDirectory p of
    d | d == p || null d -> []
      | otherwise        -> d : ancestorDirs d

-- | How many workspace paths the find index and the terminal link index will
-- hold.  Comfortably above any real source tree (this repo: ~1,000 with
-- ignored files hidden), and low enough that the whole list can cross into JS
-- without stalling the frame thread.
enumFileLimit :: Int
enumFileLimit = 50000

-- | Apply 'enumFileLimit', SAYING SO when it bites — a silently truncated
-- index would just look like a find bar that cannot see some of your files.
capped :: [FilePath] -> IO [FilePath]
capped fs
  | null dropped = return kept
  | otherwise = do
      let msg = "Workspace file index truncated at "
                <> T.pack (show enumFileLimit) <> " paths — find and terminal"
                <> " links cover only those. Turn off \"show ignored files\""
                <> " to index just the tracked tree."
      -- Unconditional, not metaLog: metaLog needs LEKSAH_META_LOG, and a cap
      -- nobody can see is exactly the silent truncation this avoids.
      IO.hPutStrLn IO.stderr
          ("LEK enumerateWorkspaceFiles: truncated at " <> show enumFileLimit)
      getGlobalApp >>= mapM_ (`appNote` msg)
      return kept
  where
    (kept, dropped) = splitAt enumFileLimit fs

-- | The project files, as every window shares them ('requestWorkspaceFiles').
-- Kept once for the whole process: as Strings the paths are ~24 bytes a
-- character (~40 MB here), and each window — a phone, every time it
-- connected — used to list the workspace and keep a copy of its own.
data WsFiles = WsFiles
  { wfKey     :: WsFilesKey               -- ^ what it was listed for
  , wfSeq     :: Int                      -- ^ newer listings have higher numbers
  , wfStarted :: UTCTime                  -- ^ when the listing began
  , wfFiles   :: [FilePath]               -- ^ as 'enumerateWorkspaceFiles' lists them
  , wfIndex   :: Map FilePath [FilePath]  -- ^ the same by file name, for 'resolveLinkToken'
  }

-- | What a listing depends on: the package dirs, show hidden, show ignored.
type WsFilesKey = ([FilePath], Bool, Bool)

-- | The latest listing, the listings under way (by key, when each began),
-- and the last sequence number given.
data WsCache = WsCache
  { wcLatest  :: Maybe WsFiles
  , wcRunning :: Map WsFilesKey UTCTime
  , wcSeq     :: Int
  }

{-# NOINLINE wsFilesCache #-}
wsFilesCache :: IORef WsCache
wsFilesCache = unsafePerformIO (newIORef (WsCache Nothing M.empty 0))

-- | The windows to hand a new listing to ('subscribeWorkspaceFiles').
{-# NOINLINE wsFilesSubs #-}
wsFilesSubs :: IORef (Int, Map Int (WsFiles -> IO ()))
wsFilesSubs = unsafePerformIO (newIORef (0, M.empty))

-- | Be handed every new listing; returns the unsubscribe.  A window takes
-- only listings for its own key and newer than the one it has ('wfSeq'):
-- deliveries from different threads can arrive out of order.
subscribeWorkspaceFiles :: (WsFiles -> IO ()) -> IO (IO ())
subscribeWorkspaceFiles h = do
  k <- atomicModifyIORef' wsFilesSubs $ \(n, m) -> ((n + 1, M.insert n h m), n)
  return . atomicModifyIORef' wsFilesSubs $ \(n, m) -> ((n, M.delete k m), ())

-- | How long a listing may take before it is given up on: a remote one is
-- ssh round trips, and a host gone to sleep must not leave every window
-- without project files.
wsListTimeout :: Int
wsListTimeout = 120 * 1000000

-- | A listing for @key@ begun no earlier than @notBefore@, handed to
-- @deliver@.  The latest serves if it is fresh enough; else one under way
-- for the key that is, whose result every window is handed when it is done;
-- else a new one is started.  The listing itself runs outside any lock, and
-- goes to every subscribed window.  One that finds the same files as the
-- latest hands round the latest's list and index (with the new time), so no
-- window ends up holding an old copy beside a new one.
requestWorkspaceFiles :: String -> UTCTime -> WsFilesKey -> (WsFiles -> IO ()) -> IO ()
requestWorkspaceFiles who notBefore key@(dirs, h, i) deliver = do
  now <- getCurrentTime
  act <- atomicModifyIORef' wsFilesCache $ \c -> case (wcLatest c, M.lookup key (wcRunning c)) of
    (Just wf, _) | wfKey wf == key, wfStarted wf >= notBefore -> (c, Left (Just wf))
    (_, Just started) | started >= notBefore -> (c, Left Nothing)
    _ -> (c { wcRunning = M.insert key now (wcRunning c) }, Right ())
  case act of
    Left (Just wf) -> do
      IO.hPutStrLn IO.stderr $ "LEK " <> who <> " project files shared: " <> show (length (wfFiles wf))
      deliver wf
    Left Nothing ->
      IO.hPutStrLn IO.stderr $ "LEK " <> who <> " project files: joining the listing under way"
    Right () -> do
      r <- try . timeout wsListTimeout $ do
        fs <- enumerateWorkspaceFiles h i dirs
        _ <- evaluate (length fs)
        return fs
      case r of
        Right (Just fs) -> do
          -- Compared, and the index built, here: off the frame thread.
          prev <- wcLatest <$> readIORef wsFilesCache
          let same = case prev of
                Just p | wfKey p == key, wfFiles p == fs -> Just p
                _ -> Nothing
              index = maybe (M.fromListWith (flip (++)) [ (takeFileName f, [f]) | f <- fs ]) wfIndex same
          _ <- evaluate (M.size index)
          wf <- atomicModifyIORef' wsFilesCache $ \c ->
            let wf = WsFiles key (wcSeq c + 1) now (maybe fs wfFiles same) index
                newer = maybe True ((< now) . wfStarted) (wcLatest c)
            in ( c { wcLatest = if newer then Just wf else wcLatest c
                   , wcRunning = M.delete key (wcRunning c)
                   , wcSeq = wcSeq c + 1 }
               , wf )
          IO.hPutStrLn IO.stderr $ "LEK " <> who <> " project files "
              <> maybe "enumerated" (const "listed, unchanged") same <> ": " <> show (length fs)
          mapM_ ($ wf) . M.elems . snd =<< readIORef wsFilesSubs
        failed -> do
          atomicModifyIORef' wsFilesCache $ \c -> (c { wcRunning = M.delete key (wcRunning c) }, ())
          IO.hPutStrLn IO.stderr $ "LEK " <> who <> " project file listing failed: " <> case failed of
            Left (e :: SomeException) -> show e
            _ -> "timed out after " <> show (wsListTimeout `div` 1000000) <> "s"

-- | How old a listing a newly built window takes: local files have no
-- watcher, so a window built later than this (a new window, a phone
-- reconnecting) lists afresh and sees files added since.
wsFilesMaxAge :: NominalDiffTime
wsFilesMaxAge = 60

#if !defined(ghcjs_HOST_OS)
startJSaddle :: Int -> (ByteString -> ByteString -> JSM () -> IO ()) -> JSM () -> IO ()
startJSaddle p runJs jsm = do
  dataDir <- getDataDir
  -- Normally serve on the fixed port p; but p<=0 (a handoff successor — see
  -- IDE.Web.Handoff) means "pick a free loopback port", which we must bind
  -- ourselves so we know it for the WKWebView base URL (warp's setPort 0
  -- wouldn't report the chosen port back).
  (actualPort, runServer) <-
    if p > 0
      then return (p, serveLeksah p)
      else do
        s <- socket AF_INET Stream defaultProtocol
        setSocketOption s ReuseAddr 1
        bind s (SockAddrInet 0 (tupleToHostAddress (127,0,0,1)))
        listen s 1024
        pn <- socketPort s
        -- The remote-access listener as well, on the usual port's
        -- 'remotePort', as soon as the predecessor lets go of it.
        return (fromIntegral pn, \app -> do
          rtid <- forkIO (serveRemoteWhenFree leksahPort app)
          runSettingsSocket (setTimeout 3600 defaultSettings) s (localGate app)
            `finally` killThread rtid)
  -- ghci mode: killing the warp thread closes the listener (warp brackets the
  -- bind), so a fresh :main after :reload can rebind it.
  -- Watched ('IDE.Web.WarpJSaddle'): a phone on the remote-access port is a
  -- browser connection, and its window must retire when it goes.
  --
  -- Compressed (permessage-deflate, when the browser offers it): jsaddle's
  -- batches are JSON, a full window's build is megabytes of it, and a phone
  -- gets it over Wi-Fi.  The native windows don't use this socket at all.
  remotePage <- remoteIndexHtml <$> bundleUrls dataDir
  warpTid <- forkIO $ runServer =<<
    jsaddleOrWatched defaultConnectionOptions
                { connectionCompressionOptions =
                    PermessageDeflateCompression defaultPermessageDeflate }
              (addDebugMenu >> jsm >> syncPoint)
              (\req sendResponse ->
        case (W.requestMethod req, W.pathInfo req) of
            -- A phone on the remote-access port (the only HTTPS listener):
            -- a plain browser page, so it must load jsaddle's websocket
            -- runtime itself.  The native windows get that injected, which
            -- is why 'indexHtml' has no script tag, and a phone given it saw
            -- an empty black page.
            ("GET", []) | W.isSecure req ->
                 sendResponse
                    $ W.responseLBS H.status200
                        [ ("Content-Type", "text/html; charset=utf-8")
                        , ("Cache-Control", "no-store") ]
                    (LBS.fromStrict remotePage)
            -- Front ends that NAVIGATE to the server instead of injecting the
            -- index HTML natively (webview2) land here.
            ("GET", []) ->
                 sendResponse
                    $ W.responseLBS H.status200
                        [("Content-Type", "text/html; charset=utf-8")]
                    $ LBS.fromStrict indexHtml
            ("GET", ["jsaddle.js"]) ->
                 sendResponse
                    $ W.responseLBS H.status200
                        [("Content-Type", "application/javascript")]
                    $ jsaddleJs False
            -- jsaddle-terminal: the per-pane iframe page (the tunnel's JS
            -- runtime); the key is TerminalCC's sanitised pane key.
            ("GET", ["jsaddle-terminal", "frame", k])
              | T.all (\c -> isAlphaNum c || c == '.' || c == '_') k ->
                 sendResponse
                    $ W.responseLBS H.status200
                        [("Content-Type", "text/html; charset=utf-8")]
                    $ bootstrapHtml (LBS.fromStrict (encodeUtf8 k))
            -- jsaddle-terminal: a sync callback's blocking XHR — round-trip
            -- the Results over the pane's stdin/stdout and answer with the
            -- next Batch.  Pure IO throughout (the XHR freezes the page's JS,
            -- so this must never wait on jsaddle) — see IDE.Web.JsaddleTunnel.
            ("POST", ["jsaddle-terminal", "sync", k]) -> do
                body <- W.strictRequestBody req
                mreply <- tunnelSyncRequest k (BS.toStrict body)
                sendResponse $ case mreply of
                  Just batch -> W.responseLBS H.status200
                      [("Content-Type", "application/json")]
                      (LBS.fromStrict batch)
                  Nothing -> W.responseLBS H.status504 [] "no such tunnel"
            _ -> staticApp (defaultWebAppSettings dataDir) req sendResponse)
  when ghciMode $ registerGhciCleanupNamed "jsaddle-warp-server" (killThread warpTid)
  metaLog $ "boot: startJSaddle server up on port " <> show actualPort <> ", handing to front end"
  runJs indexHtml ("http://127.0.0.1:" <> encodeUtf8 (T.pack $ show actualPort)) jsm

-- | The page a phone gets (the HTTPS remote-access port): the browser index
-- page ('IDE.Web.WarpJSaddle.indexHtml', which loads jsaddle.js) with
-- 'reconnectJs' first.
--
-- It also loads the editor and terminal bundles ('pageBundles', about 1.8 MB)
-- itself, before jsaddle.js starts the connection: as files they are cached
-- by the phone, where sent through the websocket they came again on every
-- launch, reconnect and reload.  Each URL carries its file's version
-- ('bundleUrls'), so a rebuilt leksah is never served a stale copy.
remoteIndexHtml :: [Text] -> ByteString
remoteIndexHtml bundles = encodeUtf8 $ T.unlines $
  [ "<!DOCTYPE html>"
  , "<html>"
  , "<head>"
  , "<meta charset=\"utf-8\">"
  , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1, maximum-scale=1, user-scalable=no\">"
  , "<title>Leksah</title>"
  , "<script>" <> reconnectJs <> "</script>"
  , "</head>"
  , "<body>"
  , "</body>"
  ] <>
  [ "<script src=\"" <> u <> "\"></script>" | u <- bundles ] <>
  [ "<script>window.leksahBundlesPreloaded = true;</script>" | not (null bundles) ] <>
  [ "<script src=\"/jsaddle.js\"></script>"
  , "</html>"
  ]

-- | The editor and terminal bundles every page needs before leksah builds
-- it, in load order, relative to the data dir:
--
-- * CodeMirror 6 (@window.LeksahCM@); it injects its own styles, the editor
--   theme included, at runtime, so there is no CSS to load;
-- * xterm.js and its addons, as globals (@Terminal@, @FitAddon@, …):
--   unicode11 because xterm.js defaults to Unicode 6, where emoji measure
--   width 1 and misalign everything after them (modern apps and tmux assume
--   2); image for SIXEL, iTerm2 OSC 1337 and kitty graphics (a program in a
--   tmux pane wraps them in tmux's DCS passthrough, which
--   "IDE.Web.KittyGraphics" unwraps on the way in, and serves the
--   transmission media the addon can't); clipboard for OSC 52, so vim and
--   tmux copy-mode, over ssh too, can set the system clipboard.
pageBundles :: [FilePath]
pageBundles =
  [ "cm6/leksah-cm6.js"
  , "xterm/xterm.js"
  , "xterm/addon-fit.js"
  , "xterm/addon-webgl.js"
  , "xterm/addon-unicode11.js"
  , "xterm/addon-search.js"
  , "xterm/addon-image.js"
  , "xterm/addon-clipboard.js"
  ]

-- | 'pageBundles' as URLs on leksah's own server, each with a version query
-- from the file's size and modification time.  The static server ignores
-- the query, and sends these with a year's max-age, so the query is what
-- makes a phone fetch a bundle again after it changes.
bundleUrls :: FilePath -> IO [Text]
bundleUrls dataDir = forM pageBundles $ \b -> do
  let f = dataDir </> b
  size <- getFileSize f
  mtime <- getModificationTime f
  let stamp = show size <> "-" <> show (floor (utcTimeToPOSIXSeconds mtime) :: Integer)
  return $ "/" <> T.pack b <> "?v=" <> T.pack stamp

-- | Keeps a phone's page connected through restarts, sleep and app switches.
-- jsaddle.js reconnects only on an error, and its reload-on-restart needs
-- debugWrapper, which the native app's server doesn't run, so:
--
-- * every websocket the page opens is watched: once an open one closes, a
--   banner says so, the server is polled, and the page reloads when it
--   answers (a 403 reloads too, so the app's handling of a refused phone
--   takes over);
-- * when the page is hidden (another app, the phone locking) it hangs up
--   cleanly, and reloads when shown again: leksah keeps its window for it
--   ('claimRemoteWindow');
-- * a connection can die silently (the Mac asleep): when nothing has come
--   for 20 s (or for 4 s, at a touch or a key), the page checks the server
--   answers, and reconnects if not.
reconnectJs :: Text
reconnectJs = T.unlines
  [ "(function(){"
  , "  var Native = window.WebSocket, socks = [], reloading = false, suspended = false;"
  , "  var lastHeard = Date.now();"
  , "  function banner(text){"
  , "    var d = document.getElementById('leksah-reconnect');"
  , "    if (!d) {"
  , "      d = document.createElement('div');"
  , "      d.id = 'leksah-reconnect';"
  , "      d.style.cssText = 'position:fixed;left:50%;top:12px;transform:translateX(-50%);z-index:2147483647;' +"
  , "        'padding:8px 14px;border-radius:8px;background:rgba(40,40,44,.95);color:#ddd;' +"
  , "        'font:14px -apple-system,system-ui,sans-serif;box-shadow:0 2px 12px rgba(0,0,0,.5)';"
  , "      (document.body || document.documentElement).appendChild(d);"
  , "    }"
  , "    d.textContent = text;"
  , "  }"
  , "  function closeAll(){"
  , "    socks.forEach(function(ws){ try { ws.close(); } catch (e) {} });"
  , "    socks = [];"
  , "  }"
  , "  function probe(timeoutMs){"
  , "    var ctl = window.AbortController ? new AbortController() : null;"
  , "    var t = ctl ? setTimeout(function(){ ctl.abort(); }, timeoutMs) : null;"
  , "    return fetch('/', { cache: 'no-store', credentials: 'same-origin', signal: ctl ? ctl.signal : undefined })"
  , "      .then(function(r){ clearTimeout(t); return r; },"
  , "            function(e){ clearTimeout(t); throw e; });"
  , "  }"
  , "  function waitAndReload(){"
  , "    if (reloading || suspended) return;"
  , "    reloading = true;"
  , "    closeAll();"
  , "    banner('Reconnecting to leksah…');"
  , "    var tries = 0;"
  , "    (function poll(){"
  , "      if (suspended) return;"
  , "      probe(5000)"
  , "        .then(function(r){ if (r.ok || r.status === 403) location.reload(); else setTimeout(poll, 1500); })"
  , "        .catch(function(){ setTimeout(poll, Math.min(5000, 1000 + 500 * tries++)); });"
  , "    })();"
  , "  }"
  , "  function Watched(url, protocols){"
  , "    var ws = protocols === undefined ? new Native(url) : new Native(url, protocols);"
  , "    var opened = false;"
  , "    socks.push(ws);"
  , "    ws.addEventListener('open', function(){ opened = true; lastHeard = Date.now(); });"
  , "    ws.addEventListener('message', function(){ lastHeard = Date.now(); });"
  , "    ws.addEventListener('close', function(){"
  , "      socks = socks.filter(function(s){ return s !== ws; });"
  , "      if (opened) waitAndReload();"
  , "    });"
  , "    return ws;"
  , "  }"
  , "  Watched.prototype = Native.prototype;"
  , "  ['CONNECTING','OPEN','CLOSING','CLOSED'].forEach(function(k){ Watched[k] = Native[k]; });"
  , "  window.WebSocket = Watched;"
  , "  // Going away (another app, the phone locking): hang up cleanly, so leksah"
  , "  // isn't left waiting on a page that can't answer, and keeps this window"
  , "  // for when it comes back."
  , "  window.__leksahSuspend = function(){"
  , "    if (suspended) return;"
  , "    suspended = true;"
  , "    closeAll();"
  , "  };"
  , "  window.__leksahResume = function(){"
  , "    if (suspended || reloading) { banner('Reconnecting to leksah…'); location.reload(); }"
  , "  };"
  , "  document.addEventListener('visibilitychange', function(){"
  , "    if (document.hidden) window.__leksahSuspend(); else window.__leksahResume();"
  , "  });"
  , "  window.addEventListener('pagehide', function(){ window.__leksahSuspend(); });"
  , "  // A connection can die without a word (the Mac asleep, the network gone):"
  , "  // if nothing has come from leksah for a while, check that it answers."
  -- Each check is a request, and on a phone a radio wake-up, so an idle page
  -- (nothing on screen changing, nothing heard) checks only every 20s.  What
  -- matters is noticing by the time the page is USED: a touch or a key after
  -- 4s of quiet checks at once (one check at a time), so a dead connection
  -- shows its banner within the check's 5s timeout of being touched.
  , "  var probing = false;"
  , "  function check(quietMs){"
  , "    if (probing || suspended || reloading || document.hidden) return;"
  , "    if (Date.now() - lastHeard < quietMs) return;"
  , "    probing = true;"
  , "    probe(5000).then(function(r){ probing = false;"
  , "                                  if (r.ok) lastHeard = Date.now(); else waitAndReload(); },"
  , "                     function(){ probing = false; waitAndReload(); });"
  , "  }"
  , "  setInterval(function(){ check(20000); }, 20000);"
  , "  ['touchstart', 'pointerdown', 'keydown'].forEach(function(ev){"
  , "    document.addEventListener(ev, function(){ check(4000); }, { capture: true, passive: true });"
  , "  });"
  , "})();"
  ]

debugJSaddle :: Int -> JSM () -> IO ()
debugJSaddle p f = do
  dataDir <- getDataDir
  debugWrapper $ \withRefresh registerContext ->
    serveLeksah p =<<
      -- (leksah's jsaddleOr: a browser that reloads or closes retires its
      -- window instead of wedging every other — "IDE.Web.WarpJSaddle")
      jsaddleOrWatched defaultConnectionOptions
                (registerContext >> addDebugMenu >> f >> syncPoint)
                (withRefresh $ \req sendResponse ->
          case (W.requestMethod req, W.pathInfo req) of
              ("GET", ["jsaddle.js"]) ->
                   sendResponse
                      $ W.responseLBS H.status200
                          [("Content-Type", "application/javascript")]
                      $ jsaddleJs True
              -- jsaddle-terminal: the per-pane iframe page (see startJSaddle).
              ("GET", ["jsaddle-terminal", "frame", k])
                | T.all (\c -> isAlphaNum c || c == '.' || c == '_') k ->
                   sendResponse
                      $ W.responseLBS H.status200
                          [("Content-Type", "text/html; charset=utf-8")]
                      $ bootstrapHtml (LBS.fromStrict (encodeUtf8 k))
              -- jsaddle-terminal: sync-callback round trip (see startJSaddle).
              ("POST", ["jsaddle-terminal", "sync", k]) -> do
                  body <- W.strictRequestBody req
                  mreply <- tunnelSyncRequest k (BS.toStrict body)
                  sendResponse $ case mreply of
                    Just batch -> W.responseLBS H.status200
                        [("Content-Type", "application/json")]
                        (LBS.fromStrict batch)
                    Nothing -> W.responseLBS H.status504 [] "no such tunnel"
              _ -> staticApp (defaultWebAppSettings dataDir) req sendResponse)
--                      $ W.responseLBS H.status404
--                          [("Content-Type", "text/plain")]
--                     "Not found")
#endif

css :: LT.Text
css = render $ do
    fontFace $ do
        fontFamily ["Hasklig"] []
        fontStyle normal
        fontWeight normal
        fontFaceSrc [FontFaceSrcUrl "/fonts/Hasklig-Regular.otf" (Just OpenType)]
    "body" ? do
        fontFamily
          ["-apple-system"
          ,"BlinkMacSystemFont"
          ,"Segoe UI"
          ,"Helvetica"
          ,"Arial"
          ,"sans-serif"
          ,"Apple Color Emoji"
          ,"Segoe UI Emoji"
          ,"Segoe UI Symbol"
          ] []
        fontSize (px 12)
        margin nil nil nil nil
        background bgColor
        color fgColor
    ".leksah" ? do
        width (pct 100)
        height (pct 100)
    contextMenuCss
    layoutCss
    menuCss
    menubarCss
    toolbarCss
    workspaceCss
    editorCss
    errorsCss
    logCss
    grepCss
    findbarCss
    statusbarCss
    tabsCss
    flipperCss
    aiPickerCss
    terminalCss
    terminalsCss
    agentsCss
    teamCss
    managerCss
    changesCss
    gitLogCss
    reviewCss
    tasksCss
    planCss
    compareCss
    preferencesCss
    shortcutsCss
    welcomeCss
    browserCss
    flakeCss

-- Fallback label for a terminal that hasn't reported a window title yet.
-- | A tab's display label (shared by the tab buttons and the flipper).  Terminals
-- are labelled by their tmux session name (looked up by session id in the names
-- map), falling back to the id itself if not yet known.
tabLabelText :: TabKey -> Map Text Text -> Text
tabLabelText k names = case k of
  WorkspaceKey   -> "Workspace"
  ErrorsKey      -> "Errors"
  LogKey         -> "Log"
  GrepKey        -> "Grep"
  -- The pane is the tmux hierarchy (sessions ▸ windows ▸ panes), and the label
  -- says so: "Tmux", not "Terminals" — which read as a list of terminal tabs.
  TerminalsKey   -> "Tmux"
  TerminalKey n  -> M.findWithDefault n n names
  LeksahWinKey n -> n   -- tab buttons label leksah windows themselves
                        -- (session name / first view); this is a fallback
  MetadataKey    -> "Metadata"
  AgentsKey      -> "Agents"
  ChangesKey     -> "Changes"
  PreferencesKey -> "Preferences"
  ShortcutsKey   -> "Shortcuts"
  TeamKey        -> "Team"
  ManagerKey     -> "Manager"
  WelcomeKey _   -> "Welcome"
  BrowserKey n   -> "Browser " <> T.pack (show n)
  GitLogKey _ b  -> "Log: " <> b
  ReviewKey d    -> "Review: " <> T.pack (takeFileName (dropTrailingPathSeparator d))
  TasksKey       -> "Agent Tasks"
  PlanKey d _    -> "Plan: " <> T.pack (takeFileName (dropTrailingPathSeparator d))
  CompareKey d _ -> "Compare: " <> T.pack (takeFileName (dropTrailingPathSeparator d))
  EditorKey file -> T.pack (takeFileName file)

-- | The leading B&W icon (an SVG path under @/pics@) for a side-pane tree tab, or
-- 'Nothing' for tabs shown by their label alone (editors, terminals, …).
tabIconSrc :: TabKey -> Maybe Text
tabIconSrc k = case k of
  WorkspaceKey   -> Just "/pics/workspace.svg"
  TerminalsKey   -> Just "/pics/terminals.svg"
  MetadataKey    -> Just "/pics/metadata.svg"
  AgentsKey      -> Just "/pics/tree-claude.svg"
  ErrorsKey      -> Just "/pics/errors.svg"
  LogKey         -> Just "/pics/log.svg"
  GrepKey        -> Just "/pics/grep.svg"
  ChangesKey     -> Just "/pics/changes.svg"
  ShortcutsKey   -> Just "/pics/shortcuts.svg"
  TeamKey        -> Just "/pics/tree-claude.svg"
  ManagerKey     -> Just "/pics/tree-claude.svg"
  WelcomeKey{}   -> Just "/pics/docs.svg"
  BrowserKey{}   -> Just "/pics/browser.svg"
  GitLogKey{}    -> Just "/pics/tree-git.svg"
  ReviewKey{}    -> Just "/pics/tree-git.svg"
  TasksKey       -> Just "/pics/tree-claude.svg"
  PlanKey{}      -> Just "/pics/tree-claude.svg"
  CompareKey{}   -> Just "/pics/tree-claude.svg"
  EditorKey file -> Just (fileIconSrc file)
  _              -> Nothing

-- | The file-type icon (same set the Workspace file tree uses) for an editor
-- tab, keyed by extension.
fileIconSrc :: FilePath -> Text
fileIconSrc file = "/pics/" <> case takeExtension file of
  ".cabal" -> "tree-file-cabal.svg"
  ".hs"    -> "tree-file-hs.svg"
  ".lhs"   -> "tree-file-hs.svg"
  _        -> "tree-file.svg"

-- | The active @(window index, pane index)@ of a tmux session (by id), from the
-- pane tree; falls back to the first window/pane, or 'Nothing' if it has none.
-- | The path a tab is showing, for the active project to follow: an editor's
-- file, a git log's or review's checkout, or — for a leksah window — its
-- focused pane's: a view's path, or a terminal's working directory (as
-- polled with the tree).
panePathOfKey :: WebUi -> Map Text (Text, [TmuxWindow]) -> TabKey -> Maybe FilePath
panePathOfKey ui tree k = case focusedView of
    Just vk -> tabKeyPath vk
    Nothing -> case focusedTmuxPane ui tree k of
      Just p  -> T.unpack (tpPath p) <$ guard (not (T.null (tpPath p)))
      Nothing -> tabKeyPath k
  where
    focusedView = case k of
      LeksahWinKey n -> do
        lw <- M.lookup n (ui ^. leksahWindows)
        PaneContent (PaneView vk) _ <- lwFocused lw >>= (`M.lookup` lwPanes lw)
        Just vk
      _ -> Nothing

-- | A leksah window tab's focused terminal pane: the active pane of its
-- focused tmux window (of its session's active window, before anything is
-- focused).  'Nothing' when a view is focused, or for any other tab.
focusedTmuxPane :: WebUi -> Map Text (Text, [TmuxWindow]) -> TabKey -> Maybe TmuxPane
focusedTmuxPane ui tree k = case k of
    LeksahWinKey n0 -> go (4 :: Int) n0
    _ -> Nothing
  where
    go depth n = do
      lw <- M.lookup n (ui ^. leksahWindows)
      case lwFocused lw >>= (`M.lookup` lwPanes lw) of
        -- A nested child window: the focus is in ITS focused leaf.
        Just (PaneContent (PaneNested c) _) | depth > 0 -> go (depth - 1) c
        Just (PaneContent (PaneNested _) _) -> Nothing
        mpc -> do
          wins <- snd <$> (lwSession lw >>= (`M.lookup` tree))
          w <- case mpc of
            Just (PaneContent (PaneTmux wid) _) -> find ((== rawTmuxId wid) . twId) wins
            Just (PaneContent _ _)              -> Nothing
            Nothing -> listToMaybe (filter twActive wins ++ wins)
          listToMaybe (filter tpActive (twPanes w) ++ twPanes w)

-- | Every path some open pane shows (see 'panePathOfKey'): what keeps a
-- temporary project in the workspace.  'Nothing' until the tmux tree has
-- been polled — at boot an empty tree would look like every terminal closed.
referencedPaths :: WebUi -> Map Text (Text, [TmuxWindow]) -> Maybe (S.Set FilePath)
referencedPaths ui tree
  | M.null tree = Nothing
  | otherwise = Just . S.fromList $
      mapMaybe tabKeyPath (concatMap _wwWide0 (M.elems (ui ^. webWindows)))
      ++ [ p | lw <- M.elems (ui ^. leksahWindows)
             , PaneContent (PaneView vk) _ <- M.elems (lwPanes lw)
             , Just p <- [tabKeyPath vk] ]
      ++ [ T.unpack (tpPath p) | (_, wins) <- M.elems tree, w <- wins
                               , p <- twPanes w, not (T.null (tpPath p)) ]

activePaneOfSession :: Text -> Map Text (Text, [TmuxWindow]) -> Maybe (Int, Int)
activePaneOfSession n tree = do
  (_, wins) <- M.lookup n tree
  w <- listToMaybe (filter twActive wins ++ wins)
  p <- listToMaybe (filter tpActive (twPanes w) ++ twPanes w)
  return (twIndex w, tpIndex p)

-- | The spoken location of a session's belled window — the name of the agent in
-- its active pane, if it is one; otherwise the tmux (terminal) window NAME, then
-- the pane number when the window has more than one pane, e.g.
-- "leksah, 1" (or just "leksah" for a single-pane window; no "window"/"pane"
-- words, and NOT the OS window name) — for the terminal-bell announcement.
-- The pane that rang when it is known (a control-mode pane's bell carries its
-- @#{pane_id}@ — the only way to tell agents apart in the shared Agents
-- session), else the session's current window's active pane.
bellLocation :: Text -> Maybe Text -> Map Text (Text, [TmuxWindow]) -> Maybe Text
bellLocation n mp tree = do
  (_, wins) <- M.lookup n tree
  let rang = do
        p <- mp
        listToMaybe [ (w', pn) | w' <- wins, pn <- twPanes w', tpId pn == p ]
  w <- (fst <$> rang) <|> listToMaybe (filter twActive wins ++ wins)
  let name = stripIdxPrefix (twIndex w) (twLabel w)
      pane = (snd <$> rang) <|> windowActivePane w
      pnum = maybe (twIndex w) tpIndex pane
  -- An agent is announced by its own name ("Wren") — unique, and what its tab
  -- says, so no pane number is needed.  A lone pane needs no number either —
  -- the window name alone locates it.
  return $ case tpAgentName =<< pane of
    Just a -> a
    Nothing | length (twPanes w) <= 1 -> name
            | otherwise               -> name <> ", " <> T.pack (show pnum)

-- | Resolve a tmux @#{pane_id}@ (e.g. @%5@) in the terminal keyed @sess@ (its
-- 'allTreeD' key: a local @$id@ or a remote @ssh://…@ tab key) to its flipper
-- item @(session, window index, pane index)@.  The lookup MUST be scoped to the
-- session: pane ids are unique only per tmux server, so a remote server's @%1@
-- also matches the local @%1@ — and an unscoped scan resolved a click on the
-- remote pane to the local one (whichever key sorts first).  An empty @sess@
-- (an old page without @data-session@) falls back to the unscoped scan.
-- This is a pure *translation* of a pane leksah already identified (a click or a
-- leksah-issued select) into the indices 'FlipPane' carries — NOT a reading of
-- "which pane tmux thinks is active", so it stays a leksah-owned recency signal.
flipForPaneId :: Text -> Text -> Map Text (Text, [TmuxWindow]) -> Maybe FlipItem
flipForPaneId sess pid tree = listToMaybe
  [ FlipPane n (twIndex w) (tpIndex p)
  | (n, (_, wins)) <- if T.null sess then M.toList tree
                        else maybe [] (\e -> [(sess, e)]) (M.lookup sess tree)
  , w <- wins, p <- twPanes w, tpId p == pid ]

-- | Split the @"SESSION\t%PANE"@ a page's pane-focus JS hands over (see
-- 'leksahFocusedTermPane' / 'leksahPaneFocus') into its two halves; text with no
-- tab is a bare pane id.
splitPaneRef :: Text -> (Text, Text)
splitPaneRef t = case T.breakOn "\t" t of
    (p, "") -> ("", p)
    (s, rest) -> (s, T.drop 1 rest)

-- | The flip item representing a whole session — its active (or first) window's
-- active (or first) pane, from the tree.  Used to float a terminal to the MRU
-- front when we know only its session (e.g. its connection dropped and the
-- Retry page appeared); 'Nothing' when the session isn't in the tree.
flipForSession :: Text -> Map Text (Text, [TmuxWindow]) -> Maybe FlipItem
flipForSession s tree = do
  (_, wins) <- M.lookup s tree
  w <- listToMaybe (filter twActive wins ++ wins)
  p <- listToMaybe (filter tpActive (twPanes w) ++ twPanes w)
  pure (FlipPane s (twIndex w) (tpIndex p))

-- | The flip item for a Terminals-tree selection of a session ('Nothing'
-- window), a window ('Just' window, 'Nothing' pane) or an exact pane, resolved
-- against the tree.  A given pane index is trusted; otherwise the selected
-- window's (or the session's active/first window's) active-or-first pane is
-- used.  'Nothing' when the session/window isn't in the tree (e.g. a remote
-- terminal not open yet).
flipForSel :: Text -> Maybe Int -> Maybe Int -> Map Text (Text, [TmuxWindow]) -> Maybe FlipItem
flipForSel s mw mp tree = do
  (_, wins) <- M.lookup s tree
  w <- case mw of
         Just wi -> find ((== wi) . twIndex) wins
         Nothing -> listToMaybe (filter twActive wins ++ wins)
  pidx <- case mp of
            Just p  -> Just p
            Nothing -> tpIndex <$> listToMaybe (filter tpActive (twPanes w) ++ twPanes w)
  pure (FlipPane s (twIndex w) pidx)

-- | Flipper label for a tmux pane.
--
-- A pane running a named agent is labelled by THAT agent — "Raven — fix the
-- CI failure" — whichever pane of its window is active, followed by
-- " · session" only when the agent lives in a session named after something
-- else (a split inside another agent's session) — never for the shared
-- Agents session, where every agent lives.  The window-level label
-- ('windowTabLabel') describes the window's active pane, so using it here gave
-- every pane of a split window the same agent, and repeated the agent's name
-- that the session name already carried.
--
-- Any other pane: "session · window", with a trailing " · pane" only when the
-- window has more than one pane (a single-pane window IS the pane, so its name
-- would just be noise), and with a part dropped when it only repeats the one
-- before it.  Uses the session's current tmux name (from the tree, so a rename
-- shows up); the window and pane names come from 'twLabel'/'tpLabel' with
-- their "@idx: @" prefix stripped.
flipPaneLabel :: Text -> Int -> Int -> Map Text (Text, [TmuxWindow]) -> Text
flipPaneLabel n w p tree = case mbPane of
    Just pn | Just a <- tpAgentName pn ->
      a <> maybe "" (" — " <>) (ellipsize 60 <$> (tpClaudeTitle pn >>= nonEmpty))
        <> (if baseName sessName == a || sessName == agentsSessionName
              then "" else " · " <> sessName)
    _ -> T.intercalate " · " . dedupe $
           [sessName, winName] <> [ paneName | length panes > 1 ]
  where
    sessName = maybe n fst (M.lookup n tree)
    stripIdx i lbl = fromMaybe lbl (T.stripPrefix (T.pack (show i) <> ": ") lbl)
    mbWin   = find ((== w) . twIndex) (maybe [] snd (M.lookup n tree))
    panes   = maybe [] twPanes mbWin
    mbPane  = find ((== p) . tpIndex) panes
    -- The window's own name, not 'windowTabLabel' — that one is about the
    -- window's ACTIVE pane, which need not be this one.
    winName = maybe (T.pack (show w)) (\win -> stripIdx (twIndex win) (twLabel win)) mbWin
    paneName = maybe (T.pack (show p)) (stripIdx p . tpLabel) mbPane
    nonEmpty t = if T.null t then Nothing else Just t
    -- "Wren-2" is still Wren's session.
    baseName s = case T.breakOnEnd "-" s of
      (pre, ds) | not (T.null pre), not (T.null ds), T.all isDigit ds -> T.dropEnd 1 pre
      _ -> s
    dedupe (x : y : zs) | x == y = dedupe (x : zs)
    dedupe (x : zs)              = x : dedupe zs
    dedupe []                    = []
    ellipsize k t | T.length t > k = T.take (k - 1) t <> "…"
                  | otherwise      = t

-- | The leading icon (an SVG path under @/pics@) for a flipper entry, or 'Nothing'
-- for entries shown by label alone.  A terminal — whether the item is a whole
-- terminal tab or one of its panes (which is all a terminal flip item ever is) —
-- gets its tmux *window* icon, carrying the same fill/colour alert state the
-- Terminals tree shows (bell/activity/…); a file tab gets its file-type icon;
-- the side-pane tabs reuse 'tabIconSrc'.  The state-carrying window icon means a
-- belled terminal is spottable in the flipper at a glance.
-- ('windowActivePane', 'isClaudeWindow', 'windowIconSrc' and 'windowTabLabel'
-- moved to IDE.Web.Widget.Terminals so the stack tile rows inside the native
-- split leaves — rendered by IDE.Web.Widget.TerminalCC — share them.)

-- (The ⌘D pane-overlay icon lookup — 'flipOverlayKey' — lived here until the
-- native split layouts retired the overlays.)

flipIconSrc :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> FlipItem -> Maybe Text
flipIconSrc lws tree fi = case fi of
        FlipPane n w p          -> Just (paneIcon n w p)
        FlipTab (TerminalKey n) -> Just (winIcon n (activeWinIdx n))
        FlipTab k               -> tabIconSrc k
        FlipView n l            -> case viewKeyOf lws n l of
          -- A terminal shown as a VIEW leaf (the browser demo's showcase
          -- agent): its session's pane icon — the agent's face.
          Just (TerminalKey s)
            | Just (win, pn) <- viewLeafPane tree s -> Just (paneIconSrc win pn)
          mk -> mk >>= tabIconSrc
  where
    winIcon n w = case M.lookup n tree >>= find ((== w) . twIndex) . snd of
        Just win -> windowIconSrc win
        Nothing  -> "/pics/tree-window-idle.svg"
    -- A pane wears its OWN icon (its agent's face), not its window's.
    paneIcon n w p = case M.lookup n tree >>= find ((== w) . twIndex) . snd of
        Just win | Just pn <- find ((== p) . tpIndex) (twPanes win) -> paneIconSrc win pn
        _ -> winIcon n w
    activeWinIdx sid = maybe 0 twIndex $ M.lookup sid tree
        >>= (\wins -> listToMaybe (filter twActive wins ++ wins)) . snd

-- ('stripIdxPrefix' moved to IDE.Web.Widget.Terminals with the tile helpers.)

-- | A CSS @order@ style attribute for a wide0 tab button (empty off wide0).
orderStyle :: Maybe Int -> Map Text Text
orderStyle = maybe mempty (\n -> "style" =: ("order:" <> T.pack (show n)))

-- | The side- and bottom-bar panes in their strips' order: the Nth entry is
-- what ⌥⌘N / ⌃⌘N navigates to, and what its ⌘-held badge shows.
numberedTallTabs, numberedWide1Tabs :: [TabKey]
numberedTallTabs  = [WorkspaceKey, AgentsKey, TerminalsKey]
numberedWide1Tabs = [ErrorsKey, LogKey, GrepKey, ChangesKey, ManagerKey]

-- | The ⌘-held navigation badge for a side-/bottom-bar tab button (hidden
-- until body.leksah-show-badges; see badgesJs).
tabShortcutBadge :: MonadWidget t m => Text -> TabKey -> m ()
tabShortcutBadge area k = case area of
    "tall"  -> mk "\8997\8984" numberedTallTabs
    "wide1" -> mk "\8963\8984" numberedWide1Tabs
    _       -> return ()
  where
    mk pre ks = forM_ (elemIndex k ks) $ \i ->
        when (i < 9) . elAttr "span" ("class" =: "leksah-shortcut-badge") $ do
            text (pre <> T.pack (show (i + 1)))
            hosted <- liftIO getBrowserHosted
            elAttr "span" ("class" =: "leksah-flip-suffix") $ text (flipHintText hosted)

-- | The wide0 tab-button order, taken from the flipper's item list: each tmux
-- window (identified by @Left (session, window)@, collapsed from its panes) and
-- each non-terminal tab (@Right key@), in the flipper's MRU-first order, one
-- entry apiece.  Windows of one session are NOT grouped — each is ordered
-- independently, exactly as the flipper cycles panes.  (The list isn't always
-- perfectly current, as noted for the flipper MRU, but it's close.)
buttonOrderOf :: (Text -> Int -> Maybe Text) -> [(Text, FlipItem)] -> [Either (Text, Int) TabKey]
buttonOrderOf owner = nub . map (flipButtonId owner . snd)

-- | The wide0 button identity of a flip item, given the pane→lw resolver
-- ('paneOwnerLw' applied to the current maps): a tmux pane collapses to its
-- OWNING LEKSAH WINDOW's tab — several leksah windows on one session each
-- have their own button, and a pane promotes only its own — falling back to
-- the session's @TerminalKey@ (remote tabs, unadopted strays); a non-terminal
-- tab is @Right key@.  This keys CSS order, ⌘-badges and flip hint chips.
flipButtonId :: (Text -> Int -> Maybe Text) -> FlipItem -> Either (Text, Int) TabKey
flipButtonId owner (FlipPane s w _) =
    Right (maybe (TerminalKey s) LeksahWinKey (owner s w))
flipButtonId _ (FlipView n _) = Right (LeksahWinKey n)
flipButtonId _ (FlipTab k) = Right k

-- | Collapse a wide0 flip-item list to one @(identity, item)@ per button,
-- keeping the first (MRU-most) item for each identity — the representative fired
-- when its ⌘-shortcut is pressed, and the head is the active (shown) button.
dedupButtons :: (Text -> Int -> Maybe Text) -> [(Text, FlipItem)] -> [(Either (Text, Int) TabKey, FlipItem)]
dedupButtons owner = go []
  where
    go _ [] = []
    go seen ((_, fi) : rest)
      | i `elem` seen = go seen rest
      | otherwise     = (i, fi) : go (i : seen) rest
      where i = flipButtonId owner fi

-- | The @data-flipkey@ string a tab button carries, so a published flip target
-- (see 'hintTarget'/'hintsJs') can find the button in the DOM.  'hintTarget'
-- produces the same strings for the published target.  (Tmux windows resolve
-- through their owning leksah window's @tab:lw:N@ — see 'paneButtonKey'.)
tabFlipKey :: TabKey -> Text
tabFlipKey k = "tab:" <> case k of
    WorkspaceKey   -> "workspace"
    ErrorsKey      -> "errors"
    LogKey         -> "log"
    GrepKey        -> "grep"
    TerminalsKey   -> "terminals"
    MetadataKey    -> "metadata"
    AgentsKey      -> "agents"
    ChangesKey     -> "changes"
    PreferencesKey -> "preferences"
    ShortcutsKey   -> "shortcuts"
    TeamKey        -> "team"
    ManagerKey     -> "manager"
    WelcomeKey n   -> "welcome:" <> T.pack (show n)
    BrowserKey n   -> "browser:" <> T.pack (show n)
    TerminalKey s  -> "terminal:" <> s
    LeksahWinKey n -> "lw:" <> n
    GitLogKey d b  -> "gitlog:" <> T.pack d <> ":" <> b
    ReviewKey d    -> "review:" <> T.pack d
    TasksKey       -> "tasks"
    PlanKey d p    -> "plan:" <> T.pack d <> ":" <> p
    CompareKey d p -> "compare:" <> T.pack d <> ":" <> p
    EditorKey f    -> "editor:" <> T.pack f

-- | Where the ⌘` hint chip should sit for the flipper's one-press destination
-- @fi@: on the on-screen terminal pane it would go to (@Left paneId@, when the
-- front wide0 tab is the leksah window OWNING the pane's tmux window — every
-- owned window renders all the time now, so ownership IS visibility), else on
-- the tab button that would be selected (@Right flipKey@).  'owner' is
-- 'paneOwnerLw' over the current maps; 'front' the active wide0 tab key.
hintTarget :: (Text -> Int -> Maybe Text) -> Maybe TabKey -> Map Text (Text, [TmuxWindow]) -> FlipItem -> Maybe (Either Text Text)
hintTarget owner front tree = \case
    FlipPane s w p
      | paneOnScreen owner front tree s w
      , Just win <- windowOf s w
      , Just pn <- find ((== p) . tpIndex) (twPanes win)
      -> Just (Left (tpId pn))                       -- on-screen sibling pane
      | otherwise -> Just (Right (paneButtonKey owner s w))
                                                     -- off-screen: its own tab
    FlipTab (TerminalKey n)                          -- a remote terminal tab
      | M.member n tree -> Just (Right (tabFlipKey (TerminalKey n)))
      | otherwise -> Nothing
    FlipTab k -> Just (Right (tabFlipKey k))
    FlipView n _ -> Just (Right (tabFlipKey (LeksahWinKey n)))
  where
    windowOf s w = M.lookup s tree >>= find ((== w) . twIndex) . snd

-- | The @data-flipkey@ of the tab button a pane item resolves to: its owning
-- leksah window's, else its session's remote tile.  Matches what
-- 'mkTabButtons' stamps on the buttons.
paneButtonKey :: (Text -> Int -> Maybe Text) -> Text -> Int -> Text
paneButtonKey owner s w =
    maybe (tabFlipKey (TerminalKey s)) (tabFlipKey . LeksahWinKey) (owner s w)

-- | Is pane-carrying tmux window @w@ of session @s@ rendered by the ACTIVE
-- wide0 tab?  Its owning leksah window's tab for local sessions; for a remote
-- tab (no lw), tmux's current window of that session.
paneOnScreen :: (Text -> Int -> Maybe Text) -> Maybe TabKey -> Map Text (Text, [TmuxWindow]) -> Text -> Int -> Bool
paneOnScreen owner front tree s w = case front of
    Just (LeksahWinKey i) -> owner s w == Just i
    Just (TerminalKey n)  -> n == s && maybe False twActive
        (M.lookup s tree >>= find ((== w) . twIndex) . snd)
    _                     -> False

-- | How to highlight the flipper's live selection @fi@: @(Just paneId, tabKey)@
-- where @paneId@ is set only when the selection is a pane the active wide0 tab
-- renders (→ move the active-pane shadow onto it), and @tabKey@ is the
-- @data-flipkey@ of the tab button to tint with the hover colour (always).
flipSelHighlight :: (Text -> Int -> Maybe Text) -> Maybe TabKey -> Map Text (Text, [TmuxWindow]) -> FlipItem -> (Maybe Text, Text)
flipSelHighlight owner front tree = \case
    FlipPane s w p ->
        ( case windowOf s w of
            Just win | paneOnScreen owner front tree s w ->
                tpId <$> find ((== p) . tpIndex) (twPanes win)
            _ -> Nothing
        , paneButtonKey owner s w )
    FlipTab (TerminalKey n) -> (Nothing, tabFlipKey (TerminalKey n))
    FlipTab k               -> (Nothing, tabFlipKey k)
    FlipView n _            -> (Nothing, tabFlipKey (LeksahWinKey n))
  where
    windowOf s w = M.lookup s tree >>= find ((== w) . twIndex) . snd

-- | The flipper's item list: MRU order first, then every current tmux pane and
-- non-terminal tab (a terminal is represented only by its panes).  The flipper
-- is global across OS windows: @otherTabs@ are the non-terminal wide0 tabs
-- (editors) owned by OTHER windows — tmux panes are already global (they come
-- from @tree@, not per-window), so only editor tabs need adding here.  On
-- commit, a selection owned by another window raises that window (see the
-- ownership split in 'main').
buildFlipItems :: Map Text LeksahWindow -> [FlipItem] -> [(Text, TabKey)] -> [TabKey] -> Map Text (Text, [TmuxWindow]) -> S.Set (Text, Int) -> [(Text, FlipItem)]
buildFlipItems lws mru rt otherTabs tree hidden =
  let -- A tmux window shown by a terminal VIEW leaf (the browser demo's
      -- showcase agent) flips as that leaf's 'FlipView'; listing its panes
      -- too would show it twice ('viewLeafWindows').
      viewShown = viewLeafWindows lws tree
      panes = [ FlipPane n (twIndex w) (tpIndex p)
              | (n, (_, wins)) <- M.toList tree, w <- wins, p <- twPanes w
              , not ((n, twIndex w) `S.member` hidden)
              , not ((n, twIndex w) `M.member` viewShown) ]
      -- Terminal-family tabs are represented by their PANES (from the tree):
      -- a leksah window's tmux panes flip individually, and its native VIEW
      -- panes (editor/git-log/browser leaves) each flip as a 'FlipView'.
      views = [ FlipView n l
              | (n, lw) <- M.toList lws
              , (LeafId l, pc) <- M.toList (lwPanes lw)
              , PaneView _ <- [pcKind pc] ]
      notTerm (TerminalKey _)  = False
      notTerm (LeksahWinKey _) = False
      notTerm _                = True
      tabs    = [ FlipTab k | (_, k) <- rt, notTerm k ]
             ++ [ FlipTab k | k <- otherTabs, notTerm k ]
      present = panes ++ views ++ tabs
      ordered = filter (`elem` present) mru ++ filter (`notElem` mru) present
      areaOf (FlipPane {}) = "wide0"
      areaOf (FlipView {}) = "wide0"
      areaOf (FlipTab k)   = maybe "wide0" fst (find ((== k) . snd) rt)
  in [ (areaOf fi, fi) | fi <- ordered ]

-- | The highest @N@ among existing @leksah-N@ session names (0 if none), given
-- @(session id, name)@ pairs — so a new terminal is named one past it.
maxLeksahNum :: [(Text, Text)] -> Int
maxLeksahNum xs = foldr max 0
  [ n | (_, name) <- xs
      , Just rest <- [T.stripPrefix "leksah-" name]
      , Just n <- [readMaybe (T.unpack rest)] ]

-- | The first terminal window flagged for attention — a BLOCKED Claude session
-- (waiting on an approval prompt) first, then bell (a teammate wants input),
-- then activity (new output) — as @(session id, window index)@.  The
-- jump-to-teammate command targets this; selecting a window clears its
-- bell/activity flag — and a blocked window only counts while it is NOT its
-- session's current window (mirroring tmux's bell rule) — so pressing the key
-- repeatedly walks through every window wanting attention in turn.
firstAlertWindow :: Map Text (Text, [TmuxWindow]) -> Maybe (Text, Int)
firstAlertWindow tree =
  let flagged pick = [ (sid, twIndex w) | (sid, (_, ws)) <- M.toList tree, w <- ws, pick w ]
      blocked w = not (twActive w)
               && any ((== Just "waiting") . tpClaudeStatus) (twPanes w)
  in listToMaybe (flagged blocked ++ flagged twBell ++ flagged twActivity)

-- | Defines @window.leksahOccurrenceVisible(path, containerSel)@: true when some
-- node tagged @data-reveal-key=path@ inside @containerSel@ is currently rendered
-- and within that container's viewport.  Scoping by container keeps the
-- workspace and metadata trees from matching each other's nodes.  Used to
-- suppress reveal/scroll when the focused file is already visible (it can appear
-- in a tree more than once).
-- | The ⌘W close-menu highlight hooks.  The active-pane highlight itself is
-- now pure model-driven CSS — every pane's chrome ('.terminal-cc-hl' markers
-- \/ '.pane-chrome' leaf divs \/ the '.tab.tab-active' outline) carries its
-- own ring, so nothing here measures or follows anything.  These two entry
-- points survive because 'renderCloseMenu' highlights an ARBITRARY target
-- (the pane being closed, or the whole terminal for \"Hide Window\") while
-- the menu is open: they just move a class.  'window.leksahUpdatePaneHl'
-- remains as a no-op so any stale caller is harmless.
paneHlJs :: Text
paneHlJs = T.unlines
  [ "(function(){"
  , "  function markerEl(id){ return document.querySelector('.terminal-cc-hl[data-pane='+JSON.stringify(id)+']'); }"
  , "  function paneEl(id){ return document.querySelector('.terminal-cc-pane[data-pane='+JSON.stringify(id)+']'); }"
  , "  function clearCls(cls){ document.querySelectorAll('.'+cls).forEach(function(e){ e.classList.remove(cls); }); }"
  , "  window.leksahMenuShadow = function(paneId, whole){"
  , "    clearCls('menu-target');"
  , "    var t = markerEl(paneId);"
  , "    if (whole) { var p = paneEl(paneId); t = p && p.closest('.terminal-cc'); }"
  , "    if (t) t.classList.add('menu-target');"
  , "  };"
  , "  window.leksahMenuShadowClear = function(){ clearCls('menu-target'); };"
  , "  window.leksahUpdatePaneHl = function(){};"
  , "})();"
  ]

-- | Command-held navigation hints, shown/hidden by the @body.leksah-show-badges@
-- class:
--
--   * ⌘` — the flipper's one-press destination.  Reflex publishes the target via
--     'leksahSetFlipTarget' as either a terminal pane (@%id@) or a tab button
--     (@data-flipkey@); this tags that target's numbered badge (⌘N pane badge,
--     or a tab button's ⌘N/⌥⌘N/⌃⌘N badge) @.leksah-flip-here@, which reveals the
--     hidden \" ⌘`\" suffix inside it — so a coincident target reads \"⌘N ⌘`\".
--   * ⌘D / ⌘⇧D — absolute overlay chips on the active terminal
--     pane (the one a split would act on, found via its shown highlight marker):
--     ⌘D at the bottom-middle, ⌘⇧D at the right-middle.  When no terminal pane
--     is on screen, the same chips land on the visible CONVERTIBLE tab body
--     (.leksah-convertible — an editor / git-log view, see withConvertHint):
--     there ⌘D/⌘⇧D convert the tab to its backing tmux pane and split it.
--
-- Recomputed (rAF-debounced) on focus change, resize, the Meta keydown that
-- reveals the badges, and whenever the flip target changes.
hintsJs :: Text
hintsJs = T.unlines
  [ "(function(){"
  , "  window.leksahFlipTarget = null;"
  , "  function box(){ var c = document.querySelector('.leksah-hints');"
  , "    if(!c){ c = document.createElement('div'); c.className='leksah-hints';"
  , "      c.innerHTML = '<div class=\"leksah-hint leksah-hint-splitd\">\\u2318D</div>'"
  , "        + '<div class=\"leksah-hint leksah-hint-splitr\">\\u2318\\u21e7D</div>';"
  , "      document.body.appendChild(c); }"
  , "    return c; }"
  , "  function shown(el){ if(!el) return false; var cs=getComputedStyle(el);"
  , "    return cs.display!=='none' && cs.visibility!=='hidden' && el.offsetParent!==null; }"
  , "  function put(el,x,y){ el.style.left=x+'px'; el.style.top=y+'px'; el.style.display=''; }"
  -- The on-screen terminal's active-pane box (its .active chrome marker —
  -- markers are always shown now, the class marks the active one); the pane a
  -- ⌘D/⌘⇧D split would act on.  data-pane pairs marker and pane.
  , "  function activePaneEl(){ var ms=document.querySelectorAll('.terminal-cc-hl.active');"
  , "    for(var i=0;i<ms.length;i++){ if(shown(ms[i])){"
  , "      var win=ms[i].closest('.terminal-cc-window'), pid=ms[i].getAttribute('data-pane');"
  , "      var p = (win&&pid) ? win.querySelector('.terminal-cc-pane[data-pane='+JSON.stringify(pid)+']') : null;"
  , "      if(shown(p)) return p; } } return null; }"
  , "  function update(){ var c=box();"
  , "    var sd=c.querySelector('.leksah-hint-splitd'), sr=c.querySelector('.leksah-hint-splitr');"
  , "    sd.style.display='none'; sr.style.display='none';"
  , "    var ap=activePaneEl();"
  , "    if(!ap){ var cs=document.querySelectorAll('.leksah-convertible');"
  , "      for(var k=0;k<cs.length;k++){ if(shown(cs[k])){ ap=cs[k]; break; } } }"
  -- LOCAL rects throughout: 'put' writes style.left/top, which are pre-zoom
  -- lengths, while getBoundingClientRect is post-zoom.  Converting at the
  -- measurement also keeps the -18/-12 nudges in the same units as the chips
  -- they are nudging, so they stay put relative to the chip at every zoom.
  , "    if(ap){ var r=window.leksahLocalRect(ap);"
  , "      put(sd, r.right - 18, r.top + r.height/2);"
  , "      put(sr, r.left + r.width/2, r.bottom - 12); }"
  -- Flip destination: reveal the ⌘` suffix on its numbered badge (a pane by
  -- data-pane, else a tab button's badge by data-flipkey), so it reads "⌘N ⌘`".
  , "    var prev=document.querySelectorAll('.leksah-shortcut-badge.leksah-flip-here');"
  , "    for(var i=0;i<prev.length;i++) prev[i].classList.remove('leksah-flip-here');"
  , "    var ft=window.leksahFlipTarget, badge=null;"
  , "    if(ft && ft.pane){ badge=document.querySelector('.leksah-shortcut-badge[data-pane='+JSON.stringify(ft.pane)+']'); }"
  , "    else if(ft && ft.button){ var tw=document.querySelector('[data-flipkey='+JSON.stringify(ft.button)+']');"
  , "      badge = tw ? tw.querySelector('.leksah-shortcut-badge') : null; }"
  , "    if(badge) badge.classList.add('leksah-flip-here');"
  -- Tab-row badges are position:fixed (to clear the strip's overflow clip): set
  -- each one's coordinates from its tab's live rect, centred just above the row.
  -- Hide any whose tab is scrolled out of its strip.
  , "    var tb=document.querySelectorAll('.tab-buttons .leksah-shortcut-badge');"
  , "    for(var j=0;j<tb.length;j++){ var bg=tb[j];"
  , "      var tw2=bg.closest('.tab-wrap'), strip=bg.closest('.tab-buttons');"
  , "      if(!tw2||!strip||!shown(tw2)){ bg.style.visibility='hidden'; continue; }"
  , "      var tr=window.leksahLocalRect(tw2), srect=window.leksahLocalRect(strip);"
  , "      if(tr.right<=srect.left+1 || tr.left>=srect.right-1){ bg.style.visibility='hidden'; continue; }"
  , "      bg.style.visibility=''; bg.style.left=(tr.left+tr.width/2)+'px'; bg.style.top=(tr.top-14)+'px'; }"
  , "  }"
  , "  var scheduled=false;"
  , "  window.leksahUpdateHints=function(){ if(scheduled) return; scheduled=true;"
  , "    requestAnimationFrame(function(){ scheduled=false; update(); }); };"
  , "  window.leksahSetFlipTarget=function(kind,val){"
  , "    window.leksahFlipTarget = kind==='pane' ? {pane:val} : (kind==='button' ? {button:val} : null);"
  , "    window.leksahUpdateHints(); };"
  -- The flipper's LIVE selection (while it's open): ring the selected pane's
  -- chrome marker (class flip-target — see terminalCss) and tint its tab
  -- button with the hover colour.  Empty button => flipper closed (clear both).
  , "  window.leksahFlipSel = null;"
  , "  window.leksahSetFlipSel=function(pane,button){"
  , "    window.leksahFlipSel = button ? {pane: pane||null, button:button} : null;"
  , "    var prev=document.querySelectorAll('.leksah-flip-sel');"
  , "    for(var i=0;i<prev.length;i++) prev[i].classList.remove('leksah-flip-sel');"
  , "    if(button){ var tw=document.querySelector('[data-flipkey='+JSON.stringify(button)+']');"
  , "      if(tw) tw.classList.add('leksah-flip-sel'); }"
  , "    var pm=document.querySelectorAll('.terminal-cc-hl.flip-target');"
  , "    for(var j=0;j<pm.length;j++) pm[j].classList.remove('flip-target');"
  , "    if(button && pane){ var mk=document.querySelector('.terminal-cc-hl[data-pane='+JSON.stringify(pane)+']');"
  , "      if(mk) mk.classList.add('flip-target'); } };"
  , "  document.addEventListener('focusin', window.leksahUpdateHints, true);"
  , "  window.addEventListener('resize', window.leksahUpdateHints);"
  , "  window.addEventListener('keydown', function(e){ if(e.key==='Meta') window.leksahUpdateHints(); }, true);"
  , "})();"
  ]

-- | Drag-to-resize the side ("tall") and bottom ("wide1") panes.  The dividers'
-- ::after edge strips (see IDE.Web.Layout) are the only grabbable bits; a
-- mousedown on one starts a drag that drives the @--tall-col@ / @--wide1-row@
-- custom properties on the @.leksah@ root live, clamped to sane bounds, and
-- persisted in localStorage so the sizes survive a reload/relaunch.  Handled
-- entirely in JS (document-level, capture phase) because jsaddle-wkwebview
-- dispatches events to Haskell asynchronously, so a reflex handler couldn't
-- track the mouse or preventDefault synchronously.
-- | Drag support for the NATIVE split-leaf dividers (see
-- IDE.Web.Widget.TerminalCC): document-level capture-phase mouse tracking in
-- pure JS — jsaddle-wkwebview dispatches events asynchronously, so a Haskell
-- handler can neither preventDefault nor track a drag smoothly.  Commit on
-- mouseup only: the armed element's @__leksahNativeResize@ callback (set from
-- Haskell) gets the px delta along the divider's axis and folds it into the
-- shared layout.  A translucent bar follows the pointer during the drag so
-- there is feedback without streaming positions through the bridge.
nativeDragJs :: Text
nativeDragJs = T.unlines
  [ "window.LeksahNativeDrag = { arm: function(el, vert) {"
  , "  el.addEventListener('mousedown', function(e){"
  , "    e.preventDefault(); e.stopPropagation();"
  , "    var start = vert ? e.clientX : e.clientY;"
  , "    el.style.background = 'var(--leksah-selection, rgba(100,150,255,0.35))';"
  , "    function mm(ev){ ev.preventDefault();"
  , "      var d = (vert ? ev.clientX : ev.clientY) - start;"
  -- The preview is a CSS translate (LOCAL px) of a pointer delta (VISUAL), so
  -- it needs dividing or the bar runs away from the cursor at zoom > 1.  The
  -- COMMIT below deliberately does not: its `d` is divided by a visual extent
  -- on the Haskell side, and that ratio is already scale-free.
  , "      var dl = window.leksahLocal(d);"
  , "      el.style.transform = vert ? ('translateX('+dl+'px)') : ('translateY('+dl+'px)');"
  , "    }"
  , "    function mu(ev){"
  , "      document.removeEventListener('mousemove', mm, true);"
  , "      document.removeEventListener('mouseup', mu, true);"
  , "      el.style.transform = ''; el.style.background = '';"
  , "      var d = (vert ? ev.clientX : ev.clientY) - start;"
  , "      if (d !== 0 && el.__leksahNativeResize) el.__leksahNativeResize(d);"
  , "    }"
  , "    document.addEventListener('mousemove', mm, true);"
  , "    document.addEventListener('mouseup', mu, true);"
  , "  });"
  , "}};"
  -- Per-leaf font for native VIEW leaves: CodeMirror follows the wrapper's
  -- --leksah-mono-size CSS var by itself; Monaco snapshots its font at
  -- creation, so poke every Monaco editor inside the leaf (n = the override
  -- in px, 0 = back to the global monospace size).
  -- Only reaches editors that ALREADY exist, which is the font-CHANGED case.
  -- A pane BORN with an override is handled in the bundle instead: Monaco
  -- re-reads its container one frame after creation (see createEditor in
  -- monaco/src/leksah-monaco.mjs), because at creation the wrapper is still
  -- detached and has no computed --leksah-mono-size to inherit.
  , "window.leksahSetLeafFont = function(el, n){"
  , "  (function(){"
  , "    try {"
  -- The bundle exposes its monaco namespace as window.LeksahMonaco.monaco;
  -- there is no bare window.monaco, so testing for one made this a silent
  -- no-op and per-pane fonts never reached a Monaco editor at all.  The bare
  -- name is still tried second, in case a future bundle publishes it.
  , "      var mco = (window.LeksahMonaco && window.LeksahMonaco.monaco)"
  , "                || window.monaco;"
  , "      if (!mco || !mco.editor || !mco.editor.getEditors) return;"
  , "      mco.editor.getEditors().forEach(function(e){"
  , "        var d = e.getDomNode();"
  , "        if (d && el.contains(d))"
  , "          e.updateOptions({fontSize: (n || window.__leksahMonoSize)}); });"
  , "    } catch (err) {}"
  , "  })();"
  , "};"
  ]

-- | @:root{--leksah-zoom:1.25}@ for @125@ — this OS window's page zoom, which
-- @Layout.hs@'s @html@ rule feeds to the CSS @zoom@ property.
--
-- The decimal is built by hand from the 'Int' rather than via @show@ on a
-- 'Double', so it is exact and can never come out in scientific notation.  It
-- must stay a BARE number (not @125%@): both CSS (@calc(60vh / …)@) and JS
-- ('leksahLocal') divide by it.
zoomVarCss :: Int -> Text
zoomVarCss pct = ":root{--leksah-zoom:" <> whole <> "." <> frac <> "}"
  where
    (w, f) = abs pct `divMod` 100
    whole  = T.pack (show w)
    frac   = (if f < 10 then "0" else "") <> T.pack (show f)

-- | The window page-zoom helpers.
--
-- CSS @zoom@ splits the page into two coordinate spaces, and this is the one
-- place that difference is spelled out:
--
--   * VISUAL — @getBoundingClientRect()@, @elementFromPoint@, an event's
--     @clientX\/clientY@.  Post-zoom, and the space the viewport itself is in
--     (so it is also what native code wants: one CSS px is still one window
--     point, because zoom does not change @innerWidth@\/@innerHeight@).
--   * LOCAL — @offsetWidth@\/@clientWidth@, @getComputedStyle@ lengths, and
--     anything you WRITE as a CSS length (@style.left@, a custom property, a
--     @translate@).  Pre-zoom.
--
-- Measure→native therefore needs no conversion at all; measure→CSS must divide,
-- and 'leksahLocal' is where that happens so there is one thing to fix if an
-- engine ever reports rects differently.
zoomJs :: Text
zoomJs = T.unlines
  [ "window.leksahZoom = function(){"
  -- From the custom property, not Element.currentCSSZoom: the property is set
  -- by us and readable on every engine, including ones without that API.
  , "  var v = parseFloat(getComputedStyle(document.documentElement)"
  , "                       .getPropertyValue('--leksah-zoom'));"
  , "  return (v > 0) ? v : 1;"
  , "};"
  , "window.leksahLocal = function(px){ return px / window.leksahZoom(); };"
  , "window.leksahLocalRect = function(el){"
  , "  var r = el.getBoundingClientRect(), z = window.leksahZoom();"
  , "  return { left: r.left/z, top: r.top/z, right: r.right/z, bottom: r.bottom/z,"
  , "           width: r.width/z, height: r.height/z };"
  , "};"
  -- The viewport does not change size when the zoom does, so no resize event is
  -- guaranteed.  One synthetic one on the next frame (after layout has settled
  -- at the new scale) covers everything keyed off window resize; it is cheap and
  -- idempotent.  Terminals re-fit their GRID on their own (their ResizeObserver
  -- sees the leaf's page-local box change) but their FONT has to be pushed:
  -- their subtree is counter-zoomed back to 1 so that xterm's mouse maths stays
  -- self-consistent, which means the page zoom is the one thing that does not
  -- reach them by itself.  Synchronously, not in the rAF, so the new size is in
  -- place before the ResizeObserver measures — and from the zoom PASSED IN,
  -- because at this instant the --leksah-zoom style patch may not have landed
  -- yet (see zoomOf).  The rAF repeats it reading the DOM, which costs nothing
  -- when it agrees and covers any caller that had no value to pass.
  , "window.leksahZoomChanged = function(z){"
  , "  try { if (window.LeksahTerm) window.LeksahTerm.applyZoom(z); } catch (_){}"
  , "  requestAnimationFrame(function(){"
  , "    try { if (window.LeksahTerm) window.LeksahTerm.applyZoom(); } catch (_){}"
  , "    try { window.dispatchEvent(new Event('resize')); } catch(_){}"
  , "    if (window.leksahUpdateHints) window.leksahUpdateHints();"
  , "  });"
  , "};"
  ]

resizeBarsJs :: Text
resizeBarsJs = T.unlines
  [ "(function(){"
  , "  if (window.leksahResizeInit) return; window.leksahResizeInit = true;"
  , "  function root(){ return document.querySelector('.leksah'); }"
  , "  var drag = null;"
  , "  document.addEventListener('mousedown', function(e){"
  , "    var t = e.target;"
  , "    if (!t || !t.classList) return;"
  , "    if (t.classList.contains('tall-divider')) drag = 'tall';"
  , "    else if (t.classList.contains('wide1-divider')) drag = 'wide1';"
  , "    else return;"
  , "    e.preventDefault();"
  , "    var r0 = root();"
  , "    if (r0) r0.classList.add(drag === 'tall' ? 'leksah-resizing-tall' : 'leksah-resizing-wide1');"
  , "    document.body.style.cursor = (drag === 'tall') ? 'col-resize' : 'row-resize';"
  , "  }, true);"
  , "  document.addEventListener('mousemove', function(e){"
  , "    if (!drag) return;"
  , "    var r = root(); if (!r) return;"
  -- --tall-col / --wide1-bar are CSS lengths, i.e. LOCAL (pre-zoom), while the
  -- pointer and every rect are VISUAL.  Convert the inputs once, here, and the
  -- arithmetic below is the original — with its px constants still meaning what
  -- they say.  It also keeps the persisted localStorage values local, so they
  -- are zoom-independent and an entry written before this existed still means
  -- the same width.
  , "    var LC = window.leksahLocal;"
  , "    var iw = LC(window.innerWidth), ih = LC(window.innerHeight);"
  , "    var cx = LC(e.clientX), cy = LC(e.clientY);"
  , "    if (drag === 'tall') {"
  , "      var maxW = Math.max(200, Math.min(700, iw - 200));"
  , "      var w = Math.max(120, Math.min(maxW, cx - window.leksahLocalRect(r).left));"
  , "      r.style.setProperty('--tall-col', w + 'px');"
  , "    } else {"
  , "      var wd = document.querySelector('.wide1-divider');"
  , "      var bottom = wd ? window.leksahLocalRect(wd).bottom : (ih - 20);"
  , "      var h = Math.max(60, Math.min(ih - 120, bottom - cy));"
  , "      r.style.setProperty('--wide1-bar', h + 'px');"
  , "    }"
  , "    e.preventDefault();"
  , "  }, true);"
  , "  document.addEventListener('mouseup', function(){"
  , "    if (!drag) return;"
  , "    var r = root();"
  , "    if (r) { try {"
  , "      localStorage.setItem('leksahTallCol', r.style.getPropertyValue('--tall-col'));"
  , "      localStorage.setItem('leksahWide1Row', r.style.getPropertyValue('--wide1-bar'));"
  , "    } catch(_){} }"
  , "    if (r) r.classList.remove('leksah-resizing-tall', 'leksah-resizing-wide1');"
  , "    drag = null; document.body.style.cursor = '';"
  , "  }, true);"
  , "  (function restore(){"
  , "    var r = root(); if (!r) { setTimeout(restore, 200); return; }"
  , "    try {"
  , "      var tc = localStorage.getItem('leksahTallCol'); if (tc) r.style.setProperty('--tall-col', tc);"
  , "      var wr = localStorage.getItem('leksahWide1Row'); if (wr) r.style.setProperty('--wide1-bar', wr);"
  , "    } catch(_){}"
  , "  })();"
  , "})();"
  ]

revealCheckJs :: Text
revealCheckJs = T.unlines
  [ "window.leksahOccurrenceVisible = function(path, containerSel){"
  , "  try {"
  , "    var container = document.querySelector(containerSel);"
  , "    if (!container) return false;"
  , "    var cr = container.getBoundingClientRect();"
  , "    var els = container.querySelectorAll('[data-reveal-key=' + JSON.stringify(path) + ']');"
  , "    for (var i=0;i<els.length;i++){"
  , "      var el = els[i];"
  , "      if (el.offsetParent === null) continue;"
  , "      var r = el.getBoundingClientRect();"
  , "      if (r.width === 0 && r.height === 0) continue;"
  , "      if (r.bottom > cr.top && r.top < cr.bottom && r.right > cr.left && r.left < cr.right) return true;"
  , "    }"
  , "  } catch(e) {}"
  , "  return false;"
  , "};"
  ]

-- | Defines @window.leksahCollapseAutoHide()@: collapse any auto-hidden side
-- ("tall") or bottom ("wide1") pane NOW, even while the mouse is over it.  The
-- auto-hide reveal is pure CSS (@:has(:hover, :focus-within)@), so a selection
-- that activates a file/terminal — moving keyboard focus to the editor but
-- leaving the cursor parked over the tree it was clicked in — would otherwise
-- keep the pane open.  We add a @…-suppress@ class that overrides the hover
-- reveal back to the collapsed state, then drop it again once the pointer is no
-- longer over that pane's reveal triggers (so the very next fresh hover reopens
-- it as usual); a timeout is a safety net if the mouse never moves.
collapseAutoHideJs :: Text
collapseAutoHideJs = T.unlines
  -- Optional `only` ('tall' | 'wide1') collapses just that bar; omitted -> both.
  [ "window.leksahCollapseAutoHide = function(only){"
  , "  var root = document.querySelector('.leksah'); if (!root) return;"
  , "  var specs = ["
  , "    { auto:'tall-auto',  sup:'tall-suppress',  sel:'.tall-sensor, .area-tall' },"
  , "    { auto:'wide1-auto', sup:'wide1-suppress', sel:'.statusbar, .tab.area-wide1, .tab-buttons.area-wide1' }"
  , "  ];"
  , "  specs.forEach(function(s){"
  , "    if (only && s.auto.indexOf(only) !== 0) return;"
  , "    if (!root.classList.contains(s.auto)) return;"
  , "    root.classList.add(s.sup);"
  , "    var timer = null;"
  , "    function clear(){ root.classList.remove(s.sup);"
  , "      document.removeEventListener('mousemove', onMove, true);"
  , "      if (timer) clearTimeout(timer); }"
  , "    function overTrigger(x, y){ var el = document.elementFromPoint(x, y);"
  , "      return !!(el && el.closest && el.closest(s.sel)); }"
  , "    function onMove(e){ if (!overTrigger(e.clientX, e.clientY)) clear(); }"
  , "    document.addEventListener('mousemove', onMove, true);"
  , "    timer = setTimeout(clear, 1500);"
  , "  });"
  , "};"
  ]

-- | Esc, when keyboard focus is inside ANY side ('tall') or bottom ('wide1') bar
-- pane, returns focus to the top non-sidebar/bottombar pane in the flipper MRU —
-- i.e. the central (@wide0@) pane you were last working in.  That MRU-front wide0
-- pane is, by construction, the currently *shown* wide0 tab (activating a wide0
-- pane floats it to the MRU front and makes it the visible one), so we just find
-- the visible @.tab.area-wide0@ and focus its natural target: a CodeMirror
-- editor's @.cm-content@, a terminal's xterm textarea, or the tab body itself.
-- This works whether or not the bar is in auto-hide mode; when it IS auto-hide,
-- we additionally 'leksahCollapseAutoHide' that bar so a revealed list pane
-- (Workspace, Errors, Log, …) snaps shut on the same Esc — the collapse/re-reveal
-- behaviour then matches a selection-driven collapse exactly.  Moving focus into
-- wide0 also releases the bar's @:focus-within@, so we never strand focus in a
-- now-hidden pane.  A focused TERMINAL in the bar is exempt — Esc is a real key
-- there (vim, less, …) — as are INPUT/TEXTAREA/contentEditable fields (rename
-- boxes, the find input) and any Esc a more specific handler already consumed
-- (@defaultPrevented@).  Handled in JS (jsaddle's async dispatch makes a Haskell
-- @preventDefault@ unreliable, and the focus move must be synchronous).
escAutoHideJs :: Text
escAutoHideJs = T.unlines
  [ "(function(){"
  , "  function shown(el){ if(!el) return false; var cs=getComputedStyle(el);"
  , "    return cs.display!=='none' && cs.visibility!=='hidden' && el.offsetParent!==null; }"
  -- Focus the top non-sidebar/bottombar (wide0) pane: the visible central tab,
  -- which is this window's MRU-front wide0 pane.  Returns true iff focus moved.
  , "  function focusTopWide0(){"
  , "    var tabs = document.querySelectorAll('.tab.area-wide0');"
  , "    for (var i=0;i<tabs.length;i++){ var t=tabs[i]; if(!shown(t)) continue;"
  , "      var cm = t.querySelector('.cm-content')"
  , "            || t.querySelector('.monaco-editor textarea.inputarea');"
  , "      if (cm){ cm.focus(); return true; }"
  , "      var tx = t.querySelector('.xterm-helper-textarea');"
  , "      if (tx){ tx.focus(); return true; }"
  , "      if (!t.hasAttribute('tabindex')) t.setAttribute('tabindex','-1');"
  , "      t.focus(); return true; }"
  , "    return false;"
  , "  }"
  , "  document.addEventListener('keydown', function(e){"
  , "    if (e.key !== 'Escape' || e.defaultPrevented) return;"
  , "    if (e.metaKey || e.ctrlKey || e.altKey || e.shiftKey) return;"
  , "    var root = document.querySelector('.leksah'); if (!root) return;"
  , "    var a = document.activeElement; if (!a || !a.closest) return;"
  -- Terminals and text fields own Esc; leave it to them.
  , "    if (a.closest('.xterm')) return;"
  , "    if (a.tagName === 'INPUT' || a.tagName === 'TEXTAREA' || a.isContentEditable) return;"
  -- Only act when focus is inside a side (tall) or bottom (wide1) bar pane.
  , "    var inTall = !!a.closest('.area-tall'), inWide1 = !!a.closest('.area-wide1');"
  , "    if (!inTall && !inWide1) return;"
  -- Return focus to the top wide0 pane; if there is none, at least blur so the
  -- bar pane releases keyboard focus (and :focus-within, so an auto bar collapses).
  , "    try { if (!focusTopWide0() && a.blur) a.blur(); } catch(_) {}"
  -- If that bar is in auto-hide mode, snap it shut now (no-op otherwise).
  , "    if (inTall  && root.classList.contains('tall-auto'))  window.leksahCollapseAutoHide('tall');"
  , "    if (inWide1 && root.classList.contains('wide1-auto')) window.leksahCollapseAutoHide('wide1');"
  , "    e.preventDefault(); e.stopPropagation();"
  , "  }, false);"
  , "})();"
  ]

-- | Tags @.leksah@ with @tall-focus@ / @wide1-focus@ while keyboard focus is
-- inside the side / bottom bar.  The HIDE-mode reveal (Layout.hs) keys on
-- these plain classes rather than a root @:has(.area-…:focus-within)@:
-- WebKit's @:has@ result is not reliably re-evaluated when focus LEAVES the
-- subtree (auto-hide never shows it because its @:hover@ terms re-invalidate
-- on every mouse move), which left a focus-revealed hidden bar stuck open.
-- @focusout@ fires before the next element gains focus, so that side
-- re-checks on a 0-timeout once the new focus has settled.
barFocusJs :: Text
barFocusJs = T.unlines
  [ "(function(){"
  , "  function upd(){"
  , "    var root = document.querySelector('.leksah'); if (!root) return;"
  , "    var a = document.activeElement;"
  , "    root.classList.toggle('tall-focus',  !!(a && a.closest && a.closest('.area-tall')));"
  , "    root.classList.toggle('wide1-focus', !!(a && a.closest && a.closest('.area-wide1')));"
  , "  }"
  , "  document.addEventListener('focusin', upd, true);"
  , "  document.addEventListener('focusout', function(){ setTimeout(upd, 0); }, true);"
  , "  upd();"
  , "})();"
  ]

-- | The tab flipper's extras over 'overlayKeysJs' (installed alongside it,
-- see 'flipperKeysJs'): a click on the title remembers where it was, for
-- 'flipAtTitleJs', and arms the flipper's keys AT ONCE — the flipper opens a
-- Haskell round trip later, and a key pressed in between would otherwise
-- reach the focused terminal.  If it doesn't open after all, the arming lapses
-- by itself.  A click on an item disarms them at once, as Enter and Escape do.
-- Not in narrow mode, where the title tap opens the flipper full-width.
flipperTitleJs :: Text
flipperTitleJs = T.unlines
  [ "(function(){ if (window.__lkFlipTitleHooked) return;"
  , "  window.__lkFlipTitleHooked = true;"
  , "  document.addEventListener('mousedown', function(e){"
  , "    var t = e.target;"
  , "    if (!t.closest) return;"
  , "    if (t.closest('.flipper-content button')) {"
  , "      if (window.leksahFlipperKeys) window.leksahFlipperKeys(false); return; }"
  , "    if (!t.closest('.toolbar-active-pane')) return;"
  , "    if (document.documentElement.classList.contains('leksah-narrow')) return;"
  , "    window.__lkFlipClickX = e.clientX;"
  , "    if (window.leksahFlipperKeysSoon) window.leksahFlipperKeysSoon();"
  , "  }, true);"
  , "})()" ]

-- | The flipper's key handling: 'overlayKeysJs' armed by
-- @window.leksahFlipperKeys(open)@ (↑/↓ step, Enter picks as a click does,
-- Escape dismisses — with ⌘ held or not, so a flipper opened with ⌘\` takes
-- ⌘↓ / ⌘↑ / ⌘Enter), plus @window.leksahFlipperKeysSoon()@: arm now, and
-- disarm in a second unless the flipper confirms it opened.
flipperKeysJs :: Text
flipperKeysJs = T.unlines
  [ overlayKeysJs "__lkFlipOpen" "leksahFlipperKeys" "leksahFlipperKey" False
  , "(function(){"
  , "  var arm = window.leksahFlipperKeys, gen = 0;"
  , "  window.leksahFlipperKeys = function(open){ gen++; arm(open); };"
  , "  window.leksahFlipperKeysSoon = function(){"
  , "    var g = ++gen; arm(true);"
  , "    setTimeout(function(){ if (g === gen) arm(false); }, 1000);"
  , "  };"
  , "})();"
  , flipperTitleJs ]

-- | Place the title-opened flipper ('.flipper.at-title' in the flipper CSS):
-- its top just below the title, its left edge a little left of where the
-- click was, kept on screen with room for the list.  Measured VISUAL, written
-- LOCAL ('leksahLocal' — see 'zoomJs'), so it lands under the click at any
-- page zoom.  The click position is used once.
flipAtTitleJs :: Text
flipAtTitleJs = T.unlines
  [ "(function(){"
  , "  var t = document.querySelector('.toolbar-active-pane');"
  , "  var r = t ? t.getBoundingClientRect() : {left: 0, bottom: 30};"
  , "  var x = (window.__lkFlipClickX != null) ? window.__lkFlipClickX : r.left;"
  , "  window.__lkFlipClickX = null;"
  , "  var L = window.leksahLocal || function(v){ return v; };"
  , "  var left = Math.max(0, Math.min(x - 40, window.innerWidth - 420));"
  , "  var s = document.documentElement.style;"
  , "  s.setProperty('--flip-at-top', Math.round(L(r.bottom)) + 'px');"
  , "  s.setProperty('--flip-at-left', Math.round(L(left)) + 'px');"
  , "  s.setProperty('--flip-at-maxw', Math.round(L(window.innerWidth - left)) + 'px');"
  , "  s.setProperty('--flip-at-maxh', Math.round(L(window.innerHeight - r.bottom - 16)) + 'px');"
  , "})()" ]

-- | Defines @window.leksahFlipMirror(owner, labelsJson, index)@ and
-- @window.leksahFlipMirrorHide(owner)@: a read-only copy of another OS window's
-- open flipper, so the flipper shows on every window at once.  The active window
-- broadcasts these (via 'ideJSM_') on open / step / close; a window ignores the
-- call for its OWN flipper (@owner@ == its id — it shows the real reflex one).
-- Deliberately plain DOM over the existing @.flipper@ CSS, NOT reflex shared
-- state: a per-keystroke burst of cross-window @modifyIDE_@ fan-out drops and
-- reorders the trigger fires to background webviews (leaving the mirror stuck),
-- whereas ordered fire-and-forget @evaluateJavaScript@ always lands the final
-- hide.  The label list is rebuilt only when it changes (@__leksahKey@); a step
-- just moves the @selected@ class.
-- | Defines the per-window colour helper, tags this window with its own colour
-- (the @--leksah-window-color@ CSS var the flipper border reads), and the flipper
-- mirror.  The mirror shows this window's open flipper on every OTHER OS window;
-- each entry carries its owner window id so we can draw an owner-coloured window
-- icon, and thicken the border on the window that owns the highlighted item.  The
-- hue formula matches 'windowHue' so a window's colour is identical everywhere.
flipMirrorJs :: Text
flipMirrorJs = T.unlines
  [ "window.leksahWindowColor = function(id){ return 'hsl(' + ((id*67)%360) + ',85%,55%)'; };"
  , "document.documentElement.style.setProperty('--leksah-window-color', window.leksahWindowColor(window.leksahWindowId));"
  -- items: [[label, ownerWinId, iconSrc], ...]  (ownerWinId < 0 = shared / no
  -- owner; iconSrc "" = no type icon)
  , "window.leksahFlipMirror = function(owner, itemsJson, index){"
  , "  if (window.leksahWindowId === owner) return;"   -- our own flipper is the real one
  , "  var el = document.getElementById('leksah-flip-mirror');"
  , "  if (!el){"
  , "    el = document.createElement('div'); el.id = 'leksah-flip-mirror';"
  , "    el.className = 'flipper';"
  , "    el.innerHTML = '<div class=\"flipper-scroll\"><div class=\"flipper-content\"></div></div>';"
  , "    if (document.body) document.body.appendChild(el);"
  , "  }"
  , "  var c = el.querySelector('.flipper-content');"
  , "  if (el.__leksahKey !== itemsJson){"                 -- rebuild the list only when it changes
  , "    var items = JSON.parse(itemsJson);"
  , "    c.innerHTML = '';"
  , "    el.__leksahOwners = items.map(function(it){ return it[1]; });"
  , "    items.forEach(function(it){"
  , "      var d = document.createElement('div'); var b = document.createElement('button');"
  , "      var ic = document.createElement('span');"
  , "      ic.className = 'flip-win-icon' + (it[1] < 0 ? ' shared' : it[3] === 1 ? ' phone' : it[3] === 2 ? ' phone offline' : '');"
  , "      if (it[1] >= 0){ if (it[3] === 2) ic.style.borderColor = window.leksahWindowColor(it[1]);"
  , "                       else ic.style.backgroundColor = window.leksahWindowColor(it[1]); }"
  , "      b.appendChild(ic);"
  , "      if (it[2]){ var ti = document.createElement('img');"
  -- tree-window icons carry a meaningful alert colour → exempt from the swap.
  , "        ti.className = 'flip-type-icon' + (it[2].indexOf('tree-window') >= 0 ? ' term-alert-icon' : '');"
  , "        ti.src = it[2]; b.appendChild(ti); }"
  , "      b.appendChild(document.createTextNode(it[0]));"
  , "      d.appendChild(b); c.appendChild(d);"
  , "    });"
  , "    el.__leksahKey = itemsJson;"
  , "  }"
  , "  var btns = c.querySelectorAll('button');"
  , "  for (var i=0;i<btns.length;i++) btns[i].className = (i===index ? 'selected' : '');"
  -- thick border when the highlighted item lives in THIS window
  , "  var owners = el.__leksahOwners || [];"
  , "  c.classList.toggle('self-selected', owners[index] === window.leksahWindowId);"
  , "  el.style.display = '';"
  , "};"
  , "window.leksahFlipMirrorHide = function(owner){"
  , "  var el = document.getElementById('leksah-flip-mirror');"
  , "  if (el) el.style.display = 'none';"
  , "};"
  ]

-- | Defines @window.leksahFocusFind@: focus the find bar's text input.  Run on
-- the next animation frame so the input (just un-hidden by Edit ▸ Find) is laid
-- out — focusing a still-@display:none@ element is a silent no-op.
focusFindJs :: Text
focusFindJs = T.unlines
  [ "window.leksahFocusFind = function(){"
  , "  requestAnimationFrame(function(){"
  , "    var e = document.querySelector('.findbar input.find-text');"
  , "    if (e) { e.focus(); e.select(); }"
  , "  });"
  , "};"
  ]

-- | Defines @window.leksahFocusPane(selector)@: give a side/bottom list pane
-- keyboard focus when it is activated.  Deferred to the next animation frame (the
-- bar may have just been un-hidden).  The container is made programmatically
-- focusable (@tabindex=-1@) so it can hold focus; for a keyboard-navigable list
-- (@.leksah-nav@) it also marks a current row if none is set yet, so Up/Down have
-- a starting point (see @listNavJs@).
focusPaneJs :: Text
focusPaneJs = T.unlines
  [ "window.leksahFocusPane = function(sel){"
  , "  var tries = 0;"
  , "  function go(){"
  , "    var el = document.querySelector(sel);"
  , "    if (el) {"
  , "      if (!el.hasAttribute('tabindex')) el.setAttribute('tabindex', '-1');"
  , "      el.focus();"
  , "      if (el.classList.contains('leksah-nav') && !el.querySelector('.leksah-nav-item.leksah-nav-current')) {"
  , "        var first = el.querySelector('.leksah-nav-item');"
  , "        if (first) first.classList.add('leksah-nav-current');"
  , "      }"
  , "    }"
     -- The bar may still be expanding (pref change -> CSS); retry briefly until
     -- the element actually takes focus.
  , "    if ((!el || document.activeElement !== el) && tries++ < 12) setTimeout(go, 30);"
  , "  }"
  , "  requestAnimationFrame(go);"
  , "};"
  ]

-- | Keyboard list navigation for the focused side/bottom pane.  A document
-- keydown handler that acts only when focus is inside a list pane:
--
--   * @.leksah-nav@ panes (trees, Grep, Changes — all rendered in full): Up/Down
--     move a @.leksah-nav-current@ highlight through the rendered @.leksah-nav-item@
--     rows; Enter/Space click the current row (reusing its existing handler);
--     Left/Right expand/collapse a tree node (clicking its @.tree-expand@).
--   * @.leksah-vlist[data-pane]@ panes (the virtualized Errors/Log): Up/Down/Enter
--     call back into reflex via @leksahListMove@/@leksahListActivate@ (registered
--     in the reflex network), which moves the list's selection index + scrolls.
--
-- Modified chords (⌘/⌃/⌥) are left to the keymap; plain arrows elsewhere (editor,
-- terminal, find input) are untouched because focus isn't in a list pane.
listNavJs :: Text
listNavJs = T.unlines
  [ "(function(){"
  , "  function items(p){ return Array.prototype.slice.call(p.querySelectorAll('.leksah-nav-item')); }"
  , "  document.addEventListener('keydown', function(e){"
  -- ⌘/⌃ are always the keymap's; ⌥ is meaningful only as the "open into a split
  -- pane" modifier on Enter/Space (⌥⇧ for the other direction), so let those
  -- through but leave ⌥+other keys to the keymap.
  , "    if (e.metaKey || e.ctrlKey) return;"
  , "    if (e.altKey && e.key !== 'Enter' && e.key !== ' ') return;"
  , "    var a = document.activeElement;"
  -- An editable field inside a nav pane (e.g. the Terminals-tree rename box) owns
  -- its own keys: arrows must move the caret, Enter/Space type/commit — not drive
  -- tree navigation.  Bail out so the browser handles them natively.
  , "    if (a && (a.tagName === 'INPUT' || a.tagName === 'TEXTAREA' || a.isContentEditable)) return;"
  , "    var nav = a && a.closest && a.closest('.leksah-nav');"
  , "    if (nav) {"
  , "      var its = items(nav); if (!its.length) return;"
  , "      var cur = nav.querySelector('.leksah-nav-item.leksah-nav-current');"
  , "      var i = cur ? its.indexOf(cur) : -1;"
  , "      if (e.key === 'ArrowDown') i = Math.min(its.length - 1, i + 1);"
  , "      else if (e.key === 'ArrowUp') i = (i <= 0 ? 0 : i - 1);"
  , "      else if (e.key === 'Enter' || e.key === ' ') {"
  -- Forward the ⌥/⇧ modifier bits into the synthetic click/dblclick (via the
  -- MouseEvent init dict) so the workspace row's ⌥-open-into-split handler sees
  -- them — a bare cur.click() would carry none.
  , "        if (cur) { var mo = {bubbles:true, cancelable:true, view:window, altKey:e.altKey, shiftKey:e.shiftKey};"
  , "          cur.dispatchEvent(new MouseEvent('click', mo));"
  -- A workspace file row opens on double-click (single click just selects it),
  -- so Enter/Space on a file must synthesise a dblclick to open it in the editor.
  -- Agents nodes (the "Agents" row and its session children, nested in li.agents)
  -- likewise act on double-click, so Enter/Space there resumes/launches.
  , "          if (cur.closest('li.file, li.agents')) cur.dispatchEvent(new MouseEvent('dblclick', mo)); }"
  , "        e.preventDefault(); return; }"
  , "      else if (e.key === 'ArrowRight' || e.key === 'ArrowLeft') {"
  , "        if (cur) { var li = cur.closest('li');"
  , "          var ex = li && li.querySelector(':scope > .tree-expand');"
  , "          var open = li && li.querySelector(':scope > .tree-children');"
  , "          if (ex && ((e.key === 'ArrowRight' && !open) || (e.key === 'ArrowLeft' && open))) ex.click(); }"
  , "        e.preventDefault(); return; }"
  , "      else return;"
  , "      if (i < 0) i = 0;"
  , "      its.forEach(function(it){ it.classList.remove('leksah-nav-current'); });"
  , "      var sel = its[i]; sel.classList.add('leksah-nav-current'); sel.scrollIntoView({ block: 'nearest' });"
  , "      e.preventDefault(); return;"
  , "    }"
  , "    var vl = a && a.closest && a.closest('.leksah-vlist');"
  , "    if (vl && window.leksahListMove) {"
  , "      var pane = vl.getAttribute('data-pane');"
  , "      if (e.key === 'ArrowDown') { window.leksahListMove(pane, 'down'); e.preventDefault(); }"
  , "      else if (e.key === 'ArrowUp') { window.leksahListMove(pane, 'up'); e.preventDefault(); }"
  , "      else if (e.key === 'Enter') { window.leksahListActivate(pane); e.preventDefault(); }"
  , "    }"
  , "  }, false);"
  -- Clicking a row makes it the current row so Up/Down continue from there.
  , "  document.addEventListener('click', function(e){"
  , "    var it = e.target.closest && e.target.closest('.leksah-nav-item');"
  , "    if (!it) return; var p = it.closest('.leksah-nav'); if (!p) return;"
  , "    items(p).forEach(function(x){ x.classList.remove('leksah-nav-current'); });"
  , "    it.classList.add('leksah-nav-current');"
  , "  }, false);"
  , "})();"
  ]

-- | A document @focusin@ listener: whenever focus lands anywhere inside a tab
-- body (which carries its @show@-key as @data-tabkey@; see Tabs.hs), report that
-- key to reflex via @leksahListMove@'s sibling @leksahFocusTab@, which moves the
-- tab to the front of the MRU/flipper order.  Using @focusin@ (which bubbles)
-- catches focus arriving by any route — click, keyboard, or the programmatic
-- focus a terminal takes at start-up.
focusTabJs :: Text
focusTabJs = T.unlines
  [ "(function(){"
  , "  document.addEventListener('focusin', function(e){"
  , "    var t = e.target.closest && e.target.closest('.tab[data-tabkey]');"
  , "    if (t && window.leksahFocusTab) window.leksahFocusTab(t.getAttribute('data-tabkey'));"
  , "  }, true);"
  -- Focus a just-selected tab's BODY unless something inside it takes focus
  -- itself (Tabs.hs calls this on every tab select).  A panel with no input
  -- (Preferences, Review, …) otherwise leaves DOM focus in the OLD pane —
  -- which keeps re-crowning itself as the active pane (the focusin sensor
  -- above feeds activePane and the MRU), so the highlight and tab order
  -- never move, and keystrokes keep going to the old pane.  setTimeout so a
  -- widget's own focus grab (editors/terminals focus their inputs a beat
  -- after select) runs after and wins.
  , "  window.leksahFocusTabBody = function(el){ setTimeout(function(){"
  , "    if (el && el.isConnected && !el.classList.contains('tab-hidden')"
  , "        && !el.contains(document.activeElement))"
  , "      el.focus({preventScroll: true});"
  , "  }, 0); };"
  , "})();"
  ]

-- | Make a click inside an @iframe@-backed pane activate that pane.
--
-- Every pane-activation consumer keys off the @mousedown@ \/ bubbling
-- @focusin@ a click produces — the tab float ('focusTabJs'), @lwFocused@ (the
-- leaf listeners in "IDE.Web.Widget.LwView" and the CC widget), and the active
-- pane ring.  A click inside an iframe produces NEITHER in the hosting
-- document: the event belongs to the frame's own document, and focus moving
-- into a frame fires no @focusin@ on the frame element either.  So clicking a
-- browser pane (leksah-warp, webkitgtk, the in-browser demo) reached the page
-- but never moved the ring or the keyboard's owner off whatever pane had them
-- — the pane you were looking at was not the active one.  (The wkwebview
-- front end's NATIVE browser views don't need this: their delegate reports the
-- click and 'browserNativeReporterJs' replays the same synthetic focusin.)
--
-- What the parent DOES get is a window @blur@ with @document.activeElement@
-- now set to the frame element, so replay the focusin from there.  Guarded on
-- the active element actually having CHANGED, since switching away from the
-- browser entirely fires the identical blur.
iframePaneFocusJs :: Text
iframePaneFocusJs = T.unlines
  [ "(function(){"
  , "  var last = document.activeElement;"
  , "  document.addEventListener('focusin', function(e){ last = e.target; }, true);"
  , "  window.addEventListener('blur', function(){ setTimeout(function(){"
  , "    var ae = document.activeElement;"
  , "    if (!ae || ae === last || ae.tagName !== 'IFRAME' || !ae.closest) return;"
  , "    last = ae;"
  , "    if (!ae.closest('.terminal-cc-leaf[data-leaf], .tab[data-tabkey]')) return;"
  , "    try { ae.dispatchEvent(new FocusEvent('focusin', {bubbles: true})); } catch(e){}"
  , "  }, 0); });"
  , "})();"
  ]

#if defined(ghcjs_HOST_OS)
-- | The browser demo's ↗ button, opened synchronously.
--
-- @window.open@ needs a user activation.  Reflex hears a click one frame
-- later, and by the time the pane's handler ('IDE.Web.Widget.Browser.openExternal')
-- runs the activation may be spent — Safari in particular only honours an
-- open from the click's own event-loop turn, so the popup blocker would eat
-- it.  So the demo opens the page here, in the click's capture phase, and
-- @stopPropagation@ keeps the same click from reaching reflex — exactly one
-- window opens, not two.
--
-- Only the demo's OWN pages: the URL comes from the pane's (read-only)
-- address bar and must be site-relative, so the button can never be talked
-- into opening something the demo doesn't host.
demoOpenExternalJs :: Text
demoOpenExternalJs = T.unlines
  [ "(function(){"
  , "  document.addEventListener('click', function(e){"
  , "    var b = e.target && e.target.closest"
  , "            && e.target.closest('.browser .browser-btn');"
  , "    if (!b || !/new browser window/i.test(b.title || '')) return;"
  , "    var pane = b.closest('.browser');"
  , "    var i = pane && pane.querySelector('.browser-url');"
  , "    var u = i && i.value;"
  , "    if (!u || u.charAt(0) !== '/' || u.slice(0, 2) === '//') return;"
  , "    e.preventDefault(); e.stopPropagation();"
  , "    try { window.open(u, '_blank'); } catch (err) {}"
  , "  }, true);"
  , "})();"
  ]

-- | What the browser demo's ⌘D offers to split with, best first: the packed
-- demo tree ("IDE.Web.FS") minus the workspace file itself, sources ahead of
-- build files ahead of the rest.
demoSplitCandidates :: IO [FilePath]
demoSplitCandidates = do
    fs <- fsListFilesRecursive "/demo"
    return . sortOn rank $
      [ f | f <- fs, takeFileName f /= "demo.leksah-workspace" ]
  where
    rank f = (,) (case takeExtension f of
                    ".hs"      -> 0 :: Int
                    ".cabal"   -> 1
                    ".project" -> 2
                    _          -> 3) f
#endif

-- | A document listener that pokes reflex (@leksahTermActivity@) when the active
-- tmux pane may have just changed inside a terminal: a mouse-down in a @.terminal@
-- (clicking a split), or the tmux prefix ⌃B (a pane command may follow — polled
-- after a short delay so the chord has completed).  Reflex re-reads the pane tree
-- so the flipper's pane list / MRU stay current.
termActivityJs :: Text
termActivityJs = T.unlines
  [ "(function(){"
  , "  function poke(){ if (window.leksahTermActivity) window.leksahTermActivity(); }"
  -- The tmux pane id (data-pane) of the terminal pane that currently holds INPUT
  -- focus (document.activeElement), or "" when focus isn't in a terminal.  Used
  -- by the became-key handler to promote the focused pane after a window is
  -- brought forward — read from real DOM focus, so it never follows a background
  -- control-mode pane switch in another client.
  , "  window.leksahFocusedTermPane = function(){"
  , "    var ae = document.activeElement;"
  , "    var pn = ae && ae.closest && ae.closest('.terminal-cc-pane');"
  , "    return pn && pn.getAttribute('data-pane')"
  , "      ? (pn.getAttribute('data-session') || '') + '\\t' + pn.getAttribute('data-pane') : '';"
  , "  };"
  , "  document.addEventListener('mousedown', function(e){"
  , "    if (!(e.target.closest)) return;"
  , "    if (e.target.closest('.terminal')) setTimeout(poke, 60);"
  -- A click inside a specific CC pane is a leksah-owned pane-focus: publish its
  -- tmux pane id so reflex can float exactly that pane to the flipper MRU (no
  -- tmux poll, so it can't be moved by another client, and no stale-tree race).
  , "    var pn = e.target.closest('.terminal-cc-pane');"
  , "    if (pn && window.leksahPaneFocus){ var pid = pn.getAttribute('data-pane');"
  , "      if (pid) window.leksahPaneFocus((pn.getAttribute('data-session') || '') + '\\t' + pid); }"
  , "  }, true);"
  , "  document.addEventListener('keydown', function(e){"
  , "    if (e.ctrlKey && (e.key === 'b' || e.key === 'B') && e.target.closest"
  , "        && e.target.closest('.terminal')) setTimeout(poke, 250);"
  , "  }, true);"
  , "})();"
  ]

-- | Defines @window.LeksahTermLinks@, which makes file paths in xterm.js
-- terminal output into clickable links to the matching project file.
--
--   * @setProjectFiles(paths)@ — called from Haskell whenever the workspace file
--     set changes; indexes the absolute paths by basename so the link provider
--     can tell which path-like tokens are real project files.
--   * @attach(term, onOpen, onLookup)@ — registers an xterm link provider on a
--     terminal.  Without a modifier: matching project-file paths underline on
--     hover and clicking calls @onOpen(absPath, line, col)@.  While Ctrl/Cmd is
--     held: any identifier underlines and clicking calls @onLookup(token, x, y)@
--     (a metadata lookup, with the click position for a chooser popup).
-- | @window.LeksahTmux@: intercepts the tmux @C-b@ prefix inside each xterm
-- (attached via @LeksahTmux.attach(term)@ from the terminal widgets).  The state
-- machine and the swallow decision run entirely in JS — jsaddle dispatches
-- events to Haskell asynchronously, so a Haskell handler can neither reliably
-- @preventDefault@ nor return a value to xterm's synchronous
-- @attachCustomKeyEventHandler@.  When enabled (mirrored from the
-- @tmuxInterceptPrefix@ pref), @C-b@ arms; the next key is swallowed and its
-- token handed to @window.leksahTmuxKey@ (per-window callback): @w@ activates
-- the Terminals pane, everything else routes to 'dispatchTmuxPrefix'.
leksahTmuxJs :: Text
leksahTmuxJs = T.unlines
  [ "(function(){"
  , "  var S = window.LeksahTmux = window.LeksahTmux || {};"
  , "  S.enabled = false;"
  , "  function swallow(e){ e.preventDefault(); e.stopPropagation(); return false; }"
  , "  S.attach = function(term){"
  , "    if (!term || typeof term.attachCustomKeyEventHandler !== 'function') return;"
  , "    var armed = false;"
  , "    term.attachCustomKeyEventHandler(function(e){"
  , "      if (e.type !== 'keydown') return true;"
  , "      if (!S.enabled) { armed = false; return true; }"
  , "      var k = e.key;"
  , "      if (!armed) {"
  , "        if (e.ctrlKey && !e.altKey && !e.metaKey && (k === 'b' || k === 'B'))"
  , "          { armed = true; return swallow(e); }"
  , "        return true;"
  , "      }"
  , "      if (k === 'Control' || k === 'Shift' || k === 'Alt' || k === 'Meta') return swallow(e);"
  , "      armed = false;"
  , "      if (k === 'Escape') return swallow(e);"        -- C-b Esc: cancel the prefix
  , "      if (k.indexOf('Arrow') === 0) k = k.slice(5);" -- ArrowUp -> Up
  , "      var tok = (e.ctrlKey ? 'C-' : '') + (e.altKey ? 'M-' : '') + k;"
  , "      try { if (window.leksahTmuxKey) window.leksahTmuxKey(tok); } catch(_) {}"
  , "      return swallow(e);"
  , "    });"
  , "  };"
  , "})();"
  ]

-- | @window.LeksahMouseScale@: rescales xterm's SGR-pixel (DECSET 1016) mouse
-- reports into the pane's tmux pixel geometry (applied in the CC widget's
-- onData path, before the bytes are send-keys'd into the pane).
--
-- tmux describes a pane's size to the program inside it (TIOCGWINSZ, CSI 14t)
-- in pixels of @#{window_cell_width}x#{window_cell_height}@ per cell — and
-- with only control-mode clients attached those are tmux's built-in defaults
-- (16x32), a CC client having no tty to measure.  xterm.js generates 1016
-- reports in ITS pixels: CSS px, cells of roughly half that.  A program that
-- compares the two — farsee sizes its kitty image placement from TIOCGWINSZ
-- and hit-tests clicks against it — sees every click land at about half the
-- X/Y it should.  For a real terminal client tmux re-encodes mouse input into
-- pane pixels itself; a CC pane's input bypasses tmux, so the translation has
-- to happen here.
--
-- @setCellPx@ stores the pane's tmux cell-pixel size on the registered xterm
-- (from the @cpx:@-tagged display-message reply in the CC widget); @rescale@
-- maps each report's x;y from xterm CSS px to pane px around the CSS pixel's
-- centre, clamped to the pane box.  Reports pass through untouched until
-- setCellPx has arrived, and whenever the terminal is not in SGR_PIXELS
-- encoding (cell coordinates mean the same thing in both worlds).
-- | The terminal key bar (window.LeksahKeyBar): on a touch screen in narrow
-- mode (the Leksah phone apps), while a terminal is on screen, a row of keys
-- a phone keyboard lacks sits at the bottom: show/hide the keyboard, Esc,
-- Tab, a sticky Ctrl (applies to the next key, from the bar or the
-- keyboard), arrows that repeat while held, and Enter.  The layout follows
-- the phone terminal apps people know (Termux's extra keys, Blink's smart
-- keys, Termius's keyboard toolbar).
--
-- Plain JS on purpose: iOS raises the keyboard only for a focus() made
-- inside a real tap, which a jsaddle round trip is not.  The keys feed the
-- terminal with xterm's @input@, so they take the same onData path as typing
-- ('terminalMouseScaleJs' registers each terminal and applies the sticky
-- Ctrl).  The page is kept above the bar, and above the keyboard
-- (visualViewport).
terminalKeyBarJs :: Text
terminalKeyBarJs = T.unlines
  [ "window.LeksahKeyBar = (function(){"
  , "  if (window.LeksahKeyBar) return window.LeksahKeyBar;"
  , "  var root = document.documentElement;"
  , "  var touch = /\\bLeksahRemote\\//.test(navigator.userAgent)"
  , "    || (window.matchMedia && window.matchMedia('(pointer: coarse)').matches);"
  , "  var terms = [], last = null, ctrl = false, sending = false, bar = null, barCss = null, ctrlKey = null, kbKey = null;"
  , "  var BAR_H = 44;"
  , "  function visible(t){"
  , "    var el = t && t.element;"
  , "    if (!el || !el.isConnected) return false;"
  , "    var r = el.getBoundingClientRect();"
  , "    return r.width > 0 && r.height > 0 && r.bottom > 0 && r.top < window.innerHeight;"
  , "  }"
  , "  function target(){"
  , "    if (last && visible(last)) return last;"
  , "    for (var i = 0; i < terms.length; i++) if (visible(terms[i])) return terms[i];"
  , "    return null;"
  , "  }"
  , "  function register(term){"
  , "    if (terms.indexOf(term) >= 0) return;"
  , "    terms.push(term);"
  , "    if (touch) soon();"
  , "    var ta = term.textarea;"
  , "    if (ta) ta.addEventListener('focus', function(){ last = term; update(); });"
  , "    if (term.element) term.element.addEventListener('pointerdown', function(){ last = term; }, true);"
  , "    // A tap on the terminal brings up the keyboard, as in Termius and Blink"
  , "    // (a drag scrolls instead).  On touchend: iOS shows the keyboard only for"
  , "    // a focus() made inside the tap itself."
  , "    if (touch && term.element) {"
  , "      var x0 = 0, y0 = 0, moved = false;"
  , "      term.element.addEventListener('touchstart', function(e){"
  , "        var t = e.touches[0]; x0 = t.clientX; y0 = t.clientY; moved = e.touches.length > 1;"
  , "      }, { passive: true });"
  , "      term.element.addEventListener('touchmove', function(e){"
  , "        var t = e.touches[0];"
  , "        if (Math.abs(t.clientX - x0) > 10 || Math.abs(t.clientY - y0) > 10) moved = true;"
  , "      }, { passive: true });"
  , "      term.element.addEventListener('touchend', function(e){"
  , "        last = term;"
  -- A tap on a file name (or URL) follows the link instead: no keyboard,
  -- and preventDefault keeps the tap's mouse events (and focus) from xterm.
  , "        if (!moved && window.LeksahTermLinks && window.LeksahTermLinks.tap"
  , "            && window.LeksahTermLinks.tap(term, x0, y0)){ e.preventDefault(); return; }"
  , "        if (!moved && !keyboardUp()) showKeyboard(term);"
  , "        setTimeout(update, 300);"
  , "      });"
  , "    }"
  , "  }"
  , "  var ctrlMap = { '@':0, ' ':0, '[':27, '\\\\':28, ']':29, '^':30, '_':31, '?':127 };"
  , "  function filter(term, d){"
  , "    if (sending || !ctrl || d.length !== 1) return d;"
  , "    var c = d.charCodeAt(0), out = null;"
  , "    if (c >= 97 && c <= 122) out = c - 96;"
  , "    else if (c >= 65 && c <= 90) out = c - 64;"
  , "    else if (d in ctrlMap) out = ctrlMap[d];"
  , "    setCtrl(false);"
  , "    return out === null ? d : String.fromCharCode(out);"
  , "  }"
  , "  function setCtrl(on){"
  , "    ctrl = on;"
  , "    if (ctrlKey) ctrlKey.classList.toggle('on', on);"
  , "  }"
  , "  function send(d){"
  , "    var t = target(); if (!t) return;"
  , "    sending = true;"
  , "    try { t.input(d, true); } finally { sending = false; }"
  , "  }"
  , "  function arrow(k){"
  , "    var t = target();"
  , "    var app = t && t.modes && t.modes.applicationCursorKeysMode;"
  , "    var code = { up:'A', down:'B', right:'C', left:'D' }[k];"
  , "    if (ctrl) { setCtrl(false); return '\\x1b[1;5' + code; }"
  , "    return (app ? '\\x1bO' : '\\x1b[') + code;"
  , "  }"
  , "  // Is the on-screen keyboard up?  Not \"is the terminal focused\": iOS lets"
  , "  // a page focus the terminal without showing the keyboard (leksah focuses"
  , "  // the active pane itself), so measure the keyboard instead: it takes the"
  , "  // bottom of the visual viewport (iOS), or shrinks the whole page (Android,"
  , "  // adjustResize).  fullH is the tallest seen at this width."
  , "  var fullH = 0, fullW = 0;"
  , "  function keyboardUp(){"
  , "    var vv = window.visualViewport;"
  , "    var h = vv ? vv.height : window.innerHeight;"
  , "    if (window.innerWidth !== fullW) { fullW = window.innerWidth; fullH = 0; }"
  , "    fullH = Math.max(fullH, h, window.innerHeight);"
  , "    return fullH - h > 120;"
  , "  }"
  , "  // Show the keyboard for terminal t.  Must run inside a tap.  A terminal"
  , "  // already focused (without a keyboard) has to lose the focus first: a"
  , "  // focus() on the focused element shows nothing."
  , "  function showKeyboard(t){"
  , "    if (t.textarea && document.activeElement === t.textarea) t.textarea.blur();"
  , "    t.focus();"
  , "  }"
  , "  // A bar key.  On a touch screen it works on touch events, with"
  , "  // preventDefault on touchstart: that keeps the terminal's focus, and so"
  , "  // the keyboard, where it is (on iOS a pointerdown preventDefault does not;"
  , "  // the textarea lost focus the moment a finger landed on the bar)."
  , "  // opts.repeat: repeats while held.  opts.tap(wasUp): acts when the tap"
  , "  // ends, told whether the keyboard was up when it began; iOS shows the"
  , "  // keyboard only for a focus() made inside the tap itself."
  , "  function key(label, title, act, opts){"
  , "    opts = opts || {};"
  , "    var b = document.createElement('button');"
  , "    b.type = 'button'; b.textContent = label; b.title = title;"
  , "    b.setAttribute('aria-label', title);"
  , "    b.tabIndex = -1;"
  , "    var timer = null, rep = null, wasUp = false;"
  , "    function stop(){ clearTimeout(timer); clearInterval(rep); timer = rep = null; b.classList.remove('down'); }"
  , "    function start(){"
  , "      wasUp = keyboardUp();"
  , "      b.classList.add('down');"
  , "      if (opts.tap) return;"
  , "      act();"
  , "      if (opts.repeat) timer = setTimeout(function(){ rep = setInterval(act, 70); }, 400);"
  , "    }"
  , "    function end(){"
  , "      var tapped = b.classList.contains('down');"
  , "      stop();"
  , "      if (opts.tap && tapped) opts.tap(wasUp);"
  , "    }"
  , "    if ('ontouchstart' in window) {"
  , "      b.addEventListener('touchstart', function(e){ e.preventDefault(); start(); }, { passive: false });"
  , "      b.addEventListener('touchend', function(e){ e.preventDefault(); end(); }, { passive: false });"
  , "      b.addEventListener('touchcancel', stop);"
  , "    } else {"
  , "      b.addEventListener('mousedown', function(e){ e.preventDefault(); start(); });"
  , "      b.addEventListener('mouseup', end);"
  , "      b.addEventListener('mouseleave', stop);"
  , "    }"
  , "    return b;"
  , "  }"
  , "  function build(){"
  , "    var st = document.createElement('style');"
  , "    st.textContent ="
  , "      'html.leksah-keybar{height:var(--leksah-vvh,100%) !important}' +"
  , "      'html.leksah-keybar .leksah{height:calc(100% - ' + BAR_H + 'px) !important}' +"
  , "      '#leksah-keybar{position:fixed;left:0;right:0;height:' + BAR_H + 'px;z-index:900;display:none;' +"
  , "        // Centred, with room at both ends: an iPhone's rounded corners make"
  , "        // keys at the very edges hard to press."
  , "        'box-sizing:border-box;justify-content:center;gap:3px;' +"
  , "        'padding:4px max(28px, env(safe-area-inset-right,0px)) calc(4px + env(safe-area-inset-bottom,0px)) max(28px, env(safe-area-inset-left,0px));' +"
  , "        'background:var(--leksah-surface,#222);border-top:1px solid var(--leksah-border-control,#444);' +"
  , "        'overflow-x:auto;-webkit-user-select:none;user-select:none;touch-action:manipulation}' +"
  , "      'html.leksah-keybar #leksah-keybar{display:flex}' +"
  , "      '#leksah-keybar button{flex:0 1 38px;min-width:28px;height:100%;padding:0;border-radius:6px;' +"
  , "        'border:1px solid var(--leksah-border-control,#555);background:var(--leksah-bg-sunken,#333);' +"
  , "        'color:var(--leksah-fg,#ddd);font:15px -apple-system,system-ui,sans-serif;touch-action:manipulation}' +"
  , "      '#leksah-keybar button.down,#leksah-keybar button.on{background:var(--leksah-accent,#3a6ea5);color:#fff}' +"
  , "      '#leksah-keybar .gap{flex:0 0 6px}';"
  , "    st.id = 'leksah-keybar-css'; barCss = st;"
  , "    document.head.appendChild(st);"
  , "    bar = document.createElement('div');"
  , "    bar.id = 'leksah-keybar';"
  , "    kbKey = key('⌨︎', 'Show or hide the keyboard', null, { tap: function(wasUp){"
  , "      var t = target(); if (!t) return;"
  , "      if (wasUp) { if (document.activeElement) document.activeElement.blur(); }"
  , "      else showKeyboard(t);"
  , "      setTimeout(update, 300);"
  , "    } });"
  , "    ctrlKey = key('Ctrl', 'Control: applies to the next key', function(){ setCtrl(!ctrl); });"
  , "    var gap = function(){ var s = document.createElement('span'); s.className = 'gap'; return s; };"
  , "    [ kbKey,"
  , "      key('Esc', 'Escape', function(){ setCtrl(false); send('\\x1b'); }),"
  , "      key('Tab', 'Tab', function(){ setCtrl(false); send('\\t'); }),"
  , "      ctrlKey,"
  , "      gap(),"
  , "      key('←', 'Left',  function(){ send(arrow('left')); },  { repeat: true }),"
  , "      key('↑', 'Up',    function(){ send(arrow('up')); },    { repeat: true }),"
  , "      key('↓', 'Down',  function(){ send(arrow('down')); },  { repeat: true }),"
  , "      key('→', 'Right', function(){ send(arrow('right')); }, { repeat: true }),"
  , "      gap(),"
  , "      key('⏎', 'Enter', function(){ setCtrl(false); send('\\r'); })"
  , "    ].forEach(function(b){ bar.appendChild(b); });"
  , "    document.body.appendChild(bar);"
  , "  }"
  , "  // Shown in narrow mode on a touch screen while a terminal is on screen;"
  , "  // the page then ends above the bar, and above the on-screen keyboard."
  , "  function update(){"
  , "    if (!touch) return;"
  , "    if (!bar) { if (!document.body) return; build(); }"
  , "    // The page's own build replaces the body's children, and each new"
  , "    // connection rewrites <head> (this script, run once per page, outlives"
  , "    // a reconnect): put the bar and its stylesheet back."
  , "    if (!bar.isConnected && document.body) document.body.appendChild(bar);"
  , "    if (!barCss.isConnected && document.head) document.head.appendChild(barCss);"
  , "    var on = root.classList.contains('leksah-narrow') && !!target();"
  , "    root.classList.toggle('leksah-keybar', on);"
  , "    var vv = window.visualViewport;"
  , "    var h = vv ? vv.height : window.innerHeight;"
  , "    var top = vv ? vv.offsetTop : 0;"
  , "    root.style.setProperty('--leksah-vvh', Math.round(h) + 'px');"
  , "    bar.style.top = Math.round(top + h - BAR_H) + 'px';"
  , "    if (kbKey) kbKey.classList.toggle('on', keyboardUp());"
  , "  }"
  -- Kept up to date by what changes it, not by a 700ms poll (a phone's
  -- battery): the visual viewport (the keyboard, a rotation), focus, a tap
  -- (switching tab or pane), a class change anywhere (narrow mode, the active
  -- tab or pane, whether the phone or the Mac switched it), and the body's
  -- children (a rebuild drops the bar).  Those come in bursts, so they are
  -- folded into one update per 50ms.  ('update' changes no class unless its
  -- answer changed — classList.toggle to the same state is no mutation — so
  -- it doesn't wake itself.)  A slow tick stays as a safety net, and stops
  -- while the page is hidden.
  , "  var soonT = null;"
  , "  function soon(){"
  , "    if (soonT) return;"
  , "    soonT = setTimeout(function(){ soonT = null; update(); }, 50);"
  , "  }"
  , "  if (touch) {"
  , "    if (window.visualViewport) {"
  , "      window.visualViewport.addEventListener('resize', update);"
  , "      window.visualViewport.addEventListener('scroll', update);"
  , "    }"
  , "    window.addEventListener('resize', soon);"
  , "    document.addEventListener('focusout', function(){ setTimeout(update, 100); });"
  , "    document.addEventListener('focusin', soon, true);"
  , "    document.addEventListener('touchend', function(){ soon(); setTimeout(update, 350); }, true);"
  , "    try {"
  , "      var mo = new MutationObserver(soon);"
  , "      mo.observe(root, { subtree: true, attributes: true, attributeFilter: ['class'] });"
  , "      if (document.body) mo.observe(document.body, { childList: true });"
  , "      else document.addEventListener('DOMContentLoaded', function(){"
  , "        mo.observe(document.body, { childList: true }); });"
  , "    } catch(e){}"
  , "    setInterval(function(){ if (!document.hidden) update(); }, 5000);"
  , "  }"
  , "  // For diagnosis (leksah-cmd js eval 'JSON.stringify(LeksahKeyBar.state())')."
  , "  function state(){"
  , "    return { touch: touch, terms: terms.length, visible: terms.filter(visible).length,"
  , "             target: !!target(), narrow: root.classList.contains('leksah-narrow'),"
  , "             shown: root.classList.contains('leksah-keybar'), built: !!bar,"
  , "             keyboard: keyboardUp() };"
  , "  }"
  , "  return { register: register, filter: filter, update: update, state: state };"
  , "})();"
  ]

-- | window.LeksahTreeZoom: pinch to zoom the Workspace and tmux trees (two
-- fingers on a touch screen, a trackpad pinch, or a ctrl-wheel), each tree by
-- its own factor, kept per device in localStorage.  A touch-only display
-- starts them at 120%, for rows big enough to tap.
-- The CSS that applies the factors is in "IDE.Web.Layout".
treeZoomJs :: Text
treeZoomJs = T.unlines
  [ "(function(){"
  , "  if (window.LeksahTreeZoom) return;"
  , "  // The trees that zoom, by the class of their .leksah-nav root.  Each has"
  , "  // its own zoom, kept per device (localStorage), and applied by CSS"
  , "  // (Layout.hs) as --leksah-tree-zoom-NAME on the root's children."
  , "  var TREES = ['workspace', 'terminals'];"
  , "  var MIN = 0.6, MAX = 2.5;"
  , "  // A touch-only display (a phone, a tablet without a trackpad) starts a"
  , "  // little larger: rows sized for a mouse are hard to tap.  WKWebView on an"
  , "  // iPhone does not always say \"(any-hover: none)\", so the phone app's"
  , "  // user-agent tag (LeksahRemote/) on a touch screen counts too."
  , "  function mq(q){ return !!(window.matchMedia && window.matchMedia(q).matches); }"
  , "  var touchOnly = mq('(any-hover: none)') || mq('(hover: none) and (pointer: coarse)') ||"
  , "    (/LeksahRemote\\//.test(navigator.userAgent) && navigator.maxTouchPoints > 0);"
  , "  var DEFAULT = touchOnly ? 1.2 : 1;"
  , "  var root = document.documentElement;"
  , "  var cur = {};"
  , "  function clamp(z){ return Math.min(MAX, Math.max(MIN, z)); }"
  , "  function storeKey(name){ return 'leksahTreeZoom.' + name; }"
  , "  function stored(name){"
  , "    var v = NaN;"
  , "    try { v = parseFloat(localStorage.getItem(storeKey(name))); } catch (e) {}"
  , "    return (isFinite(v) && v > 0) ? clamp(v) : DEFAULT;"
  , "  }"
  , "  function save(name){"
  , "    try {"
  , "      if (Math.abs(cur[name] - DEFAULT) < 0.005) localStorage.removeItem(storeKey(name));"
  , "      else localStorage.setItem(storeKey(name), String(cur[name]));"
  , "    } catch (e) {}"
  , "  }"
  , "  function apply(name){"
  , "    root.style.setProperty('--leksah-tree-zoom-' + name, String(Math.round(cur[name] * 1000) / 1000));"
  , "  }"
  , "  TREES.forEach(function(name){ cur[name] = stored(name); apply(name); });"
  , ""
  , "  function treeOf(el){"
  , "    var nav = el && el.closest ? el.closest('.leksah-nav') : null;"
  , "    if (!nav) return null;"
  , "    for (var i = 0; i < TREES.length; i++)"
  , "      if (nav.classList.contains(TREES[i])) return { name: TREES[i], el: nav };"
  , "    return null;"
  , "  }"
  , "  // Zoom one tree, keeping the row at clientY where it is.  clientY and the"
  , "  // tree's rectangle are in visual pixels, its scrollTop in pixels before"
  , "  // the window's own zoom (--leksah-zoom on <html>), hence the division."
  , "  function zoomTo(tree, z, clientY){"
  , "    z = clamp(z);"
  , "    var old = cur[tree.name];"
  , "    if (Math.abs(z - old) < 0.001) return;"
  , "    var page = parseFloat(getComputedStyle(root).getPropertyValue('--leksah-zoom')) || 1;"
  , "    var r = tree.el.getBoundingClientRect();"
  , "    var y = Math.max(0, clientY - r.top) / page, top = tree.el.scrollTop;"
  , "    cur[tree.name] = z;"
  , "    apply(tree.name);"
  , "    tree.el.scrollTop = (top + y) * (z / old) - y;"
  , "  }"
  , ""
  , "  // Two fingers on a touch screen."
  , "  var pinch = null;"
  , "  function span(t){"
  , "    var dx = t[0].clientX - t[1].clientX, dy = t[0].clientY - t[1].clientY;"
  , "    return Math.sqrt(dx * dx + dy * dy);"
  , "  }"
  , "  function midY(t){ return (t[0].clientY + t[1].clientY) / 2; }"
  , "  document.addEventListener('touchstart', function(e){"
  , "    if (e.touches.length !== 2) return;"
  , "    var tree = treeOf(e.touches[0].target) || treeOf(e.touches[1].target);"
  , "    if (!tree) return;"
  , "    var d = span(e.touches);"
  , "    if (d < 10) return;"
  , "    pinch = { tree: tree, d0: d, z0: cur[tree.name] };"
  , "    e.preventDefault();"
  , "  }, { capture: true, passive: false });"
  , "  document.addEventListener('touchmove', function(e){"
  , "    if (!pinch || e.touches.length < 2) return;"
  , "    e.preventDefault();"
  , "    zoomTo(pinch.tree, pinch.z0 * span(e.touches) / pinch.d0, midY(e.touches));"
  , "  }, { capture: true, passive: false });"
  , "  function touchDone(e){"
  , "    if (!pinch || e.touches.length >= 2) return;"
  , "    save(pinch.tree.name);"
  , "    pinch = null;"
  , "  }"
  , "  document.addEventListener('touchend', touchDone, true);"
  , "  document.addEventListener('touchcancel', touchDone, true);"
  , ""
  , "  // A trackpad pinch: WebKit's gesture events (Safari, the Mac app), or a"
  , "  // ctrl-wheel (what Chrome makes of a pinch).  iOS sends gesture events"
  , "  // alongside the touches; those are ignored while a touch pinch is on."
  , "  var gesture = null;"
  , "  document.addEventListener('gesturestart', function(e){"
  , "    if (pinch) return;"
  , "    var tree = treeOf(e.target);"
  , "    if (!tree) return;"
  , "    gesture = { tree: tree, z0: cur[tree.name] };"
  , "    e.preventDefault();"
  , "  }, true);"
  , "  document.addEventListener('gesturechange', function(e){"
  , "    if (!gesture || pinch) return;"
  , "    e.preventDefault();"
  , "    zoomTo(gesture.tree, gesture.z0 * e.scale, e.clientY);"
  , "  }, true);"
  , "  document.addEventListener('gestureend', function(e){"
  , "    if (!gesture) return;"
  , "    e.preventDefault();"
  , "    save(gesture.tree.name);"
  , "    gesture = null;"
  , "  }, true);"
  , "  var wheelSave = null;"
  , "  document.addEventListener('wheel', function(e){"
  , "    if (!e.ctrlKey || gesture || pinch) return;"
  , "    var tree = treeOf(e.target);"
  , "    if (!tree) return;"
  , "    e.preventDefault();"
  , "    zoomTo(tree, cur[tree.name] * Math.exp(-e.deltaY / 100), e.clientY);"
  , "    clearTimeout(wheelSave);"
  , "    wheelSave = setTimeout(function(){ save(tree.name); }, 300);"
  , "  }, { capture: true, passive: false });"
  , ""
  , "  window.LeksahTreeZoom = {"
  , "    get: function(name){ return cur[name]; },"
  , "    set: function(name, z){"
  , "      if (!(name in cur)) return;"
  , "      cur[name] = clamp(z); apply(name); save(name);"
  , "    },"
  , "    reset: function(name){"
  , "      (name ? [name] : TREES).forEach(function(n){ cur[n] = DEFAULT; apply(n); save(n); });"
  , "    },"
  , "    touchOnly: touchOnly"
  , "  };"
  , "})();"
  ]

terminalMouseScaleJs :: Text
terminalMouseScaleJs = T.unlines
  [ "window.LeksahMouseScale = (function(){"
  , "  function setCellPx(id, w, h){"
  , "    var t = window.LeksahTerm && window.LeksahTerm.byId[id];"
  , "    if (t && w > 0 && h > 0) t._leksahCellPx = { w: w, h: h };"
  , "  }"
  , "  function rescale(term, data){"
  , "    var px = term._leksahCellPx;"
  , "    if (!px) return data;"
  , "    var ms = term._core && term._core.mouseStateService;"
  , "    if (!ms || ms.activeEncoding !== 'SGR_PIXELS') return data;"
  , "    var dims = term.dimensions;"
  , "    var cell = dims && dims.css && dims.css.cell;"
  , "    if (!cell || !(cell.width > 0) || !(cell.height > 0)) return data;"
  , "    var fx = px.w / cell.width, fy = px.h / cell.height;"
  , "    var mx = term.cols * px.w, my = term.rows * px.h;"
  , "    return data.replace(/\\x1b\\[<(\\d+);(\\d+);(\\d+)([Mm])/g,"
  , "      function(m, b, x, y, fin){"
  , "        var sx = Math.min(mx, Math.max(1, Math.floor((x - 0.5) * fx) + 1));"
  , "        var sy = Math.min(my, Math.max(1, Math.floor((y - 0.5) * fy) + 1));"
  , "        return '\\x1b[<' + b + ';' + sx + ';' + sy + fin;"
  , "      });"
  , "  }"
  -- onData(term, cb): term.onData, but SGR wheel reports (buttons 64-127:
  -- wheel up/down/left/right plus modifier bits) are held until the next
  -- animation frame and handed on as ONE chunk.  A trackpad flick fires
  -- ~120 wheel events a second; one send-keys per report is one pty write
  -- per report for the program (Claude Code's fullscreen UI redraws the
  -- whole screen per read).  iTerm2 likewise writes each event's reports in
  -- a single write (PTYSession writeMouseReport, it_repeated:steps).  Any
  -- other input flushes the held reports first, so ordering is preserved.
  , "  var wheelRe = /^(?:\\x1b\\[<(\\d+);\\d+;\\d+M)+$/;"
  , "  function isWheel(d){"
  , "    if (!wheelRe.test(d)) return false;"
  , "    var re = /\\x1b\\[<(\\d+);/g, m;"
  , "    while ((m = re.exec(d))) { var b = +m[1]; if (b < 64 || b > 127) return false; }"
  , "    return true;"
  , "  }"
  -- Wheel → mouse reports, handled here instead of by xterm.js so the scroll
  -- distance and rate can be shaped like iTerm2's.  iTerm2 (fastTrackpad +
  -- proportionalScrollWheelReporting, its defaults) reports
  -- ceil(accumulated NSEvent.deltaY / lineHeight) per event, where deltaY is
  -- AppKit's accelerated, quantised "line" delta: slow movement yields single
  -- lines, a flick yields many — up to 32 reports per event, written in one go.
  -- A web view only gets the PIXEL delta (scrollingDeltaY), so approximate:
  -- accumulate lines = (|px| / __leksahWheelPx) ^ __leksahWheelAccel per event
  -- (fractions carry over; reset on direction change, like iTerm2's
  -- takeWholePortionWithDelta), emit the whole part, cap 32 per event.
  -- Defaults px = one cell height, accel = 1: exactly xterm.js's distance.
  -- Only while the program asked for mouse reports in SGR encoding (what
  -- TUIs use); otherwise xterm handles the wheel (scrollback, legacy
  -- encodings).  Capture phase on the pane element, so xterm's own wheel
  -- listener never sees a handled event.
  , "  function wheelReport(term, e){"
  , "    if (!term.modes || term.modes.mouseTrackingMode === 'none') return null;"
  , "    var ms = term._core && term._core.mouseStateService;"
  , "    var enc = ms && ms.activeEncoding;"
  , "    if (enc !== 'SGR' && enc !== 'SGR_PIXELS') return null;"
  , "    if (Math.abs(e.deltaX) > Math.abs(e.deltaY) || e.deltaY === 0) return null;"
  , "    var screen = term.element && term.element.querySelector('.xterm-screen');"
  , "    var cell = term.dimensions && term.dimensions.css && term.dimensions.css.cell;"
  , "    if (!screen || !cell || !(cell.width > 0) || !(cell.height > 0)) return null;"
  , "    var r = screen.getBoundingClientRect();"
  , "    var px = Math.max(0, e.clientX - r.left), py = Math.max(0, e.clientY - r.top);"
  , "    var x, y;"
  , "    if (enc === 'SGR_PIXELS') { x = Math.floor(px) + 1; y = Math.floor(py) + 1; }"
  , "    else { x = Math.min(term.cols, Math.floor(px / cell.width) + 1);"
  , "           y = Math.min(term.rows, Math.floor(py / cell.height) + 1); }"
  , "    var b = (e.deltaY < 0 ? 64 : 65) + (e.shiftKey ? 4 : 0) + (e.altKey ? 8 : 0) + (e.ctrlKey ? 16 : 0);"
  , "    return { rep: '\\x1b[<' + b + ';' + x + ';' + y + 'M', cellH: cell.height };"
  , "  }"
  , "  function wheelLines(e, cellH){"
  , "    var unit = e.deltaMode === 1 ? 1 : e.deltaMode === 2 ? 1 / 40 : (window.__leksahWheelPx || cellH);"
  , "    var accel = window.__leksahWheelAccel || 1;"
  , "    return Math.pow(Math.abs(e.deltaY) / unit, accel);"
  , "  }"
  -- cb('n:data'): n counts up from 0 per terminal, so leksah (whose async
  -- callbacks may run out of order) can send them on in order.  SGR-pixel
  -- mouse reports are rescaled here, before they go.
  --
  -- With a url (a phone's or browser's page: "IDE.Web.InputSink") the
  -- input is POSTed there instead — it carries the key, where a callback
  -- makes leksah ask the page for it, a round trip per key.  A POST that
  -- fails goes by the callback, with the same number (leksah drops
  -- whichever arrives second).
  , "  function onData(term, cb0, url){"
  , "    var seq = 0;"
  , "    function post(s){"
  , "      if (!url || !window.fetch) { cb0(s); return; }"
  , "      fetch(url, { method: 'POST', body: s, credentials: 'same-origin', cache: 'no-store' })"
  , "        .then(function(r){ if (!r.ok) cb0(s); }, function(){ cb0(s); });"
  , "    }"
  , "    function cb(d){ if (d.indexOf('\\x1b[<') >= 0) d = rescale(term, d); post((seq++) + ':' + d); }"
  , "    var held = '', armed = false;"
  , "    function flush(){ armed = false; if (held) { var h = held; held = ''; cb(h); } }"
  , "    function hold(d){ held += d; if (!armed) { armed = true; requestAnimationFrame(flush); } }"
  , "    var host = term.element && term.element.parentElement;"
  , "    var acc = 0;"
  , "    function onWheel(e){"
  , "      var w = wheelReport(term, e);"
  , "      if (w === null) return;"
  , "      e.preventDefault(); e.stopPropagation();"
  , "      var sign = e.deltaY < 0 ? -1 : 1;"
  , "      if (acc * sign < 0) acc = 0;"
  , "      acc += sign * wheelLines(e, w.cellH);"
  , "      var n = Math.min(32, Math.floor(Math.abs(acc)));"
  , "      if (n > 0) { acc -= sign * n; hold(w.rep.repeat(n)); }"
  , "    }"
  , "    if (host) host.addEventListener('wheel', onWheel, { capture: true, passive: false });"
  , "    if (window.LeksahKeyBar) window.LeksahKeyBar.register(term);"
  , "    var sub = term.onData(function(d){"
  , "      if (window.LeksahKeyBar) d = window.LeksahKeyBar.filter(term, d);"
  , "      if (isWheel(d)) hold(d);"
  , "      else { flush(); cb(d); }"
  , "    });"
  , "    return { dispose: function(){"
  , "      if (host) host.removeEventListener('wheel', onWheel, { capture: true });"
  , "      sub.dispose(); } };"
  , "  }"
  , "  return { setCellPx: setCellPx, rescale: rescale, onData: onData };"
  , "})();"
  ]

terminalLinksJs :: Text
terminalLinksJs = T.unlines
  [ "window.LeksahTermLinks = (function(){"
  , "  var roots = [], outline = new Map(), exts = new Set();"
  , "  var cache = new Map(), pending = new Map(), askSeq = 0, waiters = new Map();"
  , "  var ctrlHeld = false;"
  -- When off (a preference), the provider claims no links, so OSC 8 hyperlinks in
  -- the output aren't shadowed by our file/identifier matching.
  , "  var enabled = true;"
  , "  function setEnabled(v){ enabled = !!v; }"
  , "  window.addEventListener('keydown', function(e){ if (e.key==='Control'||e.key==='Meta') ctrlHeld=true; }, true);"
  , "  window.addEventListener('keyup',   function(e){ if (e.key==='Control'||e.key==='Meta') ctrlHeld=false; }, true);"
  , "  window.addEventListener('blur',    function(){ ctrlHeld=false; }, true);"
  -- ⌘-Tab (and the app switcher after a ⌘` flip) swallows the ⌘ keyup, which
  -- left every word a link until the next ⌘ press.  A mouse event carries the
  -- modifiers' real state, and hovering is what shows the links, so re-read
  -- them on every move.
  , "  function syncMods(e){ ctrlHeld = !!(e.ctrlKey || e.metaKey); }"
  , "  window.addEventListener('mousemove', syncMods, true);"
  , "  window.addEventListener('mousedown', syncMods, true);"
  -- Hover tooltip for file links: a floating box that first shows the link
  -- text, then is filled in asynchronously by the LSP round-trip (see
  -- 'onHoverFile' below and IDE.LSP.requestTerminalHover).  shownRid tracks the
  -- in-flight request so a late reply only lands if that link is still hovered.
  , "  var tip = null, hoverSeq = 0, shownRid = -1;"
    -- Anchor (file\\0hoverLine\\0hoverCol) of the tooltip currently shown, plus a
    -- debounce timer for hiding.  xterm rebuilds its link objects on every
    -- redraw/reflow (Claude Code repaints constantly), firing leave->hover for
    -- the SAME token; without this the tooltip blanks and re-requests LSP each
    -- repaint (visible flicker).
  , "  var shownKey = null, hideTimer = null;"
  -- Escape HTML, then apply a markdown-lite pass so an HLS hover blurb (code
  -- fences, `inline code`, **bold**, and a '---'/'***' rule between the type
  -- signature and the docs) renders as a styled card rather than raw markup.
  -- All text is escaped BEFORE any tag is introduced, and the only tags emitted
  -- are a fixed, attribute-free set, so server-supplied hover text can't inject.
  , "  function esc(s){ return String(s).replace(/&/g,'&amp;').replace(/</g,'&lt;').replace(/>/g,'&gt;'); }"
  , "  function inlineMd(s){"
  , "    return s.replace(/`([^`]+)`/g, function(_,c){ return '<code>'+c+'</code>'; })"
  , "            .replace(/\\*\\*([^*]+)\\*\\*/g, '<strong>$1</strong>')"
  , "            .replace(/__([^_]+)__/g, '<strong>$1</strong>');"
  , "  }"
  , "  function fmtTip(text){"
  , "    var lines = String(text).split('\\n'), out = [], code = [], inCode = false;"
  , "    for (var i=0;i<lines.length;i++){"
  , "      var ln = lines[i];"
  , "      if (/^\\s*```/.test(ln)){"
  , "        if (inCode){ out.push('<pre>'+esc(code.join('\\n'))+'</pre>'); code=[]; inCode=false; }"
  , "        else inCode = true;"
  , "        continue;"
  , "      }"
  , "      if (inCode){ code.push(ln); continue; }"
  , "      if (/^\\s*([-*_])(\\s*\\1){2,}\\s*$/.test(ln)){ out.push('<hr>'); continue; }"
  , "      if (/^\\s*$/.test(ln)){ out.push('<br>'); continue; }"
  , "      out.push(inlineMd(esc(ln))+'<br>');"
  , "    }"
  , "    if (inCode && code.length) out.push('<pre>'+esc(code.join('\\n'))+'</pre>');"
  -- Drop <br>s butting against a block (<pre>/<hr>) so they don't double the gap
  -- their own margins already give, and trim a trailing break.
  , "    return out.join('').replace(/<br>(<(?:pre|hr))/g,'$1').replace(/(<\\/pre>|<hr>)<br>/g,'$1').replace(/(<br>)+$/,'');"
  , "  }"
  , "  function ensureTip(){"
  -- Checked on every use, not just when the tip is first made: a new
  -- connection rewrites <head> while this script (run once per page) lives on.
  , "    if (!document.getElementById('leksah-hovertip-style')){"
  , "      var st = document.createElement('style'); st.id = 'leksah-hovertip-style';"
  , "      st.textContent = '.leksah-term-hovertip code{font-family:Menlo,Monaco,\"Courier New\",monospace;background:var(--leksah-inset-bg);border-radius:3px;padding:0 3px;font-size:11.5px;}'"
  , "        + '.leksah-term-hovertip pre{margin:4px 0;padding:5px 8px;background:var(--leksah-inset-bg);border:1px solid var(--leksah-inset-line);border-radius:4px;font-family:Menlo,Monaco,\"Courier New\",monospace;font-size:11.5px;line-height:1.3;white-space:pre;overflow-x:hidden;}'"
  , "        + '.leksah-term-hovertip hr{border:none;border-top:1px solid var(--leksah-inset-line);margin:5px 0;}'"
  , "        + '.leksah-term-hovertip strong{color:var(--leksah-fg);font-weight:600;}';"
  , "      document.head.appendChild(st);"
  , "    }"
  , "    if (!tip){"
  , "      tip = document.createElement('div');"
  , "      tip.className = 'leksah-term-hovertip';"
  , "      tip.style.cssText = 'position:fixed;z-index:99999;pointer-events:none;'"
  , "        + 'background:var(--leksah-surface-alt);color:var(--leksah-fg-muted);border:1px solid var(--leksah-border-control);'"
    -- 60vh of the WINDOW: viewport units ignore the root zoom, so dividing by
    -- it keeps "at most 60% of the window" true at every zoom level.
  , "        + 'border-radius:5px;padding:6px 9px;font-size:12px;max-width:72ch;'"
  , "        + 'max-height:calc(60vh / var(--leksah-zoom, 1));'"
  , "        + 'white-space:normal;overflow:hidden;display:none;box-shadow:0 4px 14px var(--leksah-shadow-drop);'"
  , "        + 'font-family:-apple-system,BlinkMacSystemFont,\"Segoe UI\",sans-serif;line-height:1.4;';"
  , "    }"
  , "    if (!tip.isConnected && document.body) document.body.appendChild(tip);"
  , "    return tip;"
  , "  }"
  , "  function showTip(ev, text){"
  , "    var t = ensureTip();"
  , "    t.innerHTML = fmtTip(text);"
  -- clientX/Y are VISUAL, style.left/top are LOCAL: convert, and keep the
  -- +12/+16 cursor offsets as local px so they stay in step with the tip.
  , "    t.style.left = (window.leksahLocal((ev && ev.clientX) || 0) + 12) + 'px';"
  , "    t.style.top  = (window.leksahLocal((ev && ev.clientY) || 0) + 16) + 'px';"
  , "    t.style.display = 'block';"
  , "  }"
  , "  function hideTip(){ if (tip) tip.style.display = 'none'; shownRid = -1; shownKey = null; }"
    -- Defer the hide: a redraw fires leave immediately followed by hover on the
    -- rebuilt link for the same token, which cancels this before it runs.
  , "  function scheduleHide(){ if (hideTimer) clearTimeout(hideTimer); hideTimer = setTimeout(function(){ hideTimer = null; hideTip(); }, 150); }"
  , "  function cancelHide(){ if (hideTimer){ clearTimeout(hideTimer); hideTimer = null; } }"
  -- Called from Haskell when requestTerminalHover replies; ignore stale replies.
  , "  function resolveHover(rid, text){"
  , "    if (rid !== shownRid || !tip) return;"
  , "    if (text && text.length){ tip.innerHTML = fmtTip(text); } else { hideTip(); }"
  , "  }"
  -- The page does NOT hold the workspace's file list (a phone would be sent
  -- ~14,000 paths on every connection).  It holds an OUTLINE: each project
  -- root ("=ROOT"), its entries down to two levels (deeper directories as
  -- "a/b/"), and the file extensions in use ("*hs,nix,…").  'resolve' settles
  -- from that what it can — an unknown extension, an absolute path outside the
  -- roots or the outline, a shallow file — and the rest are asked of leksah,
  -- which holds the full list ('resolveLinkToken'), and cached until the list
  -- changes.
  , "  function setProjectFiles(text){"
  , "    roots = []; outline = new Map(); exts = new Set(); cache = new Map();"
  , "    var cur = null, lines = text ? String(text).split('\\n') : [];"
  , "    for (var i=0;i<lines.length;i++){"
  , "      var l = lines[i];"
  , "      if (l.charAt(0) === '='){ cur = new Set(); roots.push(l.slice(1)); outline.set(l.slice(1), cur); }"
  , "      else if (l.charAt(0) === '*'){ l.slice(1).split(',').forEach(function(e){ if (e) exts.add(e); }); }"
  , "      else if (cur && l) cur.add(l);"
  , "    }"
  , "    roots.sort(function(a,b){ return b.length - a.length; });"
  , "  }"
  , "  function norm(tok){"
  , "    if (tok.slice(0,2)==='./') return tok.slice(2);"
  -- git diff paths carry an a/ or b/ prefix (--- a/src/Foo.hs, +++ b/src/Foo.hs).
  , "    if (tok.slice(0,2)==='a/' || tok.slice(0,2)==='b/') return tok.slice(2);"
  , "    return tok;"
  , "  }"
  , "  function key2(rel){ var p = rel.split('/'); return p.length > 2 ? p[0] + '/' + p[1] + '/' : rel; }"
  -- A path (string), null (not a project file), or undefined (leksah must say).
  , "  function local(tok){"
  , "    var b = tok.substring(tok.lastIndexOf('/')+1), dot = b.lastIndexOf('.');"
  , "    if (dot <= 0 || !exts.has(b.slice(dot+1))) return null;"
  , "    if (tok.charAt(0) === '/'){"
  , "      for (var i=0;i<roots.length;i++){"
  , "        var r = roots[i];"
  , "        if (tok.slice(0, r.length+1) !== r + '/') continue;"
  , "        var rel = tok.slice(r.length+1), k = key2(rel);"
  , "        if (!outline.get(r).has(k)) return null;"
  , "        return k === rel ? tok : undefined;"
  , "      }"
  , "      return null;"
  , "    }"
  -- A two-level relative path the outline has under exactly one root.
  , "    if (tok.indexOf('/') >= 0 && key2(tok) === tok){"
  , "      var hits = roots.filter(function(r){ return outline.get(r).has(tok); });"
  , "      if (hits.length === 1) return hits[0] + '/' + tok;"
  , "    }"
  , "    return undefined;"
  , "  }"
  -- Synchronous: what is known now.  An unsettled token is noted in 'misses'
  -- (while a provideLinks pass collects them) and counts as no link for now.
  , "  var misses = null;"
  , "  function resolve(tok){"
  , "    if (!tok) return null;"
  , "    tok = norm(tok);"
  , "    var l = local(tok);"
  , "    if (l !== undefined) return l;"
  , "    if (cache.has(tok)) return cache.get(tok);"
  , "    if (misses && misses.indexOf(tok) < 0) misses.push(tok);"
  , "    return null;"
  , "  }"
  -- Ask leksah about tokens (one call for all of a line's), then call done —
  -- after 3s regardless, so a lost answer can't leave a line without links.
  , "  function ask(toks, done){"
  , "    var need = toks.filter(function(t){ return !cache.has(t) && !pending.has(t); });"
  , "    var id = ++askSeq, finished = false;"
  , "    function fin(){ if (finished) return; finished = true; waiters.delete(id); done(); }"
  , "    waiters.set(id, { toks: toks, fin: fin });"
  , "    if (need.length && window.leksahResolvePaths){"
  , "      need.forEach(function(t){ pending.set(t, true); });"
  , "      window.leksahResolvePaths(id, need.join('\\n'));"
  , "    }"
  , "    setTimeout(fin, 3000);"
  , "    check();"
  , "  }"
  , "  function check(){"
  , "    waiters.forEach(function(w){"
  , "      if (w.toks.every(function(t){ return cache.has(t); })) w.fin();"
  , "    });"
  , "  }"
  -- leksah's answers, one line per token asked (empty: not a project file).
  , "  function resolved(id, toksText, ansText){"
  , "    var toks = String(toksText).split('\\n'), ans = String(ansText).split('\\n');"
  , "    for (var i=0;i<toks.length;i++){ pending.delete(toks[i]); cache.set(toks[i], ans[i] ? ans[i] : null); }"
  , "    check();"
  , "  }"
  , "  var RE = /(\\/?(?:[\\w.+\\-]+\\/)*[\\w.+\\-]+\\.[A-Za-z][\\w]*)(?::(\\d+))?(?::(\\d+))?/g;"
  -- Claude Code edit headers, e.g. \"Update(src/Foo.hs)\"; a diff follows.
  , "  var UM = /Update\\(([^)]+)\\)/g;"
  -- Identifier tokens (optionally module-qualified) for the Ctrl/Cmd lookup mode.
  , "  var ID = /[A-Za-z_][A-Za-z0-9_']*(?:\\.[A-Za-z_][A-Za-z0-9_']*)*/g;"
  -- Plain-text http(s) URLs (agents print dev-server addresses as plain text,
  -- not OSC 8): clickable → a leksah browser pane (see __leksahOpenUrl).
  , "  var URLRE = /https?:\\/\\/[^\\s\"'<>`)\\]]+/g;"
  -- A rendered diff/content line under a Claude edit or a unified diff: an
  -- indent, a right-aligned source line number, then a fixed 4-column field
  -- (\"    \" for context, \" - \"/\" + \" + a space for -/+ lines) and then the
  -- verbatim source text.  Group 2 is the source line; the whole match's length
  -- is where the source text starts, so a hovered identifier's offset past it is
  -- its 0-based column in the file.
  --
  -- NOTE: the web demo's docs/website/try/gen-demo-hovers.py carries Python
  -- ports of HDR/GUT/ID (it precomputes hover tooltips for exactly the
  -- tokens these match) — keep them in sync.
  , "  var GUT = /^(\\s+)(\\d+) ([-+ ])  /;"
  -- Headers that name the file a following diff belongs to: Claude tool headers
  -- Update/Edit/Write/Read(path), or a unified-diff '+++ b/path' line.
  , "  var HDR = /(?:Update|Edit|Write|Read)\\(([^)]+)\\)|^\\s*\\+\\+\\+ (?:b\\/)?(\\S+)/;"
  -- From a diff/content line, walk UP to the header naming its file and resolve
  -- it to a workspace path.  Give up on the first line that is neither a
  -- diff/content line nor blank/decoration, so we never wander past the block;
  -- bounded so a huge scrollback can't make hover expensive.
  , "  function governingFile(buf, y){"
  , "    for (var i=y-2, n=0; i>=0 && n<400; i--, n++){"
  , "      var ln = buf.getLine(i); if (!ln) break;"
  , "      var t = ln.translateToString(true);"
  , "      var h = HDR.exec(t);"
  , "      if (h) return resolve((h[1]||h[2]).trim());"
  , "      if (GUT.test(t) || /^\\s*$/.test(t) || /^\\s*[\\u23bf\\u25cf]/.test(t)) continue;"
  , "      break;"
  , "    }"
  , "    return null;"
  , "  }"
  -- On the phone (its app's user agent says LeksahRemote/), a URL opens in
  -- the phone's own browser: followed as a link to a new window, which both
  -- apps hand to the system (iOS: createWebViewWith; Android: the page's
  -- navigation away from leksah).  Not a loopback address (an agent's dev
  -- server): that is the Mac's, which only leksah's own browser pane, on
  -- the Mac, can reach.
  , "  function openOnPhone(u){"
  , "    if (!/\\bLeksahRemote\\//.test(navigator.userAgent)) return false;"
  , "    var h = ''; try { h = new URL(u).hostname; } catch(e){ return false; }"
  , "    if (/^(localhost|127\\.[0-9.]+|0\\.0\\.0\\.0|\\[::1\\]|::1)$/i.test(h) || /\\.localhost$/i.test(h)) return false;"
  , "    var a = document.createElement('a');"
  , "    a.href = u; a.target = '_blank'; a.rel = 'noopener';"
  , "    document.body.appendChild(a); a.click(); a.remove();"
  , "    return true;"
  , "  }"
  , "  function attach(term, onOpen, onLookup, onHoverFile){"
  -- Testability seam: the last attached hover callback, so a scripted check
  -- (docs/website/try/autotest.js) can drive the file->LSP->resolveHover
  -- round-trip without synthesizing xterm mouse events.
  , "    window.LeksahTermLinks.debugHover = onHoverFile;"
  , "    if (!term || !term.registerLinkProvider) return;"
  , "    function mkLink(sx, ex, y, txt, f, l, c, hl, hc){"
  -- hc = 0-based column of the symbol to hover (default -1 = unknown, so the
  -- tooltip is the file's diagnostics summary only).
  , "      var hcol = (hc == null) ? -1 : hc;"
  , "      return {"
  , "        range: { start: { x: sx, y: y }, end: { x: ex, y: y } },"
  , "        text: txt,"
  , "        decorations: { pointerCursor: true, underline: true },"
  , "        activate: function(ev){ if (ev.preventDefault) ev.preventDefault(); onOpen(f,l,c); },"
  -- Hover: show the file link immediately, then ask Haskell (LSP diagnostics for
  -- the file, plus a symbol hover when hl>0) to fill the tooltip in.  hl is the
  -- symbol line for the LSP hover (0 = don't hover a symbol, file summary only).
  , "        hover: function(ev){"
  , "          if (!onHoverFile) return;"
  , "          var key = f + '\\u0000' + (hl||0) + '\\u0000' + hcol;"
  , "          cancelHide();"
    -- Same token still hovered (xterm rebuilt the link under a redraw): keep the
    -- existing tooltip and its in-flight/resolved LSP content untouched.
  , "          if (tip && tip.style.display !== 'none' && key === shownKey) return;"
  , "          shownKey = key;"
  , "          var rid = ++hoverSeq; shownRid = rid;"
  , "          showTip(ev, txt);"
  , "          onHoverFile(f, hl||0, hcol, rid);"
  , "        },"
  , "        leave: function(){ scheduleHide(); }"
  , "      };"
  , "    }"
  , "    function mkLook(sx, ex, y, tok){"
  , "      return {"
  , "        range: { start: { x: sx, y: y }, end: { x: ex, y: y } },"
  , "        text: tok,"
  , "        decorations: { pointerCursor: true, underline: true },"
  , "        activate: function(ev){ if (ev.preventDefault) ev.preventDefault(); onLookup(tok, (ev&&ev.clientX)||0, (ev&&ev.clientY)||0); }"
  , "      };"
  , "    }"
  -- The links of line y.  A path leksah has yet to settle counts as no link
  -- ('resolve'); provideLinks collects those, asks once, and computes again.
  , "    function linksOf(y){"
  , "        if (!enabled) return undefined;"
  , "        var buf = term.buffer && term.buffer.active;"
  , "        var line = buf && buf.getLine(y-1);"
  , "        if (!line) return undefined;"
  , "        var text = line.translateToString(true);"
  , "        var links = [];"
  , "        var consumed = [];"
  -- Ctrl/Cmd held: identifier-lookup mode -- every identifier is clickable and
  -- clicking looks it up in the metadata.  Otherwise fall through to file links.
  , "        if (ctrlHeld) {"
  , "          ID.lastIndex = 0;"
  , "          var im;"
  , "          while ((im = ID.exec(text))){ links.push(mkLook(im.index+1, im.index+im[0].length, y, im[0])); }"
  , "          return links.length ? links : undefined;"
  , "        }"
  -- Update(file): the diff starts a couple of lines below.  Take the line
  -- number at the start of the line-after-next and jump to it + 3 (the likely
  -- first changed line, after the leading context).
  -- A diff CODE line (below an Update(...)/+++ header): make every identifier on
  -- it an LSP-hover target at its real (line, column) in the governing file.
  -- Clicking jumps there.  Gated on GUT + a header above, so ordinary output
  -- isn't turned into a field of links.
  , "        var g = GUT.exec(text);"
  , "        if (g) {"
  , "          var gov = governingFile(buf, y);"
  , "          if (gov) {"
  , "            var cs = g[0].length, srcLn = parseInt(g[2],10), code = text.slice(cs);"
  , "            ID.lastIndex = 0;"
  , "            var dm;"
  , "            while ((dm = ID.exec(code))){"
  , "              var ci = dm.index;"
  , "              links.push(mkLink(cs+ci+1, cs+ci+dm[0].length, y, dm[0], gov, srcLn, ci+1, srcLn, ci));"
  , "            }"
  , "            if (links.length) return links;"
  , "          }"
  , "        }"
  -- URLs first (and marked consumed, so the file-path regex can't re-match
  -- inside one): click = open in a leksah browser pane; ⌥-click = open it as
  -- a native split beside this terminal (⌥⇧ = the other direction).
  , "        URLRE.lastIndex = 0;"
  , "        var uu;"
  , "        while ((uu = URLRE.exec(text))){"
  , "          var utxt = uu[0].replace(/[.,;:!?]+$/, '');"
  , "          (function(u, sx, ex){"
  , "            links.push({"
  , "              range: { start: { x: sx, y: y }, end: { x: ex, y: y } },"
  , "              text: u,"
  , "              decorations: { pointerCursor: true, underline: true },"
  , "              activate: function(ev){"
  , "                if (ev && ev.preventDefault) ev.preventDefault();"
  , "                if (openOnPhone(u)) return;"
  , "                if (window.__leksahOpenUrl)"
  , "                  window.__leksahOpenUrl(u, !!(ev&&ev.altKey), !!(ev&&ev.shiftKey));"
  , "              }"
  , "            });"
  , "            consumed.push([sx-1, ex]);"
  , "          })(utxt, uu.index+1, uu.index+utxt.length);"
  , "        }"
  , "        UM.lastIndex = 0;"
  , "        var u;"
  , "        while ((u = UM.exec(text))){"
  , "          var uf = resolve(u[1].trim());"
  , "          if (!uf) continue;"
  , "          var target = 1;"
  , "          var peek = buf.getLine(y+1);"
  , "          if (peek){ var pm = /^\\s*(\\d+)/.exec(peek.translateToString(true)); if (pm) target = parseInt(pm[1],10)+3; }"
  , "          links.push(mkLink(u.index+1, u.index+u[0].length, y, u[0], uf, target, 1, 0));"
  , "          consumed.push([u.index, u.index+u[0].length]);"
  , "        }"
  , "        RE.lastIndex = 0;"
  , "        var m;"
  , "        while ((m = RE.exec(text))){"
  , "          var skip = false;"
  , "          for (var k=0;k<consumed.length;k++){ if (m.index>=consumed[k][0] && m.index<consumed[k][1]){ skip=true; break; } }"
  , "          if (skip) continue;"
  , "          var abs = resolve(m[1]);"
  , "          if (!abs) continue;"
  , "          var ln = m[2] ? parseInt(m[2],10) : 1;"
  , "          var col = m[3] ? parseInt(m[3],10) : 1;"
  , "          links.push(mkLink(m.index+1, m.index+m[0].length, y, m[0], abs, ln, col, m[2] ? parseInt(m[2],10) : 0, m[3] ? col-1 : -1));"
  , "        }"
  , "        return links.length ? links : undefined;"
  , "    }"
  , "    term.__leksahLinksOf = linksOf;"
  , "    term.registerLinkProvider({ provideLinks: function(y, cb){"
  , "      var found;"
  , "      try { misses = []; found = linksOf(y); } catch(e){ found = undefined; }"
  , "      var asked = misses; misses = null;"
  , "      if (!asked.length){ cb(found); return; }"
  , "      ask(asked, function(){"
  , "        var again;"
  , "        try { again = linksOf(y); } catch(e){ again = undefined; }"
  , "        cb(again);"
  , "      });"
  , "    }});"
  , "  }"
  -- A tap on a touch screen (LeksahKeyBar's touchend), at client (cx, cy):
  -- if it lands on a link, follow it and say so (true), and the tap neither
  -- raises the keyboard nor reaches xterm.  A path on the tapped spot that
  -- leksah has yet to settle counts too: it is asked about, and followed if
  -- it turns out to be a file.  xterm's own link handling needs a hover
  -- first, which a tap does not give.
  , "  function tap(term, cx, cy){"
  , "    var links = term && term.__leksahLinksOf;"
  , "    var scr = term && term.element && term.element.querySelector('.xterm-screen');"
  , "    var buf = term && term.buffer && term.buffer.active;"
  , "    if (!links || !scr || !buf || !enabled) return false;"
  , "    var r = scr.getBoundingClientRect();"
  , "    if (!r.width || !r.height || cx < r.left || cy < r.top || cx >= r.right || cy >= r.bottom) return false;"
  , "    var x = Math.floor((cx - r.left) / (r.width / term.cols)) + 1;"
  , "    var y = Math.floor((cy - r.top) / (r.height / term.rows)) + buf.viewportY + 1;"
  , "    var ev = { clientX: cx, clientY: cy, preventDefault: function(){} };"
  , "    function hit(ls){"
  , "      if (!ls) return null;"
  , "      for (var i = 0; i < ls.length; i++){"
  , "        var g = ls[i].range;"
  , "        if (g.start.y === y && x >= g.start.x && x <= g.end.x) return ls[i];"
  , "      }"
  , "      return null;"
  , "    }"
  , "    var found;"
  , "    misses = [];"
  , "    try { found = hit(links(y)); } catch(e){ found = null; }"
  , "    var asked = misses; misses = null;"
  , "    if (found){ found.activate(ev); return true; }"
  , "    if (!asked.length) return false;"
  , "    var line = buf.getLine(y-1), text = line ? line.translateToString(true) : '';"
  , "    var at = x - 1, waiting = GUT.test(text), m;"
  , "    function over(re, g){"
  , "      re.lastIndex = 0;"
  , "      while (!waiting && (m = re.exec(text)))"
  , "        if (at >= m.index && at < m.index + m[0].length && asked.indexOf(norm(m[g].trim())) >= 0) waiting = true;"
  , "    }"
  , "    over(UM, 1); over(RE, 1);"
  , "    if (!waiting) return false;"
  , "    ask(asked, function(){"
  , "      var again;"
  , "      try { again = hit(links(y)); } catch(e){ again = null; }"
  , "      if (again) again.activate(ev);"
  , "    });"
  , "    return true;"
  , "  }"
  , "  return { setProjectFiles: setProjectFiles, resolved: resolved, attach: attach, setEnabled: setEnabled, resolveHover: resolveHover, tap: tap };"
  , "})();"
  ]

-- | Defines @window.LeksahOscLinks@: builds an xterm @linkHandler@ for OSC 8
-- hyperlinks (which tmux forwards when the @hyperlinks@ terminal feature is on).
-- Hovering shows a floating tooltip with the destination URL; clicking an
-- http(s) link calls back @onOpen(url, cmdHeld)@ — leksah opens it in the browser
-- and snaps the window over the pane only when Command was held.  Unlike the text
-- link provider (LeksahTermLinks) these links come from the escape stream itself,
-- so no regex/decoration is involved.
terminalOscLinksJs :: Text
terminalOscLinksJs = T.unlines
  [ "window.LeksahOscLinks = (function(){"
  , "  var tip = null;"
  , "  function ensureTip(){"
  , "    if (!tip){"
  , "      tip = document.createElement('div');"
  , "      tip.className = 'leksah-osc-tip';"
  , "      tip.style.cssText = 'position:fixed;z-index:99999;pointer-events:none;'"
  , "        + 'background:var(--leksah-surface);color:var(--leksah-fg-muted);border:1px solid var(--leksah-border-control);'"
  , "        + 'border-radius:3px;padding:2px 6px;font-size:12px;max-width:60ch;'"
  , "        + 'overflow:hidden;text-overflow:ellipsis;white-space:nowrap;display:none';"
  , "    }"
  -- The page's build replaces the body's children: put the tip back.
  , "    if (!tip.isConnected && document.body) document.body.appendChild(tip);"
  , "    return tip;"
  , "  }"
  , "  function makeHandler(onOpen, onOpenFile){"
  , "    return {"
  , "      allowNonHttpProtocols: true,"
  , "      hover: function(ev, text){"
  , "        var t = ensureTip();"
  , "        t.textContent = text;"
  , "        t.style.left = (window.leksahLocal((ev && ev.clientX) || 0) + 12) + 'px';"
  , "        t.style.top  = (window.leksahLocal((ev && ev.clientY) || 0) + 16) + 'px';"
  , "        t.style.display = 'block';"
  , "      },"
  , "      leave: function(){ if (tip) tip.style.display = 'none'; },"
  , "      activate: function(ev, text){"
  , "        if (tip) tip.style.display = 'none';"
  , "        if (/^https?:\\/\\//i.test(text)) { onOpen(text, !!(ev && ev.metaKey)); return; }"
  -- file:// opens in a CodeMirror editor, not the browser.  Parse with the URL
  -- API (decodes %20 etc.); an optional #Lnn / #nn fragment gives a line.
  , "        if (/^file:\\/\\//i.test(text)) {"
  , "          try {"
  , "            var u = new URL(text);"
  , "            var m = /(\\d+)/.exec(u.hash || '');"
  , "            onOpenFile(decodeURIComponent(u.pathname), m ? parseInt(m[1], 10) : 0, 0);"
  , "          } catch(e){}"
  , "        }"
  , "      }"
  , "    };"
  , "  }"
  , "  return { makeHandler: makeHandler };"
  , "})();"
  ]

-- | Defines @window.LeksahTerm@, the bridge for streaming shell output into the
-- xterm.js terminals (see 'IDE.Web.Widget.Terminal').
--
--   * @register(id, term)@ / @unregister(id)@ — keep a registry of the live
--     terminals keyed by their leksah terminal id, so output can be routed by id
--     (rather than holding a JS handle on the Haskell side across threads).
--   * @write(id, b64)@ — decode a base64 chunk of shell output to a @Uint8Array@
--     and hand the raw bytes to that terminal's @term.write@.  Passing bytes (not
--     a decoded string) lets xterm do its own UTF-8 decoding, which is stateful
--     and so copes with sequences split across PTY reads.
terminalWriteJs :: Text
terminalWriteJs = T.unlines
  [ "window.LeksahTerm = (function(){"
  , "  var byId = {};"
  -- Terminal font (monospace-font pref, published by IDE.Web.Main); seed a system
  -- default so the probe and terminals have a value before the prefs publish.
  , "  window.__leksahMonoFamily = window.__leksahMonoFamily || 'Menlo, Monaco, \"Courier New\", monospace';"
  , "  window.__leksahMonoSize = window.__leksahMonoSize || 13;"
  , "  function register(id, term){ byId[id] = term;"
  , "    fixMouseUp(term);"
  , "    try { if (window.__leksahXtermActive) term.options.theme = window.__leksahXtermActive; } catch (e) {} }"
  -- xterm.js bug (6.1.0-beta.336): MouseService._handleMouseDown attaches the
  -- document mouseup/mousemove listeners for mouse reporting by assigning to a
  -- MutableDisposable — which ADDS the new listener first and then disposes
  -- the old one.  Both are the SAME handler function, so if the previous
  -- press's listeners were still attached (one release that never reached
  -- the document), the add is a no-op duplicate and the dispose removes the
  -- only registration.  xterm then believes a listener is attached when none
  -- is, and every later press repeats it: no drag or release reports reach
  -- the program (Claude Code's full-screen selection stops working) until a
  -- mouse-mode change clears the state, minutes later.  Clear the old
  -- listeners before each press instead.  Patched once, on the prototype
  -- shared by every terminal; a no-op if xterm's internals change shape.
  , "  function fixMouseUp(term){"
  , "    try {"
  , "      var ms = term._core && term._core._mouseService;"
  , "      var proto = ms && Object.getPrototypeOf(ms);"
  , "      if (!proto || proto.__leksahMouseUpFix || typeof proto._handleMouseDown !== 'function') return;"
  , "      var orig = proto._handleMouseDown;"
  , "      proto._handleMouseDown = function(c, e){"
  , "        try { if (c && c.mouseupListener) c.mouseupListener.clear();"
  , "              if (c && c.mousedragListener) c.mousedragListener.clear(); } catch (_) {}"
  , "        return orig.call(this, c, e);"
  , "      };"
  , "      proto.__leksahMouseUpFix = true;"
  , "    } catch (_) {}"
  , "  }"
  , "  function unregister(id){ delete byId[id];"
  , "    try { window.LeksahKitty.drop(id); } catch (e) {} }"
  -- owner: the xterm the writing widget created; a widget whose pane moved to
  -- another leksah window no longer owns the key and must not write into it.
  , "  function write(id, b64, owner){"
  , "    var term = byId[id];"
  , "    if (!term || (owner && owner !== term)) return;"
  , "    var bin = atob(b64), n = bin.length, a = new Uint8Array(n);"
  , "    for (var i=0;i<n;i++) a[i] = bin.charCodeAt(i);"
  -- Output goes through the passthrough/kitty filter (IDE.Web.KittyGraphics);
  -- everything it does not intercept it hands to term.write unchanged, in one
  -- write per chunk.
  , "    frameFeed(id, term, a);"
  , "  }"
  , "  function feed(id, term, a){"
  , "    if (!a.length) return;"
  , "    if (window.LeksahKitty) window.LeksahKitty.feed(id, term, a);"
  , "    else term.write(a);"
  , "  }"
  -- Synchronized output (DEC 2026) arrives split: tmux hands us a program's
  -- output in ~1KB %output chunks, so one frame of a TUI that brackets its
  -- redraws in ?2026h … ?2026l (Claude Code does) spans several writes.
  -- xterm.js checks the mode at PAINT time (RenderService._renderRows) and
  -- skips painting while a frame is open — with frames streaming back to
  -- back (a trackpad flick: ~800KB/s), nearly every animation frame landed
  -- mid-frame, so the screen froze until the stream slowed.  Hand xterm only
  -- whole frames: hold back a tail that opens a frame without closing it
  -- until the close arrives (50ms safety flush, well under xterm's own 1s
  -- sync timeout), plus a trailing partial escape that might be the opener.
  , "  var SYNC_ON = [27,91,63,50,48,50,54,104], SYNC_OFF = [27,91,63,50,48,50,54,108];"
  , "  var held = {}, heldTimer = {};"
  , "  function lastIndexOfSeq(a, seq){"
  , "    outer: for (var i = a.length - seq.length; i >= 0; i--) {"
  , "      for (var j = 0; j < seq.length; j++) if (a[i + j] !== seq[j]) continue outer;"
  , "      return i;"
  , "    }"
  , "    return -1;"
  , "  }"
  , "  function partialTail(a){"
  , "    for (var k = Math.min(SYNC_ON.length - 1, a.length); k > 0; k--) {"
  , "      var ok = true;"
  , "      for (var j = 0; j < k; j++) if (a[a.length - k + j] !== SYNC_ON[j]) { ok = false; break; }"
  , "      if (ok) return k;"
  , "    }"
  , "    return 0;"
  , "  }"
  , "  function frameFeed(id, term, a){"
  , "    var h = held[id];"
  , "    if (h) { var c = new Uint8Array(h.length + a.length); c.set(h); c.set(a, h.length); a = c; delete held[id]; }"
  , "    if (heldTimer[id]) { clearTimeout(heldTimer[id]); delete heldTimer[id]; }"
  , "    var on = lastIndexOfSeq(a, SYNC_ON), cut = a.length;"
  , "    if (on >= 0 && lastIndexOfSeq(a, SYNC_OFF) < on) cut = on;"
  , "    else cut = a.length - partialTail(a);"
  , "    feed(id, term, cut === a.length ? a : a.subarray(0, cut));"
  , "    if (cut < a.length) {"
  , "      held[id] = a.slice(cut);"
  , "      heldTimer[id] = setTimeout(function(){"
  , "        delete heldTimer[id];"
  , "        var t = byId[id], r = held[id]; delete held[id];"
  , "        if (t && r) feed(id, t, r);"
  , "      }, 50);"
  , "    }"
  , "  }"
  -- The terminal cell size (CSS px) for leksah's font settings — measured
  -- ONCE from a throwaway offscreen xterm (the browser equivalent of reading
  -- font metrics; it also captures xterm's own rounding, which is the real
  -- authority).  Cached; warmed at startup so callers see it synchronously.
  -- Everything downstream is feed-forward from this (grid = floor(box/cell)),
  -- the way iTerm2/Ghostty size their grids — never render-then-correct.
  -- GPU renderer, guarded: xterm's WebglAddon throws from activate() when no
  -- WebGL context can be created (headless Chrome --disable-gpu, GPU-less
  -- environments), and under the GHC JS backend that failure is an
  -- uncatchable RTS crash — so the probe AND the loadAddon both live here,
  -- behind a JS try/catch, and Haskell only sees the boolean.
  , "  function loadWebgl(term){"
  , "    try {"
  , "      if (!(window.WebglAddon && window.WebglAddon.WebglAddon)) return false;"
  , "      var c = document.createElement('canvas');"
  , "      if (!(c.getContext('webgl2') || c.getContext('webgl'))) return false;"
  , "      var gl = new window.WebglAddon.WebglAddon();"
  -- WebKit caps live WebGL contexts (~16 per page) and drops the oldest past
  -- that — likely with many tmux panes.  Disposing the addon on loss hands the
  -- terminal back to the DOM renderer instead of leaving it blank.
  , "      gl.onContextLoss(function(){ try { gl.dispose(); term.refresh(0, term.rows - 1); } catch (e) {} });"
  , "      term.loadAddon(gl);"
  , "      return true;"
  , "    } catch (e) { return false; }"
  , "  }"
  -- Cell metrics are keyed by the font they were measured with (cellCache =
  -- {fam,size,w,h}).  The monospace-font pref publishes __leksahMono* AFTER page
  -- init, so an early measure sees the seed font; re-measuring whenever the active
  -- font differs guarantees the probe metric matches the font the terminals
  -- actually render (else the row count overflows the pane and clips the bottom).
  -- With per-leaf font sizes (native split layouts) the cache is a map keyed
  -- fam+'/'+size, where size is already zoom-multiplied, so each zoom level
  -- gets its own entry; measureCell/cellMetrics take an optional size override
  -- (default: the global __leksahMonoSize) and an optional zoom (default: what
  -- the page currently says).  fontOpts single-sources the
  -- xterm font options (family/size/lineHeight/letterSpacing) so the probe
  -- and the real terminals can never disagree (a mismatch overflows the row
  -- count and clips the pane bottom).
  , "  var cellCache = {};"
  -- xterm.js CANNOT run inside a CSS `zoom`: it reads the pointer in VISUAL px
  -- (clientX - getBoundingClientRect().left) but derives its cell size from
  -- offsetWidth, which is LOCAL — so every click maps to column/zoom instead of
  -- column, and selection/mouse reporting land in the wrong cell.  So each
  -- .xterm carries a counter-zoom back to 1 (see 'terminalCss'), and the zoom
  -- is folded into the FONT SIZE instead: same rendered size, but the terminal's
  -- own coordinate space is self-consistent again.
  --
  -- Everything downstream is unchanged by this.  The probe below builds a real
  -- .xterm, so it is counter-zoomed too and its rect comes back in the same
  -- space the terminals live in; dividing by the zoom (as it already did) turns
  -- that into PAGE-local px, which is what 'refit' measures the container in.
  -- letterSpacing deliberately does NOT scale — it is the same value for the
  -- probe and the real terminals, so they cannot disagree, and 0.5px of
  -- tracking is not worth a second thing that can drift.
  -- The zoom to size a terminal for.  Callers that KNOW it pass it, because
  -- the DOM does not know it yet at the moment that matters: on a zoom command
  -- the --leksah-zoom style patch and the notification are two effects of the
  -- same reflex frame, and the notification can run first — so reading it back
  -- returns the PREVIOUS zoom and every terminal ends up one step behind (grid
  -- sized for the new zoom, glyphs for the old: black bars top and bottom and a
  -- dead strip down the right).  Everyone else (a terminal being born, the
  -- cell-metric probe during a refit) runs after the style has landed and can
  -- just read it.
  , "  function zoomOf(z){"
  , "    if (typeof z === 'number' && z > 0) return z;"
  , "    var v = window.leksahZoom ? window.leksahZoom() : 1;"
  , "    return (v > 0) ? v : 1;"
  , "  }"
  , "  function fontSizeFor(sz, z){ return (sz || window.__leksahMonoSize) * zoomOf(z); }"
  -- The one way a terminal's font size is set.  Remembers the BASE (unzoomed)
  -- size — 0 = follow the global monospace pref — so applyZoom can recompute it
  -- when the window zoom changes.
  , "  function setFontSize(term, sz, z){"
  , "    try { term.__leksahBaseFont = sz || 0;"
  , "          var n = fontSizeFor(sz, z);"
  , "          if (term.options.fontSize !== n) term.options.fontSize = n; } catch (e) {}"
  , "  }"
  -- Called from leksahZoomChanged: the terminals are the one thing the page
  -- zoom does not scale by itself, because their subtree is counter-zoomed.
  , "  function applyZoom(z){"
  , "    for (var k in byId) setFontSize(byId[k], byId[k].__leksahBaseFont, z);"
  , "  }"
  , "  function fontOpts(sz, z){"
  , "    return { fontFamily: window.__leksahMonoFamily,"
  , "             fontSize: fontSizeFor(sz, z),"
  , "             lineHeight: 1.07, letterSpacing: -0.5 };"
  , "  }"
  -- A web font (the bundled Hasklig) measures as its FALLBACK until it has
  -- loaded, and nothing loads it until something asks: right after a launch
  -- the first terminals can be measured before then.  So a cell is cached
  -- only once the font is loaded (document.fonts.check); a measurement
  -- before that is used but not kept, and starts the load
  -- (document.fonts.load) — whose end drops the cache and tells every
  -- terminal pane to measure again (onCellChange; TerminalCC re-measures as
  -- on a zoom change).  Waiting on document.fonts.ready instead (as before)
  -- missed it: that settles at once when no load has STARTED, and the
  -- fallback's cell stayed cached for good — 63 rows of 18px in a pane for 56.
  , "  var cellListeners = [];"
  , "  function onCellChange(f){ if (typeof f === 'function') cellListeners.push(f); }"
  , "  function fontSpec(o){ return o.fontSize + 'px ' + o.fontFamily; }"
  , "  function fontLoaded(o){"
  , "    try { return !document.fonts || !document.fonts.check || document.fonts.check(fontSpec(o)); }"
  , "    catch (e) { return true; }"
  , "  }"
  , "  var fontLoading = {};"
  , "  function loadThenRemeasure(o){"
  , "    var spec = fontSpec(o);"
  , "    if (fontLoading[spec] || !document.fonts || !document.fonts.load) return;"
  , "    fontLoading[spec] = true;"
  , "    document.fonts.load(spec).then(function(){"
  , "      delete fontLoading[spec];"
  , "      cellCache = {};"
  , "      for (var i = 0; i < cellListeners.length; i++) { try { cellListeners[i](); } catch (e) {} }"
  , "    }, function(){ delete fontLoading[spec]; });"
  , "  }"
  , "  function measureCell(sz, z){"
  , "    var o = fontOpts(sz, z);"
  , "    var key = o.fontFamily + '/' + o.fontSize;"
  , "    if (cellCache[key]) return cellCache[key];"
  , "    var loaded = fontLoaded(o), m;"
  , "    if (!loaded) loadThenRemeasure(o);"
  , "    try {"
  , "      var host = document.createElement('div');"
  -- Roomy on purpose: the probe must hold 80x24 cells at the font it is asked
  -- for, and the caller's zoom can be a step AHEAD of the page's (see zoomOf),
  -- so the host's own box is laid out at the old scale while the glyphs are
  -- already at the new one.  Slack here costs nothing — it is offscreen and
  -- thrown away.
  , "      host.style.cssText = 'position:fixed;left:-10000px;top:0;width:1600px;height:1000px;';"
  , "      document.body.appendChild(host);"
  , "      var t = new Terminal({cols: 80, rows: 24});"
  , "      t.options.fontFamily = o.fontFamily;"
  , "      t.options.fontSize = o.fontSize;"
  , "      t.options.lineHeight = o.lineHeight;"
  , "      t.options.letterSpacing = o.letterSpacing;"
  , "      t.open(host);"
  , "      var s = host.querySelector('.xterm-screen');"
  -- The probe is a real .xterm, so it carries the same counter-zoom the
  -- terminals do and its rect comes back in TERMINAL-local px (= visual px) —
  -- while 'refit' measures the real leaf with clientWidth/clientHeight, which
  -- are PAGE-local.  Dividing by the zoom converts one to the other, so the
  -- grid is floor(page-local box / page-local cell) at every zoom.  Both
  -- operands moved together: at 175% the probe font is 1.75x bigger and its
  -- rect is 1.75x bigger, so the page-local cell comes out roughly constant
  -- and the column count falls only because the pane's page-local box shrank
  -- — which is exactly what zooming in should do.  (The cache key carries the
  -- zoomed size, so each zoom level gets its own entry rather than a stale one.)
  , "      var zz = zoomOf(z);"
  , "      var r = s ? s.getBoundingClientRect() : null;"
  , "      if (r && r.width && r.height) {"
  , "        m = { w: r.width / 80 / zz, h: r.height / 24 / zz };"
  , "        if (loaded) cellCache[key] = m;"
  , "      }"
  , "      t.dispose();"
  , "      document.body.removeChild(host);"
  , "    } catch (e) {}"
  , "    return m;"
  , "  }"
  , "  function cellMetrics(sz, z){ return measureCell(sz, z); }"
  -- Measure once early: if the font has not loaded yet this starts its load
  -- (see measureCell), so the first terminals usually find it ready.
  , "  function warmCell(){ try { measureCell(); } catch (e) {} }"
  , "  if (window.requestAnimationFrame) requestAnimationFrame(warmCell); else warmCell();"
  -- Rebuild every terminal's WebGL glyph atlas and repaint.  The atlas is a
  -- GPU texture shared by all the terminals, and it can go bad WITHOUT a
  -- webglcontextlost event (seen 2026-11-03: every terminal at once drew only
  -- a scattered handful of glyphs, isContextLost() false everywhere), so the
  -- onContextLoss fallback in loadWebgl never fires.  clearTextureAtlas is
  -- cheap (glyphs re-rasterise on demand), so it runs whenever the window
  -- comes back (focus / visible again: after sleep, a GPU-process reset or a
  -- long time in the background) and from the terminal.redraw command.
  -- Harmless on DOM-renderer terminals.
  , "  function redrawAll(){"
  , "    var n = 0;"
  , "    for (var k in byId) {"
  , "      try { var t = byId[k]; t.clearTextureAtlas(); t.refresh(0, t.rows - 1); n++; } catch (e) {}"
  , "    }"
  , "    return n;"
  , "  }"
  , "  window.addEventListener('focus', redrawAll);"
  , "  document.addEventListener('visibilitychange', function(){ if (!document.hidden) redrawAll(); });"
  , "  return { register: register, unregister: unregister, write: write, loadWebgl: loadWebgl, cellMetrics: cellMetrics, onCellChange: onCellChange, fontOpts: fontOpts, setFontSize: setFontSize, applyZoom: applyZoom, redrawAll: redrawAll, byId: byId };"
  , "})();"
  ]

-- | window.LeksahJsaddlePane — the jsaddle-terminal iframe registry, keyed by
-- the sanitised pane key.  register(key, iframe, cb): cb(type, seq, data) is
-- called for the iframe's 'ready'/'results' messages; runBatch(key, json)
-- posts a batch into the iframe.  One page-level 'message' listener does all
-- the routing (iframes identify themselves by key in every message).
jsaddlePaneJs :: Text
jsaddlePaneJs = T.unlines
  [ "window.LeksahJsaddlePane = (function(){"
  , "  var reg = {};"
  -- Re-dispatch a key chord forwarded from an iframe as a synthetic event on
  -- the host document, so the global keymap listener (keymapWidget) sees it.
  -- keyCode isn't settable via the constructor, so shadow it (and `which`) with
  -- an own getter — keymapWidget reads event.keyCode.
  , "  function redispatchKey(d){"
  , "    var ev = new KeyboardEvent(d.kind, { bubbles: true, cancelable: true,"
  , "      key: d.key, code: d.code, ctrlKey: d.ctrl, shiftKey: d.shift,"
  , "      altKey: d.alt, metaKey: d.meta });"
  , "    try { Object.defineProperty(ev, 'keyCode', { get: function(){ return d.keyCode; } });"
  , "          Object.defineProperty(ev, 'which',   { get: function(){ return d.keyCode; } }); } catch(_){}"
  , "    document.dispatchEvent(ev);"
  , "  }"
  , "  window.addEventListener('message', function(e){"
  , "    var d = e.data;"
  , "    if (!d || !d.leksahJsaddle) return;"
  , "    if (d.type === 'key') { redispatchKey(d); return; }"
  , "    var r = reg[d.leksahJsaddle];"
  , "    if (r && r.cb) r.cb(d.type || '', d.seq || 0, d.data || '');"
  , "  });"
  , "  return {"
  , "    register: function(key, iframe, cb){ reg[key] = { iframe: iframe, cb: cb }; },"
  , "    unregister: function(key){ delete reg[key]; },"
  , "    runBatch: function(key, json){"
  , "      var r = reg[key];"
  , "      if (r && r.iframe && r.iframe.contentWindow)"
  , "        r.iframe.contentWindow.postMessage({leksahJsaddleBatch: key, batch: json}, '*');"
  , "    },"
  -- Give the pane's iframe keyboard focus when its pane is activated
  -- (⌘-nav, flipper, tab select).  Skip when it already holds focus (the
  -- iframe element IS document.activeElement) so a click INSIDE the app
  -- isn't yanked back to the frame root.
  , "    focus: function(key){"
  , "      var r = reg[key];"
  , "      if (r && r.iframe && r.iframe.contentWindow && document.activeElement !== r.iframe)"
  , "        r.iframe.contentWindow.focus();"
  , "    }"
  , "  };"
  , "})();"
  ]

-- | Defines @window.LeksahDividerDrag.arm(el, vert, cellPx)@: drag-to-resize
-- for a CC pane divider.  On mousedown the inner 1px line ghosts along with
-- the pointer (pure JS — smooth); on mouseup the travelled distance is
-- rounded to whole cells and passed to the divider's @__leksahResize@
-- callback (set from Haskell), which runs @resize-pane@ over the control
-- channel.  The layout-change notification then re-renders the panes at
-- their new rectangles, snapping the ghost to the grid.
dividerDragJs :: Text
dividerDragJs = T.unlines
  [ "window.LeksahDividerDrag = { arm: function(el, vert, cellPx){"
  , "  el.addEventListener('mousedown', function(e){"
  , "    if (e.button !== 0) return;"
  , "    e.preventDefault(); e.stopPropagation();"
  , "    var start = vert ? e.clientX : e.clientY;"
  , "    var line = el.firstChild;"
  , "    el.classList.add('dragging');"
  -- A drag tracks mousemove on the parent document, but the cursor crosses
  -- adjacent panes — and a tunnel iframe would swallow those events (they go
  -- to ITS document, not ours), freezing the drag.  Make every iframe
  -- click-through for the duration; restored on mouseup.
  , "    var iframes = document.querySelectorAll('.terminal-cc-iframe, .browser-frame');"
  , "    iframes.forEach(function(f){ f.style.pointerEvents = 'none'; });"
  , "    function mv(e2){"
  , "      var d = (vert ? e2.clientX : e2.clientY) - start;"
  , "      var dl = window.leksahLocal(d);"
  , "      if (line) line.style.transform = vert ? ('translateX('+dl+'px)') : ('translateY('+dl+'px)');"
  , "    }"
  , "    function up(e2){"
  , "      document.removeEventListener('mousemove', mv);"
  , "      document.removeEventListener('mouseup', up);"
  , "      iframes.forEach(function(f){ f.style.pointerEvents = ''; });"
  , "      el.classList.remove('dragging');"
  , "      if (line) line.style.transform = '';"
  -- cellPx comes from 'cellMetrics', which is LOCAL, so the VISUAL pointer
  -- delta has to be converted before it can be divided into cells — otherwise
  -- one dragged cell moves the pane by zoom-many at any zoom but 100%.
  , "      var cells = Math.round(window.leksahLocal("
  , "                    (vert ? e2.clientX : e2.clientY) - start) / cellPx);"
  , "      if (cells !== 0 && el.__leksahResize) el.__leksahResize(cells);"
  , "    }"
  , "    document.addEventListener('mousemove', mv);"
  , "    document.addEventListener('mouseup', up);"
  , "  });"
  , "} };"
  ]

-- | Defines @window.LeksahPaneDrag.arm(root)@: HTML5 drag-and-drop for the
-- Terminals tree — drag a pane row (@[data-pane-src]@ = @\"host|paneId\"@) onto
-- a window row (@[data-win-dst]@ = @\"host|session|widx\"@) to move the pane
-- into that window.  Listeners are delegated on @root@ (the @.terminals@
-- container) so they survive reflex re-rendering the rows.  A drop is only
-- allowed within the SAME host (you can't relocate a pane's process across an
-- ssh boundary), which is why the whole gesture — including the synchronous
-- @preventDefault@ on @dragover@ that HTML5 DnD needs to permit a drop (jsaddle
-- dispatches Haskell handlers async, too late for that) — runs here in JS; only
-- the final move is called back to Haskell via @root.__leksahMovePane@.
paneDragJs :: Text
paneDragJs = T.unlines
  [ "window.LeksahPaneDrag = { arm: function(root){"
  , "  if (!root || root.__leksahPaneDragArmed) return;"
  , "  root.__leksahPaneDragArmed = true;"
  , "  var dragSrc = null, dropEl = null;"
  , "  function hostOf(spec){ return spec ? spec.split('|')[0] : null; }"
  , "  function clearDrop(){ if (dropEl) { dropEl.classList.remove('drop-target'); dropEl = null; } }"
  , "  root.addEventListener('dragstart', function(e){"
  , "    var src = e.target && e.target.closest && e.target.closest('[data-pane-src]');"
  , "    if (!src) { dragSrc = null; return; }"
  , "    dragSrc = src.getAttribute('data-pane-src');"
  , "    if (e.dataTransfer) { e.dataTransfer.effectAllowed = 'move';"
  , "      try { e.dataTransfer.setData('text/plain', dragSrc); } catch(_){} }"
  , "    src.classList.add('tdrag-src');"
  , "  });"
  , "  root.addEventListener('dragend', function(e){"
  , "    var src = e.target && e.target.closest && e.target.closest('[data-pane-src]');"
  , "    if (src) src.classList.remove('tdrag-src');"
  , "    dragSrc = null; clearDrop();"
  , "  });"
  , "  root.addEventListener('dragover', function(e){"
  , "    if (!dragSrc) return;"
  , "    var dst = e.target && e.target.closest && e.target.closest('[data-win-dst]');"
  , "    if (!dst || hostOf(dst.getAttribute('data-win-dst')) !== hostOf(dragSrc)) { clearDrop(); return; }"
  , "    e.preventDefault();"                       -- MUST be sync → allows the drop
  , "    if (e.dataTransfer) e.dataTransfer.dropEffect = 'move';"
  , "    if (dropEl !== dst) { clearDrop(); dropEl = dst; dst.classList.add('drop-target'); }"
  , "  });"
  , "  root.addEventListener('dragleave', function(e){"
  , "    var dst = e.target && e.target.closest && e.target.closest('[data-win-dst]');"
  , "    if (dst && dst === dropEl && !(e.relatedTarget && dst.contains(e.relatedTarget))) clearDrop();"
  , "  });"
  , "  root.addEventListener('drop', function(e){"
  , "    if (!dragSrc) return;"
  , "    var dst = e.target && e.target.closest && e.target.closest('[data-win-dst]');"
  , "    if (!dst) { clearDrop(); return; }"
  , "    var dstSpec = dst.getAttribute('data-win-dst');"
  , "    if (hostOf(dstSpec) !== hostOf(dragSrc)) { clearDrop(); return; }"
  , "    e.preventDefault();"
  , "    var src = dragSrc; clearDrop();"
  , "    if (root.__leksahMovePane) root.__leksahMovePane(src, dstSpec);"
  , "  });"
  , "} };"
  ]

-- | The ⌘-drag pane move (Ctrl off-mac).  A ⌘+mousedown on a split-tree pane
-- (@.terminal-cc-leaf[data-leaf]@), a draggable plain wide0 tab's BODY, or that
-- tab's BUTTON in the row (the handle for a tab whose body is off screen) arms a
-- gesture that ENGAGES after 5px of movement — a stationary ⌘-click keeps its
-- existing meaning (OSC links, editor go-to).  Engaged, a fixed
-- @.leksah-drag-shadow@ previews the drop: over an LW container it animates to
-- the candidate split (the same algorithm as 'pickDropTarget' in
-- IDE.Web.SplitLayout — the commit RECOMPUTES there from the raw pointer, this
-- copy is preview-only); over the wide0 tab row it peeks the hovered tab
-- (shown, not activated — @leksahLeafPeek@); over the dragged pane itself or
-- anywhere invalid it parks on the SOURCE pane ("release here and nothing
-- changes" — and static, so no transition lag on every mousemove).  All
-- tracking is pure JS (jsaddle dispatches async — a 60fps loop can never
-- round-trip); Haskell hears ONE call, @leksahLeafDrop(json)@, on release or
-- Escape.  Geometry comes from @window.__leksahLwGeom@ (published per window
-- by TerminalCC) and @window.__leksahLeafDragTabs@ (the draggable plain-tab
-- show-keys).  Native browser panes are made click-through for the duration
-- via a @{drag:bool}@ post on the leksahBrowserFrame message handler.
--
-- One kind of target the pointer alone cannot express: the individual tmux
-- panes of a multi-pane window ('tmuxCands').  A leksah leaf is one whole tmux
-- window, so 'pickDropTarget' can only ever name the leaf; the panes inside it
-- are found here from their @.terminal-cc-hl[data-pane]@ marker boxes and, when
-- one wins, ride along in the payload as @tleaf@/@tpane@/@tv@/@tafter@ — a
-- 'TmuxTarget' the commit side VALIDATES against the live model and otherwise
-- ignores, falling back to the leaf-level recompute.  The leaf's own four edges
-- stay in the pool, so the full-size join is still reachable, and the shadow is
-- the honest description of which of the two the release will do.
--
-- Two things a mouse gesture built on mousemove/mouseup has to defend itself
-- against, both of which cost the user the gesture ENTIRELY and were how the
-- editor panes came to look undraggable, along with the retargeting 'track'
-- defends against.  A native HTML5 drag (an editor with
-- text drag-and-drop on, any selection under the pointer) takes the mouse away:
-- no more mousemove, never a mouseup.  So a tracked move calls
-- @preventDefault@ from the very first pixel — before the engage threshold,
-- which is precisely the window WebKit would start its drag in — and a
-- @dragstart@ that gets through anyway is refused.  And whenever the mouseup
-- goes missing regardless, the arming state must not survive: a leftover @st@
-- made every LATER ⌘-drag a silent no-op, so window blur and the next
-- ⌘+mousedown both 'cancel' it.
leafDragJs :: Text
leafDragJs = T.unlines
  [ "(function(){"
  , "  var MOD = (navigator.platform||'').toUpperCase().indexOf('MAC') >= 0 ? 'metaKey' : 'ctrlKey';"
  , "  var st = null;"
  -- Every caller hands this a VISUAL rect (getBoundingClientRect, or a
  -- candidate computed from one), but style.left/top/width/height are LOCAL
  -- lengths.  Converting here covers srcBox, the tab-row peek, the split
  -- candidate and the wide0 whole-area candidate in one place.
  , "  function shadowTo(x,y,w,h){ var s = st.shadow.style, z = window.leksahZoom();"
  , "    s.left = (x/z)+'px'; s.top = (y/z)+'px';"
  , "    s.width = (w/z)+'px'; s.height = (h/z)+'px'; }"
  -- "Nothing will change if released here": park the shadow ON the source
  -- pane (static — a mouse-following box restarts its transition every move
  -- and lags).  A detached source element measures 0×0: leave the shadow be.
  , "  function srcBox(){"
  , "    var r = st.srcEl && st.srcEl.getBoundingClientRect();"
  , "    if (r && (r.width > 2 || r.height > 2)) shadowTo(r.left, r.top, r.width, r.height); }"
  , "  function clearPeekHl(){ if (!st) return;"
  , "    if (st.peekTimer){ clearTimeout(st.peekTimer); st.peekTimer = null; }"
  , "    if (st.peekEl){ st.peekEl.classList.remove('leksah-drag-peek'); st.peekEl = null; } }"
  , "  function dist(px,py,mx,my){ var dx=px-mx, dy=py-my; return dx*dx+dy*dy; }"
  -- Deterministic tie order: lexicographic (path, orient==V, after), matching
  -- pickDropTarget's specKey.
  , "  function cmpSpec(a,b){"
  , "    for (var i=0; i<Math.max(a.p.length,b.p.length); i++){"
  , "      var av = i<a.p.length ? a.p[i] : -1, bv = i<b.p.length ? b.p[i] : -1;"
  , "      if (av!==bv) return av-bv; }"
  , "    if (a.v!==b.v) return a.v?1:-1;"
  , "    if (a.after!==b.after) return a.after?1:-1;"
  , "    return 0; }"
  , "  function halves(c){"
  , "    return [ {v:false, after:false, rect:[c.x,c.y,c.w/2,c.h]}"
  , "           , {v:false, after:true,  rect:[c.x+c.w/2,c.y,c.w/2,c.h]}"
  , "           , {v:true,  after:false, rect:[c.x,c.y,c.w,c.h/2]}"
  , "           , {v:true,  after:true,  rect:[c.x,c.y+c.h/2,c.w,c.h/2]} ]; }"
  , "  function leafPathOf(subs, lid){"
  , "    for (var i=0; i<subs.length; i++) if (subs[i].leaf===lid) return subs[i].p;"
  , "    return null; }"
  -- The tmux panes of the multi-pane window under the pointer, as EXTRA
  -- candidate rects (container-relative): each is a target in its own right,
  -- alongside its leaf's four edges and its ancestors'.  Their marker boxes
  -- are the pane's true visual box (renderHlSegments) — the same geometry the
  -- mousedown hit-test picks the dragged pane out of.  A pane's OWN halves are
  -- never offered to itself; a whole-leaf drag never reaches here for its own
  -- leaf (pickTarget bails on the excluded leaf before extras are added).
  , "  function tmuxCands(el, subs, cr, px, py, src){"
  , "    var leaf = el && el.closest && el.closest('.terminal-cc-leaf[data-leaf]');"
  , "    if (!leaf) return [];"
  , "    var hls = leaf.querySelectorAll('.terminal-cc-hl[data-pane]');"
  , "    if (hls.length < 2) return [];"
  , "    var lid = parseInt(leaf.getAttribute('data-leaf'),10);"
  , "    var lp = leafPathOf(subs, lid);"
  , "    if (lp === null) return [];"
  , "    var out = [];"
  , "    for (var i=0; i<hls.length; i++){"
  , "      var pid = hls[i].getAttribute('data-pane');"
  , "      if (src.srcKind==='tmux' && pid===src.srcPane) continue;"
  , "      var r = hls[i].getBoundingClientRect();"
  , "      var x = r.left-cr.left, y = r.top-cr.top;"
  , "      if (px<x || px>x+r.width || py<y || py>y+r.height) continue;"
  , "      out.push({p:lp.concat([i]), tp:{leaf:lid, pane:pid},"
  , "                x:x, y:y, w:r.width, h:r.height}); }"
  , "    return out; }"
  -- Over the leaf being dragged there is no split to offer — releasing there
  -- must mean "nothing changes".  It still gets SCORED, though: the answer is
  -- flagged @excluded@ and carries the winning distance, so a caller weighing
  -- another candidate (the wide0 centre) can only take it by genuinely being
  -- nearer than the pane's own halves.  Returning a bare null instead let that
  -- candidate win the source pane's whole area, and a drag released where it
  -- started would pop the pane out instead of doing nothing.
  , "  function pickTarget(subs, cw, ch, px, py, excl, extra){"
  , "    var containing = [], hitExcl = false;"
  , "    for (var i=0; i<subs.length; i++){ var s=subs[i];"
  , "      var x=s.x*cw, y=s.y*ch, w=s.w*cw, h=s.h*ch;"
  , "      if (px>=x && px<=x+w && py>=y && py<=y+h){"
  , "        if (excl!==null && s.leaf!==null && s.leaf===excl) hitExcl = true;"
  , "        containing.push({p:s.p, x:x, y:y, w:w, h:h, tp:null}); } }"
  , "    if (!containing.length) return null;"
  , "    (extra||[]).forEach(function(c){ containing.push(c); });"
  , "    var cands = [];"
  -- Score = distance to the CENTRE of the half the pane would occupy
  -- (mirrors pickDropTarget).
  , "    containing.forEach(function(c){"
  , "      halves(c).forEach(function(k){"
  , "        cands.push({d:dist(px,py,k.rect[0]+k.rect[2]/2,k.rect[1]+k.rect[3]/2),"
  , "                    p:c.p, v:k.v, after:k.after, rect:k.rect, tp:c.tp});"
  , "      });"
  , "    });"
  , "    var best = Infinity;"
  , "    cands.forEach(function(c){ if (c.d < best) best = c.d; });"
  , "    var ties = cands.filter(function(c){ return Math.sqrt(c.d) <= Math.sqrt(best)+0.5; });"
  , "    ties.sort(cmpSpec);"
  , "    if (hitExcl) return {excluded:true, d:best};"
  , "    return ties[Math.abs(Math.floor(px)+Math.floor(py)) % ties.length]; }"
  , "  function setBrowserDrag(on){"
  , "    try { if (window.webkit && window.webkit.messageHandlers"
  , "              && window.webkit.messageHandlers.leksahBrowserFrame)"
  , "      window.webkit.messageHandlers.leksahBrowserFrame.postMessage({drag:on}); } catch(_){} }"
  -- Where this window's viewport sits on screen, learned from any real mouse
  -- event: screenX/screenY are the pointer in SCREEN coordinates, clientX/Y the
  -- same point in ours, so the difference IS the origin.  (window.screenX is
  -- useless here — jsaddle-wkwebview's WKWebView reports 0 for every window.)
  -- __leksahOriginSample keeps the raw pair so the assumption stays checkable.
  , "  function recOrigin(e){"
  -- On macOS the native side pushes this on attach and on every move/resize
  -- (leksah_publish_origin), which is always current and needs no visit; this
  -- inference is the fallback for the front ends that have no such hook.
  , "    if (window.__leksahOriginNative) return;"
  , "    if (typeof e.screenX !== 'number') return;"
  , "    window.__leksahOriginSample = [e.screenX, e.screenY, e.clientX, e.clientY];"
  , "    if (e.screenX === 0 && e.screenY === 0) return;"
  , "    window.__leksahOrigin = [e.screenX - e.clientX, e.screenY - e.clientY]; }"
  -- Every mouse event that carries screen coordinates, because a window the
  -- pointer has never visited cannot place itself and so cannot be a drop
  -- target.  Hovering is NOT enough: macOS does not deliver mouse-moved to a
  -- non-key window's WKWebView, so an unfocused window hears nothing until it
  -- is clicked.  (The real fix is the native publish — see the WindowId frame
  -- in "IDE.Web.Model"; this widens the net meanwhile.)
  , "  ['mousemove','mousedown','mouseup','click','mouseover','wheel',"
  , "   'contextmenu','dblclick'].forEach(function(t){"
  , "    document.addEventListener(t, recOrigin, true); });"
  -- The drop candidate at a point in OUR viewport, for a drag whose source is
  -- described by `src`.  Shared by the local track (below) and the preview a
  -- FOREIGN window's drag asks us to draw: same geometry, same tie-breaks, so
  -- the shadow means the same thing wherever it is drawn.
  -- The wide0 (editor\/terminal) area, as a rect, WITHOUT needing anything to
  -- be in it.  This is what makes a window with NO tabs a drop target at all —
  -- there is no element in that grid area to hit-test against.
  --
  -- Measured from '.wide0-anchor', an empty click-through box stretched over
  -- the whole wide0 grid cell for exactly this purpose (see layoutCss).  It
  -- used to measure the '.tab-buttons.area-wide0' strip instead, on the belief
  -- that the strip is always there — it is NOT: tabsWidget builds one strip per
  -- grid area PRESENT in the visible-tab map, so a window with no wide0 tab has
  -- no strip, wide0AreaRect returned null, and a brand-new empty window (the
  -- one case this exists for) could not be dropped on.
  --
  -- The tab strip, when there is one, is excluded: the top of the area is the
  -- strip's bottom edge, since a drop ON the strip is the tab-row target, not
  -- this one.
  , "  function wide0AreaRect(){"
  , "    var a = document.querySelector('.wide0-anchor');"
  , "    if (!a) return null;"
  , "    var r = a.getBoundingClientRect();"
  , "    if (r.width <= 0 || r.height <= 0) return null;"
  , "    var top = r.top;"
  , "    var row = document.querySelector('.tab-buttons.area-wide0');"
  , "    if (row){ var rr = row.getBoundingClientRect();"
  , "      if (rr.height > 0 && rr.bottom > top && rr.bottom < r.bottom) top = rr.bottom; }"
  , "    return {x:r.left, y:top, w:r.width, h:Math.max(0, r.bottom - top)}; }"
  -- The editor area's own CENTRE, as one more candidate in the same
  -- nearest-centre contest the split halves are scored by: aim at the middle of
  -- wide0 and the pane becomes a leksah window of its OWN (a new tab here)
  -- rather than a split of whatever is under the pointer.  "A window of its
  -- own" is a destination like any other, so it competes like one.
  --
  -- Null unless the pointer is actually inside the area, so it can never win a
  -- contest it isn't part of.  The region it takes is the set of points nearer
  -- the area's centre than to any half-centre — about w\/4 × h\/4 in the middle
  -- for a whole-area split, and smaller where a deep split puts leaf halves
  -- closer; the four half-centres are at ±w\/4 \/ ±h\/4, so their bisectors with
  -- the centre sit at ±w\/8 \/ ±h\/8.
  , "  function wide0Cand(cx, cy){"
  , "    var a = wide0AreaRect();"
  , "    if (!a || a.w <= 0 || a.h <= 0) return null;"
  , "    if (cx < a.x || cx > a.x + a.w || cy < a.y || cy > a.y + a.h) return null;"
  , "    return {d: dist(cx, cy, a.x + a.w/2, a.y + a.h/2),"
  , "            dst: {kind:'window'}, rect: [a.x, a.y, a.w, a.h]}; }"
  -- Both scores are squared distances between two points of the SAME viewport
  -- (pickTarget works container-relative, which is a pure translation), so they
  -- compare directly.  Ties go to the split, which is the finer-grained answer.
  , "  function beatsPick(w0, pick){ return w0 && (!pick || w0.d < pick.d); }"
  , "  function pickAt(cx, cy, src){"
  , "    var t = document.elementFromPoint(cx, cy);"
  , "    if (!t || !t.closest) return null;"
  -- This window's tab row: a window (tab) of its own, as in the local track.
  , "    var strip = t.closest('.tab-buttons.area-wide0');"
  , "    if (strip){ var sr = strip.getBoundingClientRect();"
  , "      return {dst:{kind:'window'}, rect:[sr.left, sr.top, sr.width, sr.height]}; }"
  , "    var cc = t.closest('.terminal-cc[data-lw]');"
  -- No leksah window under the pointer, but still inside the editor area: the
  -- whole area is the target and the drop opens the pane as a NEW tab here.
  -- Only reachable from the cross-window preview (the local 'track' keeps its
  -- own logic), which is the case that matters: an empty window.
  , "    if (!cc){"
  , "      var a = wide0AreaRect();"
  , "      if (!a || a.h <= 0) return null;"
  , "      if (cx < a.x || cx > a.x + a.w || cy < a.y || cy > a.y + a.h) return null;"
  , "      return {dst:{kind:'window'}, rect:[a.x, a.y, a.w, a.h]}; }"
  , "    var lw = cc.getAttribute('data-lw');"
  , "    var geom = (window.__leksahLwGeom||{})[lw];"
  , "    if (!geom || !geom.subs) return null;"
  , "    var cr = cc.getBoundingClientRect();"
  , "    var px = cx - cr.left, py = cy - cr.top;"
  , "    var excl = (src.srcKind==='pane' && lw===src.srcLw) ? src.srcLeaf : null;"
  , "    var pick = pickTarget(geom.subs, cr.width, cr.height, px, py, excl,"
  , "                          tmuxCands(t, geom.subs, cr, px, py, src));"
  , "    var w0 = wide0Cand(cx, cy);"
  , "    if (beatsPick(w0, pick)) return {dst: w0.dst, rect: w0.rect};"
  , "    if (!pick || pick.excluded) return null;"
  , "    var dst = {kind:'pane', lw:lw, px:px, py:py, cw:cr.width, ch:cr.height};"
  , "    if (pick.tp){ dst.tleaf = pick.tp.leaf; dst.tpane = pick.tp.pane;"
  , "                  dst.tv = pick.v; dst.tafter = pick.after; }"
  , "    return {dst: dst, rect: [cr.left+pick.rect[0], cr.top+pick.rect[1],"
  , "                             pick.rect[2], pick.rect[3]]}; }"
  -- THE OTHER SIDE of a cross-window move.  A drag is captured by the window it
  -- started in, so this window sees no mouse events at all; the owner publishes
  -- the pointer (screen coords) through the shared model and every other window
  -- is handed it here.  We answer for ourselves: convert to our viewport, pick
  -- our own candidate, draw our own shadow, report it back.  Nothing is
  -- broadcast — each window evaluates this in its OWN jsaddle context.
  , "  var pvShadow = null, pvDst = null;"
  , "  window.leksahDragPreview = function(json){"
  , "    var m; try { m = JSON.parse(json); } catch(_) { return; }"
  , "    if (!m || m.owner === window.leksahWindowId) return;"
  -- Out-of-order delivery is normal here; anything not newer than the last
  -- message from this owner is a straggler and must be ignored, or it redraws
  -- a preview the release already tore down.
  , "    var seen = (window.__leksahDragSeen = window.__leksahDragSeen || {});"
  , "    if (seen[m.owner] && m.seq <= seen[m.owner]) return;"
  , "    seen[m.owner] = m.seq;"
  , "    if (m.end) return window.leksahDragPreviewEnd();"
  , "    var o = window.__leksahOrigin;"
  , "    if (!o) return window.leksahDragPreviewEnd();"
  , "    var cx = m.x - o[0], cy = m.y - o[1];"
  , "    if (cx < 0 || cy < 0 || cx > window.innerWidth || cy > window.innerHeight)"
  , "      return window.leksahDragPreviewEnd();"
  , "    var sj = m.src || {};"
  , "    var p = pickAt(cx, cy, {srcKind:sj.kind, srcLw:sj.lw,"
  , "                            srcLeaf:sj.leaf, srcPane:sj.pane});"
  -- The release carries the final pointer position, so the target is computed
  -- from THAT rather than from whatever the last preview left behind: a move
  -- overtaken by its own release is dropped as stale (above), and a commit
  -- that leaned on it would silently do nothing.
  , "    if (m.release){"
  , "      window.leksahDragPreviewEnd();"
  , "      if (!p || !window.leksahLeafDrop) return;"
  , "      var srcOut = (sj.kind==='tmux') ? {lw:sj.lw, leaf:sj.leaf, pane:sj.pane}"
  , "                 : (sj.kind==='pane') ? {lw:sj.lw, leaf:sj.leaf}"
  , "                 : {tab:sj.tab};"
  , "      window.leksahLeafDrop(JSON.stringify({src:srcOut, dst:p.dst}));"
  , "      return; }"
  , "    if (!p) return window.leksahDragPreviewEnd();"
  , "    if (!pvShadow){ pvShadow = document.createElement('div');"
  , "      pvShadow.className = 'leksah-drag-shadow';"
  , "      document.body.appendChild(pvShadow); }"
  -- Same VISUAL→LOCAL conversion 'shadowTo' does for the owner's own shadow:
  -- 'pickAt' measures with getBoundingClientRect, these are CSS lengths.  (This
  -- window's zoom, not the dragging window's — each window draws its own
  -- preview in its own geometry, which is the whole point of this path, so two
  -- windows at different zoom levels each get it right.)
  , "    var s2 = pvShadow.style, pz = window.leksahZoom();"
  , "    s2.left = (p.rect[0]/pz)+'px'; s2.top = (p.rect[1]/pz)+'px';"
  , "    s2.width = (p.rect[2]/pz)+'px'; s2.height = (p.rect[3]/pz)+'px';"
  -- Unfocused windows hide the active-pane mark (terminalCss
  -- ".leksah.window-unfocused"); a move aimed here is exactly the exception.
  , "    var root = document.querySelector('.leksah');"
  , "    if (root) root.classList.add('leksah-drop-target');"
  , "    pvDst = JSON.stringify(p.dst); };"
  , "  window.leksahDragPreviewEnd = function(){"
  , "    if (pvShadow && pvShadow.parentNode) pvShadow.parentNode.removeChild(pvShadow);"
  , "    pvShadow = null;"
  , "    var root = document.querySelector('.leksah');"
  , "    if (root) root.classList.remove('leksah-drop-target');"
  , "    pvDst = null; };"
  -- Publish the pointer while it is over ANOTHER window (and once, empty, when
  -- it comes back).  Throttled: this crosses a cell write and one reflex frame
  -- per window, and the shadow it moves is a discrete candidate rect with its
  -- own 0.12s transition — 30Hz is far more than it can show.
  -- One message, stamped with a per-window sequence number: each of these is
  -- its own jsaddle callback and those do NOT arrive in call order, so the
  -- receiver needs to be able to recognise a straggler.
  , "  function pubSend(m){"
  , "    m.owner = window.leksahWindowId;"
  , "    m.seq = (window.__leksahPubSeq = (window.__leksahPubSeq || 0) + 1);"
  , "    if (window.leksahLeafDragMove)"
  , "      window.leksahLeafDragMove(JSON.stringify(m)); }"
  , "  function publishMove(e){"
  , "    if (!e){ if (st && st.published){ st.published = false;"
  , "        pubSend({end:true}); }"
  , "      return; }"
  , "    var now = Date.now();"
  , "    if (st.pubAt && now - st.pubAt < 33) return;"
  , "    var o = window.__leksahOrigin;"
  , "    var sx = (e.screenX || e.screenY) ? e.screenX : (o ? o[0]+e.clientX : null);"
  , "    var sy = (e.screenX || e.screenY) ? e.screenY : (o ? o[1]+e.clientY : null);"
  , "    if (sx === null || sy === null) return;"
  , "    st.pubAt = now; st.published = true;"
  , "    var src = (st.srcKind==='tmux')"
  , "      ? {kind:'tmux', lw:st.srcLw, leaf:st.srcLeaf, pane:st.srcPane}"
  , "      : (st.srcKind==='pane') ? {kind:'pane', lw:st.srcLw, leaf:st.srcLeaf}"
  , "      : {kind:'tab', tab:st.srcTab};"
  , "    st.pubSrc = src; st.pubX = sx; st.pubY = sy;"
  , "    pubSend({src:src, x:sx, y:sy}); }"
  , "  function swallow(e){ e.preventDefault(); e.stopPropagation(); }"
  , "  function engage(e){"
  , "    st.engaged = true;"
  , "    var root = document.querySelector('.leksah');"
  , "    if (root) root.classList.add('leksah-pane-dragging');"
  -- Browser-pane iframes too: the showcase drag crosses them, and an iframe
  -- eats mousemove for its own document, freezing the tracking loop.
  , "    st.iframes = Array.prototype.slice.call(document.querySelectorAll('.terminal-cc-iframe, .browser-frame'));"
  , "    st.iframes.forEach(function(f){ f.style.pointerEvents = 'none'; });"
  , "    setBrowserDrag(true);"
  , "    try { window.getSelection && window.getSelection().removeAllRanges(); } catch(_){}"
  , "    var sh = document.createElement('div');"
  , "    sh.className = 'leksah-drag-shadow';"
  , "    st.shadow = sh;"
  -- First paint highlights the pane being dragged; the transitions animate
  -- away from it on the next tracked move.
  , "    var r = st.srcEl.getBoundingClientRect();"
  , "    shadowTo(r.left, r.top, r.width, r.height);"
  , "    document.body.appendChild(sh);"
  , "    document.addEventListener('click', swallow, true);"
  , "    if (window.leksahLeafDragStart) window.leksahLeafDragStart();"
  , "  }"
  -- Nothing draggable under the pointer.  Inside the editor area that still
  -- means something — "a window of its own, here" — which is how an EMPTY
  -- wide0 is reachable at all, and is what a foreign window already answers
  -- for the same point ('pickAt').  Outside it, park on the source.
  , "  function noTarget(e){"
  , "    var w0 = wide0Cand(e.clientX, e.clientY);"
  , "    if (w0){ shadowTo(w0.rect[0], w0.rect[1], w0.rect[2], w0.rect[3]);"
  , "             st.lastDst = {kind:'window'}; return; }"
  , "    srcBox(); st.lastDst = {kind:'none'}; }"
  -- A REMOTE tab's own panes (src kind 'rtmux'): it has no leksah-window
  -- geometry, and its panes live on another machine's tmux server, so the only
  -- moves are among the tab's own panes — the same per-pane halves as
  -- 'tmuxCands', committed by the tab itself (TerminalCC registers
  -- __leksahRemoteDrop[lw]) as a move-pane over its control connection.
  -- Anywhere else parks the shadow on the source: releasing there is a no-op.
  , "  function trackRemote(e){"
  , "    var t = document.elementFromPoint(e.clientX, e.clientY);"
  , "    var cc = t && t.closest && t.closest('.terminal-cc[data-lw]');"
  , "    var cands = [];"
  , "    if (cc && cc.getAttribute('data-lw') === st.srcLw){"
  , "      var cr = cc.getBoundingClientRect();"
  , "      cands = tmuxCands(t, [{p:[], leaf:st.srcLeaf}], cr,"
  , "                        e.clientX - cr.left, e.clientY - cr.top,"
  , "                        {srcKind:'tmux', srcPane:st.srcPane}); }"
  , "    var best = null;"
  , "    cands.forEach(function(c){ halves(c).forEach(function(k){"
  , "      var d = dist(e.clientX - cr.left, e.clientY - cr.top,"
  , "                   k.rect[0]+k.rect[2]/2, k.rect[1]+k.rect[3]/2);"
  , "      if (!best || d < best.d) best = {d:d, k:k, pane:c.tp.pane}; }); });"
  , "    if (!best){ srcBox(); st.lastDst = {kind:'none'}; return; }"
  , "    shadowTo(cr.left+best.k.rect[0], cr.top+best.k.rect[1], best.k.rect[2], best.k.rect[3]);"
  , "    st.lastDst = {kind:'rpane', pane:best.pane, v:best.k.v, after:best.k.after}; }"
  -- A tmux pane over a window on ANOTHER tmux server will land NESTED (its
  -- own client, its pane staying on its machine): the shadow says so.
  , "  function setNest(on){ if (st && st.shadow) st.shadow.classList.toggle('leksah-drag-nest', !!on); }"
  , "  function track(e){"
  , "    setNest(false);"
  , "    if (st.srcKind==='rtmux') return trackRemote(e);"
  -- What is under the POINTER, not what the event calls its target.  An editor
  -- runs its own pointer monitor for drag-select and takes pointer capture with
  -- it, which retargets every mousemove of the drag back to the editor: e.target
  -- then swears the pointer never left the source pane, so the tab row never
  -- peeked and no other window was reachable — while dropping INSIDE the source
  -- window still worked, because that lookup lands on the same container either
  -- way.  Terminals never do this, which is why only editor panes were stuck.
  -- The shadow is pointer-events:none, so the hit test can never return it.
  -- Outside our own viewport the pointer is over ANOTHER OS window (or the
  -- desktop).  Park our shadow on the source — the preview belongs to whoever
  -- the pointer is over, and it draws its own — and publish the pointer so
  -- that window can answer.  'foreign' as the destination means "ask the
  -- window that reported a candidate", resolved at the commit.
  , "    if (e.clientX < 0 || e.clientY < 0"
  , "        || e.clientX > window.innerWidth || e.clientY > window.innerHeight){"
  , "      if (st.srcKind==='treepane'){ clearPeekHl(); srcBox(); st.lastDst = {kind:'none'}; return; }"
  , "      clearPeekHl(); srcBox(); st.lastDst = {kind:'foreign'};"
  , "      publishMove(e); return; }"
  , "    publishMove(null);"
  , "    var t = document.elementFromPoint(e.clientX, e.clientY) || e.target;"
  , "    if (!t || !t.closest) { srcBox(); st.lastDst = {kind:'none'}; return; }"
  -- The Tmux tree: hovering a window or pane row brings up the leksah window
  -- showing it (as hovering its tab does).  A WINDOW row is also a drop target
  -- for a drag that started in the tree: the tmux pane moves into that tmux
  -- window (same host only) — the tree's long-standing pane move.
  , "    var trow = t.closest('.terminals [data-win-dst], .terminals [data-pane-src]');"
  , "    if (trow){"
  , "      var rows = window.__leksahTmuxRows || {panes:{}, wins:{}};"
  , "      var ws = trow.getAttribute('data-win-dst'), ps = trow.getAttribute('data-pane-src');"
  , "      var plw = ws ? rows.wins[ws] : (rows.panes[ps] || {}).lw;"
  , "      if (st.peekEl !== trow){ clearPeekHl();"
  , "        st.peekEl = trow; trow.classList.add('leksah-drag-peek');"
  , "        if (plw){ var pkey = 'LeksahWinKey \"' + plw + '\"';"
  , "          st.peekTimer = setTimeout(function(){"
  , "            if (window.leksahLeafPeek) window.leksahLeafPeek(pkey); }, 150); } }"
  , "      if (ws && st.srcSpec && ws.split('|')[0] === st.srcSpec.split('|')[0]){"
  , "        var wr = trow.getBoundingClientRect();"
  , "        shadowTo(wr.left, wr.top, wr.width, wr.height);"
  , "        st.lastDst = {kind:'treewin', spec: ws};"
  , "      } else { srcBox(); st.lastDst = {kind:'none'}; }"
  , "      return; }"
  -- A pane no leksah window shows can only go to a tree window row.
  , "    if (st.srcKind==='treepane'){ clearPeekHl(); srcBox(); st.lastDst = {kind:'none'}; return; }"
  -- The wide0 tab ROW, anywhere on it: a drop there makes the pane a window
  -- (tab) of its own.  Hovering a tab still peeks it (dwell 150ms), so the
  -- user can drag on down into its body to drop beside its panes instead.
  , "    var strip = t.closest('.tab-buttons.area-wide0');"
  , "    if (strip){"
  , "      var tw = t.closest('.tab-wrap[data-tabkey]');"
  -- Back over the button the drag STARTED from: don't peek at ourselves.
  , "      if (!tw || (st.srcKind==='tab' && tw.getAttribute('data-tabkey')===st.srcTab)){"
  , "        clearPeekHl();"
  , "      } else if (st.peekEl !== tw){ clearPeekHl();"
  , "        st.peekEl = tw; tw.classList.add('leksah-drag-peek');"
  , "        var key = tw.getAttribute('data-tabkey');"
  , "        st.peekTimer = setTimeout(function(){"
  , "          if (window.leksahLeafPeek) window.leksahLeafPeek(key); }, 150);"
  , "      }"
  , "      var r = strip.getBoundingClientRect();"
  , "      shadowTo(r.left, r.top, r.width, r.height);"
  , "      st.lastDst = {kind:'window'};"
  , "      return; }"
  , "    clearPeekHl();"
  -- Inside a leksah-window container: the candidate-split preview.
  , "    var cc = t.closest('.terminal-cc[data-lw]');"
  , "    if (cc){"
  , "      var lw = cc.getAttribute('data-lw');"
  , "      var geom = (window.__leksahLwGeom||{})[lw];"
  , "      if (geom && geom.subs){"
  , "        var cr = cc.getBoundingClientRect();"
  , "        var px = e.clientX - cr.left, py = e.clientY - cr.top;"
  , "        var excl = (st.srcKind==='pane' && lw===st.srcLw) ? st.srcLeaf : null;"
  , "        var pick = pickTarget(geom.subs, cr.width, cr.height, px, py, excl,"
  , "                              tmuxCands(t, geom.subs, cr, px, py, st));"
  -- Aimed at the middle of the editor area: a window of its own wins over any
  -- split.  (Also the only candidate left when the pointer is inside the leaf
  -- being dragged, which pickTarget refuses outright.)
  , "        var w0 = wide0Cand(e.clientX, e.clientY);"
  , "        if (beatsPick(w0, pick)){"
  , "          shadowTo(w0.rect[0], w0.rect[1], w0.rect[2], w0.rect[3]);"
  , "          st.lastDst = {kind:'window'};"
  , "          return; }"
  , "        if (pick && !pick.excluded){"
  , "          shadowTo(cr.left+pick.rect[0], cr.top+pick.rect[1], pick.rect[2], pick.rect[3]);"
  , "          setNest(st.srcIsTmux && geom.srv != null && st.srcSrv != null && geom.srv !== st.srcSrv);"
  , "          st.lastDst = {kind:'pane', lw:lw, px:px, py:py, cw:cr.width, ch:cr.height};"
  -- A tmux pane won: the pointer alone can't express it, so the pick rides
  -- along (Haskell VALIDATES it and falls back to the pointer recompute).
  , "          if (pick.tp){ st.lastDst.tleaf = pick.tp.leaf;"
  , "                        st.lastDst.tpane = pick.tp.pane;"
  , "                        st.lastDst.tv = pick.v; st.lastDst.tafter = pick.after; }"
  , "          return; } }"
  -- Inside a leksah window but with no split to offer (over the dragged leaf
  -- itself, or no geometry yet): park on the source.  NOT 'noTarget' — that
  -- would hand the source pane's own area to the wide0 candidate.
  , "      srcBox(); st.lastDst = {kind:'none'}; return; }"
  -- A draggable plain tab's visible body: land beside it (right half).
  , "    var tb = t.closest('.tab.area-wide0[data-tabkey]');"
  , "    if (tb){ var k = tb.getAttribute('data-tabkey');"
  , "      if (window.__leksahLeafDragTabs && window.__leksahLeafDragTabs[k]"
  , "          && !(st.srcKind==='tab' && k===st.srcTab)){"
  , "        var r2 = tb.getBoundingClientRect();"
  , "        shadowTo(r2.left+r2.width/2, r2.top, r2.width/2, r2.height);"
  , "        st.lastDst = {kind:'tab', tab:k};"
  , "        return; } }"
  , "    noTarget(e);"
  , "  }"
  -- Pointer events are a separate stream from the mouse events this gesture is
  -- built on, and the editor's drag-select monitor listens on THAT one — hence
  -- the selection creeping along under the drag, which no amount of
  -- preventDefault on mousemove can stop (the editor sets it programmatically).
  -- While a gesture is armed the stream is swallowed outright, so nothing else
  -- can act on the drag: stopImmediatePropagation, because the monitor sits on
  -- document too and mere stopPropagation would not reach it.
  , "  function pm(e){ if (!st) return;"
  , "    e.preventDefault(); e.stopImmediatePropagation(); }"
  , "  function unlisten(){"
  , "    document.removeEventListener('mousemove', mv, true);"
  , "    document.removeEventListener('pointermove', pm, true);"
  , "    document.removeEventListener('mouseup', up, true);"
  , "    document.removeEventListener('keydown', kd, true); }"
  -- Give up without moving anything.  An engaged gesture goes out through
  -- 'finish' so the shadow and the dragging chrome are torn down exactly once
  -- (dst 'none' → the commit side only reactivates the source pane, as Escape
  -- does); armed-but-not-engaged just forgets the arming.
  , "  function cancel(){ if (!st) return; unlisten();"
  , "    if (st.engaged) finish({kind:'none'}); else st = null; }"
  , "  function finish(dst){"
  , "    var root = document.querySelector('.leksah');"
  , "    if (root) root.classList.remove('leksah-pane-dragging');"
  , "    (st.iframes||[]).forEach(function(f){ f.style.pointerEvents = ''; });"
  , "    setBrowserDrag(false);"
  , "    clearPeekHl();"
  , "    if (st.shadow && st.shadow.parentNode) st.shadow.parentNode.removeChild(st.shadow);"
  -- The trailing click (dispatched between mouseup and this timeout) is
  -- swallowed; then the guard goes away so the NEXT click is real.
  , "    setTimeout(function(){ document.removeEventListener('click', swallow, true); }, 0);"
  , "    if (dst && dst.kind==='treewin'){"
  , "      var tspec = st.srcSpec, troot = st.treeRoot; st = null;"
  , "      if (troot && troot.__leksahMovePane) troot.__leksahMovePane(tspec, dst.spec);"
  , "      return; }"
  , "    if (st.srcKind==='treepane'){ st = null; return; }"
  , "    if (st.srcKind==='rtmux'){"
  , "      var rf = (window.__leksahRemoteDrop||{})[st.srcLw], rs = st.srcPane;"
  , "      st = null;"
  , "      if (dst && dst.kind==='rpane' && rf) rf(rs, dst.pane, !!dst.v, !!dst.after);"
  , "      return; }"
  , "    var payload = { src: (st.srcKind==='tmux') ? {lw:st.srcLw, leaf:st.srcLeaf, pane:st.srcPane}"
  , "                       : (st.srcKind==='pane') ? {lw:st.srcLw, leaf:st.srcLeaf}"
  , "                       : {tab:st.srcTab},"
  , "                    dst: dst || {kind:'none'} };"
  -- A cancelled drag goes back to the tab that was showing when it began.
  , "    if (payload.dst.kind==='none' && st.prevTab) payload.dst.restore = st.prevTab;"
  -- Released over another OS window: the window the pointer is over is the one
  -- holding the candidate, in its own geometry — so IT commits (it calls its
  -- own leksahLeafDrop with a perfectly ordinary payload).  Sending our own
  -- drop here as well would race it and reactivate the source pane instead.
  , "    var foreign = payload.dst && payload.dst.kind === 'foreign';"
  , "    var pubSrc = st.pubSrc, pubX = st.pubX, pubY = st.pubY;"
  , "    var pub = !!st.published;"
  , "    st = null;"
  , "    if (foreign && pubSrc) pubSend({src:pubSrc, x:pubX, y:pubY, release:true});"
  , "    else if (window.leksahLeafDrop)"
  , "      window.leksahLeafDrop(JSON.stringify(payload));"
  , "    if (pub) pubSend({end:true});"
  , "  }"
  , "  function mv(e){"
  , "    if (!st) return;"
  -- preventDefault from the FIRST tracked move, BEFORE the 5px threshold: this is
  -- what stops the pane content starting a native (HTML5) drag out from under the
  -- gesture — a Monaco/CodeMirror text drag, or any selection under the pointer.
  -- WebKit's own drag threshold is smaller than ours, so the arming window is
  -- exactly where a native drag wins, and a native drag is fatal: it swallows
  -- every further mousemove and the mouseup, so the gesture can neither engage
  -- nor clean up.  stopPropagation still waits for engagement, so a
  -- below-threshold ⌘-click reaches the content with its meaning intact.
  , "    e.preventDefault();"
  , "    if (!st.engaged){"
  , "      if (Math.abs(e.clientX-st.sx) + Math.abs(e.clientY-st.sy) < 5) return;"
  , "      engage(e); }"
  , "    e.stopPropagation();"
  , "    track(e);"
  , "  }"
  , "  function up(e){"
  , "    unlisten();"
  , "    if (!st) return;"
  , "    if (!st.engaged){ st = null; return; }"   -- plain ⌘-click: untouched
  , "    e.preventDefault(); e.stopPropagation();"
  , "    track(e);"
  , "    finish(st.lastDst);"
  , "  }"
  , "  function kd(e){"
  , "    if (e.key !== 'Escape' || !st) return;"
  , "    e.preventDefault(); e.stopPropagation();"
  , "    cancel();"
  , "  }"
  -- Belt to the mousemove braces: a dragstart that gets through anyway is
  -- refused outright, so the gesture keeps its mousemove/mouseup stream.  Only
  -- while OUR gesture is armed — the Terminals tree's HTML5 pane drag
  -- ('paneDragJs') never arms one, so it is untouched.
  , "  document.addEventListener('dragstart', function(e){"
  , "    if (st){ e.preventDefault(); e.stopPropagation(); } }, true);"
  -- Losing the window mid-gesture means the mouseup is never coming; forget it
  -- rather than stay armed (an armed gesture makes the NEXT ⌘-drag a no-op).
  , "  window.addEventListener('blur', function(){ cancel(); });"
  -- A leksah window's TAB is a handle too, with no ⌘: a window of ONE pane is
  -- picked up by its tab, a window of several by the pane's icon in the tab
  -- (the icons carry data-drag-lw/-leaf/-pane; see 'paneIconsD').  Gated on
  -- the window's published geometry, like the ⌘-drag from the pane itself;
  -- below the drag threshold it stays an ordinary tab click.  The drag
  -- preview starts on the pane when it is on screen, else on the tab.
  , "  function lwTabSource(e){"
  , "    var t = e.target; if (!t || !t.closest) return null;"
  , "    var wrap = t.closest('.tab-buttons.area-wide0 .tab-wrap[data-tabkey]');"
  , "    var m = wrap && /^LeksahWinKey \"(.*)\"$/.exec(wrap.getAttribute('data-tabkey') || '');"
  , "    if (!m) return null;"
  , "    var lw = m[1], leaf, pane = null;"
  , "    var icon = t.closest('img.tab-pane-icon[data-drag-lw]');"
  , "    if (icon){"
  , "      lw = icon.getAttribute('data-drag-lw');"
  , "      leaf = parseInt(icon.getAttribute('data-drag-leaf'), 10);"
  , "      pane = icon.getAttribute('data-drag-pane');"
  , "    } else {"
  , "      if (wrap.querySelector('img.tab-pane-icon')) return null;"
  , "      var si = (window.__leksahLwSrc||{})[lw];"
  , "      if (!si || si.leaves.length !== 1) return null;"
  , "      leaf = si.leaves[0]; }"
  , "    if (!(window.__leksahLwSrc||{})[lw] || isNaN(leaf)) return null;"
  , "    var cc = document.querySelector('.terminal-cc[data-lw=\"' + lw + '\"]');"
  , "    var le = cc && cc.querySelector('.terminal-cc-leaf[data-leaf=\"' + leaf + '\"]');"
  , "    var pe = pane && le && le.querySelector('.terminal-cc-hl[data-pane=\"' + pane + '\"]');"
  , "    function shown(x){ if (!x) return false; var r = x.getBoundingClientRect();"
  , "      return r.width > 2 || r.height > 2; }"
  , "    var el = pane ? (shown(pe) ? pe : wrap) : (shown(le) ? le : wrap);"
  , "    return pane ? {kind:'tmux', lw:lw, leaf:leaf, pane:pane, el:el}"
  , "                : {kind:'pane', lw:lw, leaf:leaf, el:el}; }"
  -- An agent's card in the Agents pane picks up that agent's pane (no ⌘),
  -- found by name in __leksahAgentPanes.  Not from its controls (buttons,
  -- links, the rename field) or its selectable text (bio, last said), which
  -- keep their own behaviour; below the threshold it is the card's click.
  , "  function agentCardSource(e){"
  , "    var t = e.target; if (!t || !t.closest) return null;"
  , "    var card = t.closest('.agent-card[data-agent-name]');"
  , "    if (!card || t.closest('button, a, input, textarea, .agent-link, .agent-card-bio, .agent-card-said')) return null;"
  , "    var info = (window.__leksahAgentPanes||{})[card.getAttribute('data-agent-name')];"
  , "    if (!info || !(window.__leksahLwSrc||{})[info.lw]) return null;"
  , "    var cc = document.querySelector('.terminal-cc[data-lw=\"' + info.lw + '\"]');"
  , "    var le = cc && cc.querySelector('.terminal-cc-leaf[data-leaf=\"' + info.leaf + '\"]');"
  , "    var pe = info.pane && le && le.querySelector('.terminal-cc-hl[data-pane=\"' + info.pane + '\"]');"
  , "    function shown(x){ if (!x) return false; var r = x.getBoundingClientRect();"
  , "      return r.width > 2 || r.height > 2; }"
  , "    var el = info.pane ? (shown(pe) ? pe : card) : (shown(le) ? le : card);"
  , "    return info.pane ? {kind:'tmux', lw:info.lw, leaf:info.leaf, pane:info.pane, el:el}"
  , "                     : {kind:'pane', lw:info.lw, leaf:info.leaf, el:el}; }"
  -- A pane row in the Tmux tree picks up that pane (no ⌘): its leaf, or the
  -- tmux pane when it shares its window.  A pane no leksah window shows can
  -- still be dragged onto a tree window row ('treepane').  Below the
  -- threshold it is the row's ordinary click.
  , "  function treeSource(e){"
  , "    var t = e.target; if (!t || !t.closest) return null;"
  , "    var row = t.closest('.terminals [data-pane-src]');"
  , "    if (!row || t.closest('button, input')) return null;"
  , "    var spec = row.getAttribute('data-pane-src'), root = row.closest('.terminals');"
  , "    var info = ((window.__leksahTmuxRows||{}).panes||{})[spec];"
  , "    if (!info || !(window.__leksahLwSrc||{})[info.lw])"
  , "      return {kind:'treepane', spec:spec, root:root, el:row};"
  , "    var pane = info.multi ? spec.split('|')[1] : null;"
  , "    var cc = document.querySelector('.terminal-cc[data-lw=\"' + info.lw + '\"]');"
  , "    var le = cc && cc.querySelector('.terminal-cc-leaf[data-leaf=\"' + info.leaf + '\"]');"
  , "    var pe = pane && le && le.querySelector('.terminal-cc-hl[data-pane=\"' + pane + '\"]');"
  , "    function shown(x){ if (!x) return false; var r = x.getBoundingClientRect();"
  , "      return r.width > 2 || r.height > 2; }"
  , "    var el = pane ? (shown(pe) ? pe : row) : (shown(le) ? le : row);"
  , "    return pane ? {kind:'tmux', lw:info.lw, leaf:info.leaf, pane:pane, el:el, spec:spec, root:root}"
  , "                : {kind:'pane', lw:info.lw, leaf:info.leaf, el:el, spec:spec, root:root}; }"
  , "  document.addEventListener('mousedown', function(e){"
  , "    var tabSrc = e.button === 0 ? (lwTabSource(e) || agentCardSource(e) || treeSource(e)) : null;"
  , "    if (e.button !== 0 || (!e[MOD] && !tabSrc)) return;"
  -- Arming state that outlived its gesture (a native drag that slipped past
  -- both guards, a missed mouseup) must not deafen every later drag.
  , "    if (st) cancel();"
  , "    if (!e.target || !e.target.closest) return;"
  -- A divider owns its own drag; never contest it.
  , "    if (e.target.closest('.terminal-cc-divider, .terminal-cc-native-divider, .tall-divider, .wide1-divider')) return;"
  , "    var src = tabSrc;"
  , "    var leaf = tabSrc ? null : e.target.closest('.terminal-cc-leaf[data-leaf]');"
  , "    var cc = leaf && leaf.closest('.terminal-cc[data-lw]');"
  , "    if (leaf && cc && (window.__leksahLwGeom||{})[cc.getAttribute('data-lw')]){"
  , "      src = {kind:'pane', lw: cc.getAttribute('data-lw'),"
  , "             leaf: parseInt(leaf.getAttribute('data-leaf'),10), el: leaf};"
  -- A multi-pane tmux window: the drag picks up the ONE tmux pane under the
  -- pointer (its hl marker box), not the whole window.
  , "      var hls = leaf.querySelectorAll('.terminal-cc-hl[data-pane]');"
  , "      if (hls.length > 1){"
  , "        for (var hi=0; hi<hls.length; hi++){"
  , "          var hr = hls[hi].getBoundingClientRect();"
  , "          if (e.clientX>=hr.left && e.clientX<=hr.right"
  , "              && e.clientY>=hr.top && e.clientY<=hr.bottom){"
  , "            src.kind='tmux'; src.pane=hls[hi].getAttribute('data-pane');"
  , "            src.el=hls[hi]; break; } } }"
  -- A remote tab: no geometry, but its own panes can be rearranged ('trackRemote').
  , "    } else if (leaf && cc && (window.__leksahRemoteDrop||{})[cc.getAttribute('data-lw')]){"
  , "      var rh = leaf.querySelectorAll('.terminal-cc-hl[data-pane]');"
  , "      for (var ri=0; rh.length > 1 && ri<rh.length; ri++){"
  , "        var rr = rh[ri].getBoundingClientRect();"
  , "        if (e.clientX>=rr.left && e.clientX<=rr.right"
  , "            && e.clientY>=rr.top && e.clientY<=rr.bottom){"
  , "          src = {kind:'rtmux', lw:cc.getAttribute('data-lw'),"
  , "                 leaf:parseInt(leaf.getAttribute('data-leaf'),10),"
  , "                 pane:rh[ri].getAttribute('data-pane'), el:rh[ri]}; break; } }"
  , "    } else {"
  -- The tab ROW first: a plain tab's BUTTON is the obvious handle to pick its
  -- pane up by — for an editor sharing the area with other tabs it is the only
  -- part of it you can be sure is on screen.  Same 'tab' source as its body, and
  -- gated on the same registry, so only the tabs materialize can host arm; an LW
  -- tab button never does (the payload has no way to name a whole window).
  , "      var twb = e.target.closest('.tab-buttons.area-wide0 .tab-wrap[data-tabkey]');"
  , "      var kb = twb && twb.getAttribute('data-tabkey');"
  , "      if (kb && window.__leksahLeafDragTabs && window.__leksahLeafDragTabs[kb]){"
  , "        src = {kind:'tab', tab:kb, el:twb};"
  , "      } else {"
  , "        var tb = e.target.closest('.tab.area-wide0[data-tabkey]');"
  , "        var k = tb && tb.getAttribute('data-tabkey');"
  , "        if (k && window.__leksahLeafDragTabs && window.__leksahLeafDragTabs[k])"
  , "          src = {kind:'tab', tab:k, el:tb}; }"
  , "    }"
  , "    if (!src) return;"
  , "    var g0 = src.lw && ((window.__leksahLwGeom||{})[src.lw] || (window.__leksahLwSrc||{})[src.lw]);"
  , "    src.srv = g0 ? g0.srv : null;"
  , "    src.isTmux = src.kind==='tmux' || src.kind==='rtmux'"
  , "                 || (src.kind==='pane' && g0 && (g0.tmux||[]).indexOf(src.leaf) >= 0);"
  -- No preventDefault here: below the threshold this must stay an ordinary
  -- ⌘-click for whatever the pane content does with it.
  , "    st = { srcKind:src.kind, srcLw:src.lw, srcLeaf:src.leaf, srcTab:src.tab,"
  , "           srcPane:src.pane, srcEl:src.el, sx:e.clientX, sy:e.clientY,"
  , "           srcSrv:src.srv, srcIsTmux:src.isTmux, srcSpec:src.spec, treeRoot:src.root,"
  , "           prevTab: (function(){ var s = document.querySelector('.tab-buttons.area-wide0 .tab-wrap.selected[data-tabkey]');"
  , "                                 return s ? s.getAttribute('data-tabkey') : null; })(),"
  , "           engaged:false, peekEl:null, peekTimer:null, lastDst:{kind:'none'} };"
  , "    document.addEventListener('mousemove', mv, true);"
  , "    document.addEventListener('pointermove', pm, true);"
  , "    document.addEventListener('mouseup', up, true);"
  , "    document.addEventListener('keydown', kd, true);"
  , "  }, true);"
  , "})();"
  ]

-- | Defines @window.leksahSetHoles@ / @leksahClearHoles@, which punch
-- see-through holes into the window where a transparent tmux pane is (macOS; see
-- the native side in @main/leksah-mac-menu.m@).  Given the holed panes' cell
-- rectangles (terminal id + tmux pane left/top/width/height in cells), it works
-- out each one's viewport-pixel rect from the terminal's grid (the
-- @.xterm-screen@ box divided by cols/rows), clips those rects out of the page
-- root with @clip-path@ — which clips the element's whole subtree, the WebGL
-- terminal canvas included, so the region becomes truly transparent — and
-- publishes the rects as @window.__leksahHoles@ for the native click-through
-- code to read.
transparencyJs :: Text
transparencyJs = T.unlines
  [ "window.__leksahHoles = [];"
  -- Snap state: the pick mode for the *next* bind (\"click\" = menu, click a
  -- window; \"frontmost\" = open-browser) and the pane key that window binds to.
  , "window.__leksahSnap = { armed: false, key: null };"
  -- Whether macOS Accessibility is granted (kept up to date by the native side);
  -- the snap only makes a pane transparent when this is true.
  , "window.__leksahAxTrusted = false;"
  , "window.leksahArmSnap = function(mode, key){ window.__leksahSnap.armed = mode || \"click\"; window.__leksahSnap.key = key || null; };"
  -- Per snapped pane (keyed \"tid:pid\"): its tmux-cell spec, and the rect to hold
  -- its bound window at while an auto-hide bar is revealed (so it doesn't lurch).
  , "window.__leksahSnapHoles = {};"
  , "window.__leksahSnapFrozen = {};"
  -- Every snapped pane key (even ones whose terminal is currently hidden), so the
  -- native side keeps those windows bound; leksahSnapRects only returns visible ones.
  , "window.__leksahSnapKeys = [];"
  , "window.leksahSetSnapKeys = function(json){ try { window.__leksahSnapKeys = JSON.parse(json); } catch(e) { window.__leksahSnapKeys = []; } };"
  -- True while an auto-hide side/bottom bar is transiently revealed.  Stays true
  -- through the collapse *animation* too (keyed off the rendered size, not :hover),
  -- so a mid-transition rect isn't used; in show/hide mode (no -auto) it's false.
  , "window.leksahAutoExpanded = function(){"
  , "  var root = document.querySelector('.leksah'); if (!root) return false;"
  , "  var a = root.classList.contains('tall-auto') && document.querySelector('.area-tall');"
  -- LOCAL widths/positions: the 8 and 22 below are px constants in the same
  -- space the CSS is written in, so the measurements must come back pre-zoom or
  -- the auto-hide reveal is mis-detected at zoom != 1.
  , "  if (a && window.leksahLocalRect(a).width > 8) return true;"
  -- The wide1 bar reveals by transform (its size never changes), so
  -- "expanded" is positional: any part of it above the statusbar line.
  , "  var b = root.classList.contains('wide1-auto') && document.querySelector('.tab-buttons.area-wide1');"
  , "  if (b && window.leksahLocalRect(b).top < window.leksahLocal(window.innerHeight) - 22) return true;"
  , "  return false;"
  , "};"
  -- Viewport-px rect of a tmux pane (cell spec h) from the *live* terminal grid,
  -- or null if its terminal isn't ready.
  , "window.leksahComputeHole = function(h){"
  , "  var reg = window.LeksahTerm && window.LeksahTerm.byId;"
  , "  if (!reg) return null;"
  -- Control-mode tabs register one xterm PER PANE (key \"tid/pid\" — see
  -- paneKey in IDE.Web.Widget.TerminalCC); its element IS the pane, so the
  -- hole is simply that element's box (zero-sized while its window is hidden
  -- -> no hole).  Classic tabs register the whole session under tid and need
  -- the cell arithmetic below.
  , "  if (!reg[h.term] && h.pane) {"
  , "    var pt = reg[h.term + '/' + h.pane];"
  , "    if (!pt || !pt.element) return null;"
  , "    var fr = pt.element.getBoundingClientRect();"
  , "    return (fr.width > 0 && fr.height > 0)"
  , "      ? { x: fr.left, y: fr.top, w: fr.width, h: fr.height } : null;"
  , "  }"
  , "  var term = reg && reg[h.term];"
  , "  if (!term || !term.element || !term.cols || !term.rows) return null;"
  , "  var screen = term.element.querySelector('.xterm-screen');"
  , "  if (!screen) return null;"
  , "  var r = screen.getBoundingClientRect();"
  , "  var cw = r.width / term.cols, ch = r.height / term.rows;"
  , "  var x = r.left + h.left*cw, y = r.top + h.top*ch;"
  , "  var x2 = x + h.w*cw, y2 = y + h.h*ch;"
     -- The grid (.xterm-screen) is exactly cols x rows cells, a little smaller than
     -- the terminal pane; against a grid edge, extend to the pane element's edge so
     -- no opaque sliver is left (and so a full-pane snap tracks the live element).
  , "  var host = term.element.closest('.terminal') || term.element;"
  , "  var tr = host.getBoundingClientRect();"
  , "  if (h.left <= 0) x = Math.min(x, tr.left);"
  , "  if (h.top <= 0) y = Math.min(y, tr.top);"
  , "  if (h.left + h.w >= term.cols) x2 = Math.max(x2, tr.right);"
  , "  if (h.top + h.h >= term.rows) y2 = Math.max(y2, tr.bottom);"
  , "  return { x: x, y: y, w: x2 - x, h: y2 - y };"
  , "};"
  -- Fresh viewport rect per snapped pane (key -> rect), recomputed live so bound
  -- windows track leksah's own move/resize — or the frozen rect while revealing.
  , "window.leksahSnapRects = function(){"
  , "  var out = {}, rev = window.leksahAutoExpanded();"
  , "  for (var k in window.__leksahSnapHoles) {"
  , "    var rect = (rev && window.__leksahSnapFrozen[k]) ? window.__leksahSnapFrozen[k]"
  , "                                                     : window.leksahComputeHole(window.__leksahSnapHoles[k]);"
  , "    if (rect) out[k] = rect;"
  , "  }"
  , "  return out;"
  , "};"
  , "window.leksahSetHoles = function(json){"
  , "  var holes = []; try { holes = JSON.parse(json); } catch(e) { holes = []; }"
  , "  var rects = [];"
  , "  var revealing = window.leksahAutoExpanded();"
  , "  window.__leksahSnapHoles = {};"
  , "  holes.forEach(function(h){"
  , "    var rect = window.leksahComputeHole(h);"
  , "    if (!rect) return;"
     -- The clip-path hole always uses the *live* rect (even for a snapped pane),
     -- so it tracks the reveal/collapse transition and never clips a bar sliding in
     -- next to it (a frozen hole would punch the revealing bar transparent).
  , "    rects.push(rect);"
  , "    if (h.snap && h.key) {"
  , "      window.__leksahSnapHoles[h.key] = h;"
     -- Hold each snapped *window* at its pre-reveal rect for the duration of a
     -- reveal (leksahSnapRects returns this while revealing); update only when not.
  , "      if (!revealing) window.__leksahSnapFrozen[h.key] = rect;"
  , "    }"
  , "  });"
  , "  window.__leksahHoles = rects;"
  , "  var root = document.documentElement;"
  , "  if (!rects.length) { root.style.clipPath = ''; return; }"
  , "  var W = window.innerWidth, H = window.innerHeight;"
  , "  var d = 'M0,0 H'+W+' V'+H+' H0 Z';"
  , "  rects.forEach(function(r){ d += ' M'+r.x+','+r.y+' h'+r.w+' v'+r.h+' h'+(-r.w)+' Z'; });"
  , "  root.style.clipPath = \"path(evenodd, '\"+d+\"')\";"
  , "};"
  , "window.leksahClearHoles = function(){ window.__leksahHoles = []; document.documentElement.style.clipPath = ''; };"
  ]

-- | Shows the navigation shortcut badges while the Command key is held —
-- IF the preference turned them on (the flag below, kept current from
-- prefs).  The badges themselves are pre-rendered, hidden elements
-- (.leksah-shortcut-badge): CC panes lay theirs at each pane's top-left
-- corner; side-/bottom-bar tab buttons carry theirs inline.

-- | window.leksahSetColorIcons(on): switch every SVG icon under @/pics@ between
-- the monochrome default and the coloured set under @/pics/color@ (same
-- shapes, recoloured).  Icons are plain @<img>@s scattered across many
-- widgets and added/removed dynamically (tree nodes, tabs), so rather than
-- thread the pref through every call site this rewrites the @src@ in place and
-- a MutationObserver keeps newly-added or reflex-updated icons in the current
-- mode.  Rewrites are idempotent (a src already in the target form is skipped),
-- so the observer seeing our own change doesn't loop.
-- | Editor/terminal theming that follows the OS light/dark setting.  The chrome
-- (trees, tabs, panels) already switches via CSS @prefers-color-scheme@ (see
-- "IDE.Web.Theme"); the Monaco and CodeMirror editors and the xterm.js terminals
-- have their own theming, driven here.  @window.leksahRetheme@ reads the six
-- theme-name globals published from the Preferences (@window.__leksahMonacoDark@
-- etc.), picks the light or dark one with
-- @matchMedia('(prefers-color-scheme: dark)')@, and applies it: Monaco via its
-- global @editor.setTheme@, CodeMirror via @LeksahCM.setTheme@, and xterm by
-- iterating @LeksahTerm.byId@ (also stashing the active ITheme in
-- @__leksahXtermActive@ so a terminal created later themes itself in
-- 'register', and setting @--leksah-terminal-bg@ so the pane backing matches).
-- A @matchMedia@ 'change' listener re-runs it when the OS appearance flips.
-- The xterm ITheme palettes live here since xterm has no named themes of its own.
themeSwitchJs :: Text
themeSwitchJs = T.unlines
  [ "(function(){"
  , "  'use strict';"
  , "  var DARK = {"
  , "    foreground:'#e6edf3', background:'#0d1117', cursor:'#e6edf3', cursorAccent:'#0d1117',"
  , "    selectionBackground:'rgba(56,139,253,0.40)',"
  , "    black:'#484f58', red:'#ff7b72', green:'#3fb950', yellow:'#d29922', blue:'#58a6ff', magenta:'#bc8cff', cyan:'#39c5cf', white:'#b1bac4',"
  , "    brightBlack:'#6e7681', brightRed:'#ffa198', brightGreen:'#56d364', brightYellow:'#e3b341', brightBlue:'#79c0ff', brightMagenta:'#d2a8ff', brightCyan:'#56d4dd', brightWhite:'#f0f6fc' };"
  , "  var LIGHT = {"
  , "    foreground:'#1f2328', background:'#ffffff', cursor:'#1f2328', cursorAccent:'#ffffff',"
  , "    selectionBackground:'rgba(84,174,255,0.40)',"
  , "    black:'#24292f', red:'#cf222e', green:'#116329', yellow:'#953800', blue:'#0969da', magenta:'#8250df', cyan:'#1b7c83', white:'#6e7781',"
  , "    brightBlack:'#57606a', brightRed:'#a40e26', brightGreen:'#1a7f37', brightYellow:'#633c01', brightBlue:'#218bff', brightMagenta:'#a475f9', brightCyan:'#3192aa', brightWhite:'#8c959f' };"
  , "  var SOL_DARK = {"
  , "    foreground:'#839496', background:'#002b36', cursor:'#93a1a1', cursorAccent:'#002b36',"
  , "    selectionBackground:'rgba(88,110,117,0.40)',"
  , "    black:'#073642', red:'#dc322f', green:'#859900', yellow:'#b58900', blue:'#268bd2', magenta:'#d33682', cyan:'#2aa198', white:'#eee8d5',"
  , "    brightBlack:'#586e75', brightRed:'#cb4b16', brightGreen:'#586e75', brightYellow:'#657b83', brightBlue:'#839496', brightMagenta:'#6c71c4', brightCyan:'#93a1a1', brightWhite:'#fdf6e3' };"
  , "  var SOL_LIGHT = {"
  , "    foreground:'#657b83', background:'#fdf6e3', cursor:'#586e75', cursorAccent:'#fdf6e3',"
  , "    selectionBackground:'rgba(147,161,161,0.40)',"
  , "    black:'#073642', red:'#dc322f', green:'#859900', yellow:'#b58900', blue:'#268bd2', magenta:'#d33682', cyan:'#2aa198', white:'#eee8d5',"
  , "    brightBlack:'#586e75', brightRed:'#cb4b16', brightGreen:'#586e75', brightYellow:'#657b83', brightBlue:'#839496', brightMagenta:'#6c71c4', brightCyan:'#93a1a1', brightWhite:'#fdf6e3' };"
  , "  window.leksahXtermThemes = { 'leksah-dark':DARK, 'leksah-light':LIGHT, 'solarized-dark':SOL_DARK, 'solarized-light':SOL_LIGHT };"
  , "  function osDark(){ try { return window.matchMedia('(prefers-color-scheme: dark)').matches; } catch(e){ return true; } }"
  , "  window.leksahRetheme = function(){"
  , "    var dark = osDark();"
  , "    var mo = dark ? window.__leksahMonacoDark : window.__leksahMonacoLight;"
  , "    var cm = dark ? window.__leksahCmDark     : window.__leksahCmLight;"
  , "    var xn = dark ? window.__leksahXtermDark  : window.__leksahXtermLight;"
  , "    try { if (mo && window.LeksahMonaco) window.LeksahMonaco.monaco.editor.setTheme(mo); } catch(e){}"
  , "    try { if (cm && window.LeksahCM && window.LeksahCM.setTheme) window.LeksahCM.setTheme(cm); } catch(e){}"
  , "    try {"
  , "      var th = (window.leksahXtermThemes||{})[xn] || DARK;"
  , "      window.__leksahXtermActive = th;"
  , "      var byId = (window.LeksahTerm && window.LeksahTerm.byId) || {};"
  , "      Object.keys(byId).forEach(function(k){ try { byId[k].options.theme = th; } catch(e){} });"
  , "      document.documentElement.style.setProperty('--leksah-terminal-bg', th.background || '');"
  , "    } catch(e){}"
  , "  };"
  , "  try {"
  , "    var mq = window.matchMedia('(prefers-color-scheme: dark)');"
  , "    var h = function(){ window.leksahRetheme(); };"
  , "    if (mq.addEventListener) mq.addEventListener('change', h); else if (mq.addListener) mq.addListener(h);"
  , "  } catch(e){}"
  , "})();"
  ]

-- | Keep context menus on-screen.  The menu is positioned at the raw click
-- coordinates (see 'IDE.Web.Widget.ContextMenu'), so one opened near the bottom
-- or right edge overflows the window.  A MutationObserver spots each
-- @.context-menu@ as it is inserted and nudges it back inside the viewport —
-- shifting it up/left by its overflow rather than letting it spill off — after
-- layout, and again whenever its size changes: its entries are built a frame
-- or more after the menu itself ('IDE.Web.Widget.Menu.menuModsE'), so the
-- first look can see an empty one.  A submenu's flyout opens to the right of
-- its row; when that would spill off it opens to the left instead, and it is
-- moved up as far as it would spill below — looked at when it is hovered, and
-- again when its entries arrive (they are looked for when the menu opens).
contextMenuClampJs :: Text
contextMenuClampJs = T.unlines
  [ "(function(){"
  , "  'use strict';"
  -- Cancel the web view's own menu on any row carrying a leksah context menu
  -- (IDE.Web.Widget.ContextMenu marks them with data-leksah-menu).  That
  -- widget also calls preventDefault from its Haskell handler, but jsaddle
  -- dispatches it too late on the first right-click after an idle spell, so
  -- WebKit's menu came up over leksah's one; this has to be synchronous JS.
  , "  document.addEventListener('contextmenu', function(e){"
  , "    var t = e.target;"
  , "    if (t && t.closest && t.closest('[data-leksah-menu]')) e.preventDefault();"
  , "  }, true);"
  , "  var M = 4;"  -- viewport margin
  , "  function clamp(el){"
  , "    try {"
  -- All LOCAL: el.style.top/left are pre-zoom lengths and M is a px constant,
  -- so the rect and the viewport have to be converted to match — otherwise the
  -- menu is clamped against a box the wrong size and spills off at zoom != 1.
  , "      var r = window.leksahLocalRect(el);"
  , "      var vw = window.leksahLocal(window.innerWidth),"
  , "          vh = window.leksahLocal(window.innerHeight);"
  , "      var top = parseFloat(el.style.top); if (isNaN(top)) top = r.top;"
  , "      var left = parseFloat(el.style.left); if (isNaN(left)) left = r.left;"
  , "      if (top + r.height > vh - M) top = vh - M - r.height;"
  , "      if (left + r.width > vw - M) left = vw - M - r.width;"
  , "      if (top < M) top = M;"
  , "      if (left < M) left = M;"
  , "      el.style.top = top + 'px';"
  , "      el.style.left = left + 'px';"
  , "    } catch (e) {}"
  , "  }"
  , "  function check(n){"
  , "    if (!n || n.nodeType !== 1) return;"
  , "    var el = (n.classList && n.classList.contains('context-menu')) ? n"
  , "           : (n.querySelector && n.querySelector('.context-menu'));"
  , "    if (!el) return;"
  , "    requestAnimationFrame(function(){ clamp(el); });"
  , "    try { new ResizeObserver(function(){ clamp(el); }).observe(el); } catch (e) {}"
  , "  }"
  , "  function placeFlyout(li){"
  , "    try {"
  , "      var fly = li.querySelector(':scope > .menu'); if (!fly) return;"
  , "      fly.style.left = ''; fly.style.right = ''; fly.style.top = '';"
  , "      var r = window.leksahLocalRect(fly); if (!r.width) return;"
  , "      var row = window.leksahLocalRect(li);"
  , "      var vw = window.leksahLocal(window.innerWidth),"
  , "          vh = window.leksahLocal(window.innerHeight);"
  , "      if (r.left + r.width > vw - M && row.left - r.width >= M) {"
  , "        fly.style.left = 'auto'; fly.style.right = '100%';"
  , "      }"
  , "      var over = r.top + r.height - (vh - M);"
  , "      if (over > 0) fly.style.top = (-Math.min(over, r.top - M)) + 'px';"
  , "    } catch (e) {}"
  , "  }"
  , "  document.addEventListener('mouseover', function(e){"
  , "    var li = e.target && e.target.closest && e.target.closest('.context-menu li.has-submenu');"
  , "    if (!li) return;"
  , "    var fly = li.querySelector(':scope > .menu');"
  , "    if (fly && !fly.__lkPlaced) {"
  , "      fly.__lkPlaced = true;"
  , "      try { new ResizeObserver(function(){ placeFlyout(li); }).observe(fly); } catch (e2) {}"
  , "    }"
  , "    requestAnimationFrame(function(){ placeFlyout(li); });"
  , "  }, true);"
  , "  new MutationObserver(function(muts){"
  , "    for (var i=0;i<muts.length;i++)"
  , "      for (var j=0;j<muts[i].addedNodes.length;j++) check(muts[i].addedNodes[j]);"
  , "  }).observe(document.body, { childList: true, subtree: true });"
  , "})();"
  ]

colorIconsJs :: Text
colorIconsJs = T.unlines
  [ "window.__leksahColorIcons = false;"
  , "(function(){"
  , "  var BASE = '/pics/', COLOR = '/pics/color/';"
  , "  function isSvg(s){ return s && /\\.svg(\\?|$)/.test(s); }"
  , "  function apply(img){"
  , "    var s = img.getAttribute('src'); if (!isSvg(s)) return;"
  , "    if (img.classList && img.classList.contains('term-alert-icon')) return;"
  , "    if (window.__leksahColorIcons){"
  , "      if (s.indexOf(BASE) === 0 && s.indexOf(COLOR) !== 0)"
  , "        img.setAttribute('src', COLOR + s.slice(BASE.length));"
  , "    } else if (s.indexOf(COLOR) === 0) {"
  , "      img.setAttribute('src', BASE + s.slice(COLOR.length));"
  , "    }"
  , "  }"
  , "  function applyAll(){ var xs = document.querySelectorAll('img');"
  , "    for (var i=0;i<xs.length;i++) apply(xs[i]); }"
  , "  window.leksahSetColorIcons = function(on){"
  , "    window.__leksahColorIcons = !!on; applyAll(); };"
  , "  var obs = new MutationObserver(function(muts){"
  , "    for (var i=0;i<muts.length;i++){ var m = muts[i];"
  , "      if (m.type === 'attributes'){ if (m.target.tagName === 'IMG') apply(m.target); }"
  , "      else { for (var j=0;j<m.addedNodes.length;j++){ var n = m.addedNodes[j];"
  , "        if (n.nodeType !== 1) continue;"
  , "        if (n.tagName === 'IMG') apply(n);"
  , "        else if (n.querySelectorAll){ var q = n.querySelectorAll('img');"
  , "          for (var k=0;k<q.length;k++) apply(q[k]); } } }"
  , "    }"
  , "  });"
  , "  obs.observe(document.documentElement,"
  , "    { subtree:true, childList:true, attributes:true, attributeFilter:['src'] });"
  , "  applyAll();"
  , "})();"
  ]

badgesJs :: Bool -> Text
badgesJs browserHosted = T.unlines
  [ "window.__leksahShortcutBadges = false;"
  , "(function(){"
  -- Browser-hosted builds flip tabs with Ctrl (Cmd+` belongs to the OS), so
  -- holding Ctrl reveals the badges there too.
  , "  var BROWSER = " <> (if browserHosted then "true" else "false") <> ";"
  , "  function isMod(e){ return e.key === 'Meta' || (BROWSER && e.key === 'Control'); }"
  , "  function set(on){"
  , "    document.body.classList.toggle('leksah-show-badges',"
  , "        !!(on && window.__leksahShortcutBadges));"
  , "  }"
  -- ⌘-Tab swallows the Meta keyup (the app switcher takes the keyboard even
  -- when you come straight back), so besides keyup/blur, clear whenever any
  -- later event reports the key is no longer held.
  , "  function sync(e){"
  , "    if (!e.metaKey && !(BROWSER && e.ctrlKey)"
  , "        && document.body.classList.contains('leksah-show-badges')) set(false);"
  , "  }"
  , "  window.addEventListener('keydown', function(e){ if (isMod(e)) set(true); else sync(e); }, true);"
  , "  window.addEventListener('keyup',   function(e){ if (isMod(e)) set(false); else sync(e); }, true);"
  , "  window.addEventListener('mousemove', sync, true);"
  , "  window.addEventListener('mousedown', sync, true);"
  , "  window.addEventListener('blur',    function(){ set(false); }, true);"
  -- The native flags-changed monitor's entry point (see leksah-mac-menu.m's
  -- leksah_install_cmdheld_monitor): key events inside a cross-origin iframe
  -- never reach this document, so the DOM listeners above can't track ⌘ while
  -- a browser pane's page has focus.  Idempotent with them otherwise.
  , "  window.leksahCmdHeld = function(on){ set(on);"
  , "    if (on && window.leksahUpdateHints) window.leksahUpdateHints(); };"
  , "})();"
  ]

-- | The Claude-coordination traffic light: a dot in the top-right of the title
-- | What an AI tool wants delivered to the session the user picks: text to type
-- into its composer (an @\@file#Lx-Ly@ reference, an error, a screenshot path),
-- or nothing at all — AI ▸ Focus just goes there.  Computed BEFORE the picker
-- opens, because committing moves focus away from the pane it was read from.
data AIPayload = AIText Text | AIFocusOnly

-- | The session token of an AI target path (@session/window/pane@, or a raw
-- tmux @session:win.pane@) — used to focus leksah's terminal for that session.
aiTargetSession :: Text -> Maybe Text
aiTargetSession t = case T.splitOn "/" t of
    (s:_:_) | not (T.null s) -> Just s               -- session/window/pane
    _ -> let s = T.takeWhile (/= ':') t              -- raw tmux target
         in if T.null s then Nothing else Just s

-- | Absolute path of the file in the focused CodeMirror editor (its @.editor@
-- carries @data-file@; see 'IDE.Web.Widget.Editor'), or 'Nothing' if no editor
-- is focused.
activeEditorFile :: JSM (Maybe Text)
activeEditorFile = nonEmpty <$> (valToText =<< eval activeEditorFileJs)
  where nonEmpty s = if T.null s then Nothing else Just s

activeEditorFileJs :: Text
activeEditorFileJs = mconcat
  [ "(function(){var v=window.LeksahCM&&window.LeksahCM.activeView;if(!v)return '';"
  -- CM views expose .dom; Monaco editors (also tracked via activeView) getDomNode().
  , "var dom=v.dom||(v.getDomNode&&v.getDomNode());"
  , "var ed=dom&&dom.closest&&dom.closest('.editor');"
  , "return (ed&&ed.getAttribute('data-file'))||'';})()" ]

-- | The focused editor's file plus its selection's 1-based start/end lines.
activeEditorSelection :: JSM (Maybe (Text, Int, Int))
activeEditorSelection = do
    r <- valToText =<< eval activeEditorSelectionJs
    return $ case T.splitOn "\t" r of
      [f, a, b] | not (T.null f)
                , Just an <- readMaybe (T.unpack a)
                , Just bn <- readMaybe (T.unpack b) -> Just (f, an, bn)
      _ -> Nothing

activeEditorSelectionJs :: Text
activeEditorSelectionJs = mconcat
  [ "(function(){var v=window.LeksahCM&&window.LeksahCM.activeView;if(!v)return '';"
  , "if(v.__leksahMonaco){"                       -- Monaco editor handle
  , "var md=v.getDomNode&&v.getDomNode();var me=md&&md.closest&&md.closest('.editor');"
  , "var mf=me&&me.getAttribute('data-file');if(!mf)return '';"
  , "var ms=v.getSelection();if(!ms)return '';"
  , "return mf+'\\t'+ms.startLineNumber+'\\t'+ms.endLineNumber;}"
  , "var ed=v.dom&&v.dom.closest&&v.dom.closest('.editor');"
  , "var f=ed&&ed.getAttribute('data-file');if(!f)return '';"
  , "var s=v.state.selection.main;"
  , "var a=v.state.doc.lineAt(s.from).number,b=v.state.doc.lineAt(s.to).number;"
  , "return f+'\\t'+a+'\\t'+b;})()" ]

-- bar showing what the Claude Code sessions running right now are doing — the
-- same states, shapes and colours as the macOS menu-bar status item, so the two
-- surfaces never disagree (see 'IDE.Web.ClaudeStatus', the one poll behind
-- both):
--
--   * red triangle — a session is blocked on an approval prompt (needs you)
--   * amber diamond — a session is working (the agent, or a shell command)
--   * green circle — every session is idle, ready for input
--   * grey ring — nothing running
--
-- Distinct shape per state, not just colour (colour-blind accessibility).  The
-- two states that want you also carry HOW MANY sessions are in them, just left of
-- the dot — the glyph says what, the number says how much of it.  Green and grey
-- carry no number: there is no quantity worth reading when everything is idle or
-- nothing is running.  Same pairing on the menu-bar item.
--
-- Each window's reflex network pushes its own updates through
-- @leksahClaudeStatus(state, summary, count, rowsJson)@ from the shared poll —
-- never a cross-window JS broadcast.  Hovering opens a list of the sessions
-- (face, state shape, label, directory — the menu-bar item's menu, in the
-- page); clicking one brings that session's tab to this window
-- (@leksahShowSession@ → 'showLiveSessionHere').
--
-- The AGENT-COORDINATION state (is it safe to touch leksah while an agent drives
-- it) is set from the shell — @leksah-cmd js eval 'leksahTestStart()'@ (beep,
-- then \"testing\" after 3 s), @'leksahTestEnd()'@, @'leksahRestarting()'@, or
-- @leksahStatus('green'|'orange'|'red'|'blue')@ — and is drawn as a RING AROUND
-- the dot (orange = needed shortly, red = testing now, blue =
-- rebuilding\/restarting; nothing at all when it's safe, so the ring only ever
-- means \"hands off\").  Two independent signals, two independent parts of one
-- indicator: the shape says what the sessions are doing, the ring says whether
-- the UI is yours.  Same ring on the menu-bar item (leksah-mac-menu.m), and the
-- state is spelled out in the last line of the hover list either way.
--
-- The ring is why the dot is a WRAPPER with an inner @.shape@ child: a CSS
-- @clip-path@ clips everything its element paints, pseudo-elements and outline
-- included, so a triangle would have eaten a ring drawn on the same element.
statusLightJs :: Text
statusLightJs = T.unlines
  [ "(function(){"
  -- el = the wrapper (carries the coordination ring), shapeEl = its inner
  -- .shape child (carries the live-session shape); state = the coordination
  -- state.
  , "  var el = null, shapeEl = null, countEl = null, state = 'green', timer = null;"
  -- The live-session state (what the dot draws), its summary line and rows,
  -- pushed by the reflex network; 'none' until the first push, a tick after
  -- boot.
  , "  var claude = 'none', claudeTip = 'No agents running', claudeCount = 0, rows = [];"
  -- rowsSrc = the rows' JSON as last pushed (parsed again only when it changes).
  , "  var rowsSrc = '[]';"
  -- The hover list (popEl, a child of the dot so moving into it keeps the dot
  -- hovered), its pending close, and what it was last built from (renderedKey:
  -- a push that changes nothing it shows leaves its DOM alone).
  , "  var popEl = null, popOpen = false, popTimer = null, renderedKey = null;"
  -- Runs BEFORE mainWidgetWithCss rebuilds <body>, which detaches anything we
  -- append now — so (re)create the dot on demand and keep it in whatever <body>
  -- is current, preserving the colour across a rebuild.
  , "  function ensure(){"
  , "    if (el && el.isConnected) return el;"
  , "    if (!document.getElementById('leksah-status-light-css')) {"
  , "      var css = document.createElement('style');"
  , "      css.id = 'leksah-status-light-css';"
  , "      css.textContent ="
  -- The wrapper carries the coordination ring; the inner .shape carries the
  -- session shape.  Sized so the shape sits exactly where the bare dot used to
  -- (18px box at top:3/right:8 = the old 14px box at top:5/right:10), with 2px
  -- of clearance for the ring.
  -- pointer-events:auto ONLY so hovering opens the session list (the dot has
  -- no click action of its own).  It does not steal the title-bar drag: the
  -- native drag watches NSEvents, not DOM hit-testing (see
  -- leksah_configure_titlebar).
  -- NO transition on the ring: WebKit freezes transitions while the window is
  -- occluded, so a fading-in ring would still be invisible when you looked at a
  -- background window — measured (the computed box-shadow sat at the
  -- transition's transparent start value indefinitely).  A hands-off signal
  -- appears at once.
  , "        '#leksah-status-light{position:fixed;top:3px;right:8px;width:18px;height:18px;'+"
  , "        'z-index:2147483647;pointer-events:auto;border-radius:50%}'+"
  , "        '#leksah-status-light .shape{position:absolute;left:2px;top:2px;'+"
  -- Own compositor layer so the glow never forces repaints of content beneath.
  , "        'width:14px;height:14px;opacity:.95;transform:translateZ(0);'+"
  , "        'transition:background .15s,filter .15s}'+"
  -- One shape per state, matching the menu-bar item AND the workspace tree's
  -- badge colours (#f85149 / #d29922 / #3fb950): triangle=needs you,
  -- diamond=working, circle=idle, ring=nothing running.  The glow uses
  -- filter:drop-shadow (not box-shadow) so it follows the clipped shape.
  , "        '#leksah-status-light .shape.c-waiting{background:#f85149;'+"
  , "        'clip-path:polygon(50% 2%,98% 96%,2% 96%);'+"
  , "        'filter:drop-shadow(0 0 1px rgba(0,0,0,.55)) drop-shadow(0 0 5px #f85149)}'+"
  , "        '#leksah-status-light .shape.c-busy{background:#d29922;'+"
  , "        'clip-path:polygon(50% 0,100% 50%,50% 100%,0 50%);'+"
  , "        'filter:drop-shadow(0 0 1px rgba(0,0,0,.55)) drop-shadow(0 0 4px #d29922)}'+"
  , "        '#leksah-status-light .shape.c-idle{background:#3fb950;border-radius:50%;'+"
  , "        'filter:drop-shadow(0 0 1px rgba(0,0,0,.55)) drop-shadow(0 0 4px #3fb950)}'+"
  -- Nothing running: a hollow disc in a grey that reads on either theme, and no
  -- glow — it must not draw the eye.
  , "        '#leksah-status-light .shape.c-none{background:transparent;border-radius:50%;'+"
  , "        'opacity:.6;box-shadow:inset 0 0 0 2px rgba(140,140,140,.9)}'+"
  -- The coordination ring, drawn around the whole dot: an agent has claimed the
  -- UI.  No class (and so no ring) while it's safe — the ring appearing at all
  -- is the signal.  Its own soft glow keeps it legible over toolbar content.
  , "        '#leksah-status-light.coord-orange{box-shadow:inset 0 0 0 2px #ff9500,'+"
  , "        '0 0 5px rgba(255,149,0,.75)}'+"
  , "        '#leksah-status-light.coord-red{box-shadow:inset 0 0 0 2px #ff3b30,'+"
  , "        '0 0 6px rgba(255,59,48,.8)}'+"
  , "        '#leksah-status-light.coord-blue{box-shadow:inset 0 0 0 2px #0a84ff,'+"
  , "        '0 0 6px rgba(10,132,255,.8)}'+"
  -- How many sessions are in the state the shape is showing, to the LEFT of the
  -- dot (its right side is the window edge).  Anchored by `right`, with no width,
  -- so it grows leftwards into empty toolbar as the count gets wider.  A SIBLING
  -- of .shape, never the same element: .shape's clip-path clips everything that
  -- element paints, text included.  pointer-events:none so the dot keeps the
  -- hover text (and nothing steals the title-bar drag).  Only the non-green
  -- states get a class, so idle/none simply have nothing to draw.
  , "        '#leksah-status-light .count{position:absolute;right:20px;top:0;'+"
  , "        'height:18px;line-height:18px;font-size:11px;font-weight:600;'+"
  , "        'font-variant-numeric:tabular-nums;pointer-events:none;'+"
  , "        'white-space:nowrap;text-shadow:0 0 2px rgba(0,0,0,.55)}'+"
  , "        '#leksah-status-light .count.c-waiting{color:#f85149}'+"
  , "        '#leksah-status-light .count.c-busy{color:#d29922}'+"
  -- The hover list: what the menu-bar item's menu lists, in the page — each
  -- session's face, its state shape (the same three shapes and colours as the
  -- dot), its label and directory.  Opens BELOW the 28px title bar
  -- (kLeksahTitlebarHeight): a mouse-down inside that strip is the native
  -- window drag's, so a row there could never be clicked.  Themed from the
  -- palette variables, and bounded by the viewport so it never leaves the
  -- window.
  , "        '#leksah-status-pop{position:fixed;top:30px;right:6px;display:none;'+"
  , "        'min-width:min(220px,calc(100vw - 12px));max-width:min(460px,calc(100vw - 12px));'+"
  , "        'max-height:calc(100vh - 38px);overflow-y:auto;overflow-x:hidden;'+"
  , "        'box-sizing:border-box;padding:4px 0;border-radius:8px;'+"
  , "        'background:var(--leksah-surface);color:var(--leksah-fg);'+"
  , "        'border:1px solid var(--leksah-border-control);'+"
  , "        'box-shadow:0 6px 20px var(--leksah-shadow-drop);'+"
  , "        'font:12px/1.35 -apple-system,system-ui,sans-serif;text-align:left;cursor:default}'+"
  , "        '#leksah-status-pop.open{display:block}'+"
  , "        '#leksah-status-pop .hd{padding:3px 10px 5px;margin-bottom:3px;font-weight:600;'+"
  , "        'color:var(--leksah-fg-dim);border-bottom:1px solid var(--leksah-border-faint);white-space:nowrap}'+"
  , "        '#leksah-status-pop .row{display:flex;align-items:center;gap:7px;'+"
  , "        'padding:3px 10px;white-space:nowrap;cursor:pointer}'+"
  , "        '#leksah-status-pop .row:hover{background:var(--leksah-hover)}'+"
  , "        '#leksah-status-pop .g{flex:none;width:10px;height:10px;box-sizing:border-box}'+"
  , "        '#leksah-status-pop .g.c-waiting{background:#f85149;clip-path:polygon(50% 2%,98% 96%,2% 96%)}'+"
  , "        '#leksah-status-pop .g.c-busy{background:#d29922;clip-path:polygon(50% 0,100% 50%,50% 100%,0 50%)}'+"
  , "        '#leksah-status-pop .g.c-idle{background:#3fb950;border-radius:50%}'+"
  , "        '#leksah-status-pop .face{flex:none;width:18px;height:18px;display:block}'+"
  , "        '#leksah-status-pop .lbl{flex:1 1 auto;min-width:0;overflow:hidden;text-overflow:ellipsis}'+"
  , "        '#leksah-status-pop .lbl b{font-weight:600}'+"
  , "        '#leksah-status-pop .dir{flex:0 1 auto;max-width:40%;overflow:hidden;'+"
  , "        'text-overflow:ellipsis;color:var(--leksah-fg-dim)}'+"
  , "        '#leksah-status-pop .coord{padding:5px 10px 3px;margin-top:3px;font-weight:600;'+"
  , "        'border-top:1px solid var(--leksah-border-faint);white-space:nowrap}'+"
  , "        '#leksah-status-pop .coord.coord-orange{color:#ff9500}'+"
  , "        '#leksah-status-pop .coord.coord-red{color:#ff3b30}'+"
  , "        '#leksah-status-pop .coord.coord-blue{color:#0a84ff}';"
  , "      (document.head || document.documentElement).appendChild(css);"
  , "    }"
  , "    el = document.createElement('div');"
  , "    el.id = 'leksah-status-light';"
  , "    shapeEl = document.createElement('div');"
  , "    el.appendChild(shapeEl);"
  , "    countEl = document.createElement('div');"
  , "    el.appendChild(countEl);"
  , "    popEl = document.createElement('div');"
  , "    popEl.id = 'leksah-status-pop';"
  , "    el.appendChild(popEl);"
  -- A NEW (closed, empty) list: whatever the detached one was doing — open,
  -- closing, what it showed — is not true of this one, or the next hover
  -- would find popOpen still set and open nothing.
  , "    popOpen = false; renderedKey = null;"
  , "    if (popTimer){ clearTimeout(popTimer); popTimer = null; }"
  -- Hover opens the list; leaving the dot AND the list closes it after a
  -- beat, long enough to cross the gap below the title bar.  The list is
  -- the dot's child, so moving into it is not a mouseleave.
  , "    el.addEventListener('mouseenter', function(){ openPop(); });"
  , "    el.addEventListener('mouseleave', function(){ closePopSoon(); });"
  , "    popEl.addEventListener('click', function(ev){"
  , "      var r = ev.target && ev.target.closest && ev.target.closest('.row');"
  , "      if (!r) return;"
  , "      ev.stopPropagation();"
  , "      var sid = r.getAttribute('data-sid');"
  , "      closePop();"
  , "      if (sid && window.leksahShowSession) window.leksahShowSession(sid);"
  , "    });"
  , "    paint();"
  , "    if (document.body) document.body.appendChild(el);"
  , "    return el;"
  , "  }"
  -- Both halves of the indicator, from both states.  Kept out of ensure() so a
  -- state change repaints without rebuilding the element.
  , "  function paint(){"
  , "    if (!el) return;"
  , "    el.className = (state === 'green') ? '' : ('coord-' + state);"
  , "    if (popOpen) renderPop();"
  , "    if (shapeEl) shapeEl.className = 'shape c-' + claude;"
  -- The count only exists for the states that want you; Haskell already sends 0
  -- for idle/none (csCount), so an empty string is all idle/none needs.
  , "    if (countEl) {"
  , "      countEl.className = 'count' + (claudeCount > 0 ? ' c-' + claude : '');"
  , "      countEl.textContent = claudeCount > 0 ? String(claudeCount) : '';"
  , "    }"
  , "  }"
  -- The coordination line, worded exactly as the menu-bar item's menu line
  -- (leksah_coord_line in leksah-mac-menu.m) — and, like it, EMPTY while it's
  -- safe: the line exists only to say hands off, so the hover text is otherwise
  -- purely about the sessions.
  , "  function coordText(){"
  , "    if (state === 'orange') return 'Leksah: an agent needs it shortly';"
  , "    if (state === 'red')    return 'Leksah: an agent is testing \\u2014 hands off';"
  , "    if (state === 'blue')   return 'Leksah: an agent is rebuilding/restarting';"
  , "    return '';"
  , "  }"
  -- The hover list, built from the latest push (DOM nodes + textContent, so a
  -- title can't inject markup).  Same order and labels as the menu-bar item's
  -- menu: claudeRowLabel ("Name — title", or whichever half there is), then
  -- the directory's last component.
  --
  -- Rebuilt ONLY when something it shows changed: the reflex network pushes on
  -- every status change, and replacing the rows under the pointer loses the
  -- row's hover tooltip and drops a click whose mousedown and mouseup land on
  -- different nodes.  A real rebuild keeps the scroll position.
  , "  function renderPop(){"
  , "    if (!popEl) return;"
  , "    var key = claudeTip + '\\u0000' + state + '\\u0000' + rowsSrc;"
  , "    if (key === renderedKey) return;"
  , "    renderedKey = key;"
  , "    var top = popEl.scrollTop;"
  , "    popEl.textContent = '';"
  , "    var hd = document.createElement('div');"
  , "    hd.className = 'hd'; hd.textContent = claudeTip;"
  , "    popEl.appendChild(hd);"
  , "    rows.forEach(function(r){"
  , "      var row = document.createElement('div');"
  , "      row.className = 'row';"
  , "      row.setAttribute('data-sid', r.sid || '');"
  , "      var tip = [r.path, r.detail].filter(function(x){ return !!x; }).join('\\n');"
  , "      if (tip) row.title = tip;"
  , "      var g = document.createElement('span');"
  , "      g.className = 'g c-' + (r.state || 'idle');"
  , "      row.appendChild(g);"
  -- No name yet: the plain Claude icon the workspace tree uses for one.
  , "      var f = document.createElement('img');"
  , "      f.className = 'face';"
  , "      f.src = r.face ? 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(r.face)"
  , "                     : '/pics/tree-claude.svg';"
  , "      row.appendChild(f);"
  , "      var l = document.createElement('span');"
  , "      l.className = 'lbl';"
  , "      if (r.name && r.title) {"
  , "        var b = document.createElement('b'); b.textContent = r.name;"
  , "        l.appendChild(b);"
  , "        l.appendChild(document.createTextNode(' \\u2014 ' + r.title));"
  , "      } else l.textContent = r.name || r.title || '';"
  , "      row.appendChild(l);"
  , "      if (r.dir) {"
  , "        var d = document.createElement('span');"
  , "        d.className = 'dir'; d.textContent = r.dir;"
  , "        row.appendChild(d);"
  , "      }"
  , "      popEl.appendChild(row);"
  , "    });"
  , "    var c = coordText();"
  , "    if (c) {"
  , "      var cl = document.createElement('div');"
  , "      cl.className = 'coord coord-' + state; cl.textContent = c;"
  , "      popEl.appendChild(cl);"
  , "    }"
  , "    popEl.scrollTop = top;"
  , "  }"
  , "  function openPop(){"
  , "    if (popTimer){ clearTimeout(popTimer); popTimer = null; }"
  , "    if (popOpen || !popEl) return;"
  , "    popOpen = true; renderPop(); popEl.className = 'open';"
  , "  }"
  , "  function closePop(){"
  , "    if (popTimer){ clearTimeout(popTimer); popTimer = null; }"
  , "    popOpen = false; if (popEl) popEl.className = '';"
  , "  }"
  , "  function closePopSoon(){"
  , "    if (popTimer) clearTimeout(popTimer);"
  , "    popTimer = setTimeout(closePop, 350);"
  , "  }"
  -- Make sure the dot exists, then repaint both halves of it.
  , "  function apply(){ ensure(); paint(); }"
  -- Beep via a NATIVE macOS system sound (the "leksahBeep" script message
  -- handler, see LeksahBeepHandler in leksah-mac-menu.m).  A system sound mixes
  -- with any audio already playing on the machine and never interrupts it —
  -- unlike a Web AudioContext, which grabbed the audio session and silenced
  -- other playback (why the in-page beep had to be disabled).  The handler
  -- exists only on the wkwebview front end; the try/catch no-ops elsewhere.
  , "  function beep(){ try { window.webkit.messageHandlers.leksahBeep.postMessage(1); } catch(e){} }"
  -- Mirror every state change to the native macOS menu-bar status item (the
  -- "leksahStatusItem" handler in leksah-mac-menu.m), so the traffic light is
  -- visible even when leksah is hidden.  try/catch no-ops on the other front
  -- ends, like beep.
  , "  function post(s){ try { window.webkit.messageHandlers.leksahStatusItem.postMessage(String(s)); } catch(e){} }"
  -- A terminal bell (Claude Code's "needs input" signal in a window you're not
  -- viewing): ring the ping, then — once it's had time to sound — SPEAK the
  -- belling terminal's location via the native "leksahSpeak" handler
  -- (NSSpeechSynthesizer, which mixes with other audio just like the ping).
  -- Called from the reflex bell handler with "window <name>, pane <n>".
  , "  window.leksahSpeak = function(t){ try { window.webkit.messageHandlers.leksahSpeak.postMessage(String(t)); } catch(e){} };"
  , "  window.leksahTermBell = function(t){ beep(); setTimeout(function(){ window.leksahSpeak(t); }, 700); };"
  , "  function set(s){ if (timer){ clearTimeout(timer); timer = null; } state = s; apply(); post(s); }"
  , "  window.leksahStatus = set;"
  , "  window.leksahTestStart = function(){"
  , "    if (timer) clearTimeout(timer);"
  , "    state = 'orange'; apply(); post('orange'); beep();"
  , "    timer = setTimeout(function(){ state = 'red'; apply(); post('red'); timer = null; }, 3000);"
  , "  };"
  , "  window.leksahTestEnd = function(){ set('green'); };"
  -- Blue (diamond): Claude is rebuilding/restarting leksah — informational,
  -- distinct from red (an active test).  Set before rebuild-self/restart.
  , "  window.leksahRestarting = function(){ set('blue'); };"
  -- What the dot actually draws: the live Claude sessions, pushed by this
  -- window's reflex network from the shared poll (IDE.Web.ClaudeStatus).  @tip@
  -- is the summary line, @n@ how many sessions are in state @st@ (0 for
  -- idle\/none — the states that get no number), @rowsJson@ the sessions for
  -- the hover list ('claudeStatusRowsJson').
  , "  window.leksahClaudeStatus = function(st, tip, n, rowsJson){"
  , "    claude = st || 'none';"
  , "    if (tip) claudeTip = tip;"
  , "    claudeCount = (typeof n === 'number' && n > 0) ? n : 0;"
  , "    var src = rowsJson || '[]';"
  , "    if (src !== rowsSrc) {"
  , "      rowsSrc = src;"
  , "      try { rows = JSON.parse(src) || []; } catch(e){ rows = []; }"
  , "    }"
  , "    apply();"
  , "  };"
  -- Land the dot in the final <body> (mainWidget replaces an early append) and
  -- keep it there: a MutationObserver re-appends it only when body's children
  -- change (a reflex rebuild detaches it) — no idle timer, silent while idle.
  , "  ensure();"
  -- Sync the menu-bar item with this window's initial state.  Harmless if the
  -- native handler isn't installed yet (the native side seeds green itself).
  , "  post(state);"
  , "  try { new MutationObserver(function(){ ensure(); }).observe(document.body, { childList: true }); } catch(e){}"
  , "})();"
  ]

-- | The native-browser rect reporter.  Every ~250ms, snapshot each
-- @.browser-native@ pane placeholder (rect, CSS px; visibility = attached,
-- non-trivially sized, and no flipper\/context-menu overlay open — a native
-- view always paints ABOVE the DOM, so it must yield to overlays) and post it
-- to the @leksahBrowserFrame@ script-message handler.  The ObjC side
-- (leksah-mac-menu.m) reconciles: creates a real WKWebView over a pane on
-- first sight, tracks its rect\/visibility\/window, and destroys it once its
-- bid stops reporting (the element left the DOM — pane closed).  After the
-- last pane closes we keep posting empty snapshots for a few seconds so that
-- absence-GC can run; with no panes (and none recently) the tick is a no-op,
-- so the loop is dormant on front ends without native browsers.
--
-- The snapshot also carries the current light\/dark mode (the same
-- @matchMedia('(prefers-color-scheme: dark)')@ signal the rest of the UI
-- themes from, see 'themeSwitchJs'), which the ObjC side turns into an
-- explicit @NSAppearance@ on each browser view so pages inside a pane report
-- the same @prefers-color-scheme@ as leksah itself.  Riding the existing
-- snapshot means new views are born with the right appearance and an OS
-- appearance flip reaches them within one tick — no extra plumbing.
--
-- The same message handler also carries the KEYBOARD HAND-OVER, in both
-- directions, because a native view and the page are two separate first
-- responders and only one of them can have the keys:
--
--   * native → page: a click in a browser view can't reach the DOM, so the
--     native side calls @leksahBrowserActivate(bid)@, which replays it as the
--     bubbling @focusin@ a click on any other pane produces — so the tab float,
--     @lwFocused@ and the pane ring all move exactly as they normally do.
--   * page → native: a trusted @focusin@ on a pane container that holds a
--     browser placeholder posts @{focus: bid}@ (the view takes the first
--     responder); any other trusted @focusin@ posts @{release: wid}@ (the main
--     webview takes it back from that window's browser views).  Without the
--     release, flipping from a browser pane to a terminal moved the ring but
--     left the keystrokes going to the web page.
browserNativeReporterJs :: Text
browserNativeReporterJs = T.unlines
  [ "(function(){"
  , "  if (!(window.webkit && window.webkit.messageHandlers"
  , "        && window.webkit.messageHandlers.leksahBrowserFrame)) return;"
  , "  var H = window.webkit.messageHandlers.leksahBrowserFrame;"
  -- ── Keyboard hand-over between the page and the native views ──────────
  -- A click inside a native view never reaches the DOM, so the native side
  -- reports it here (leksah_browser_notify_activate) and we replay it as the
  -- synthetic focusin a real click on the pane would have bubbled: the
  -- document listener floats the tab (focusTabJs) and the leaf listener sets
  -- lwFocused (TerminalCC) — one dispatch, and every activation consumer
  -- behaves exactly as it does for every other kind of pane.
  , "  window.leksahBrowserActivate = function(bid){"
  , "    var el = document.querySelector('.browser-native[data-bid=\"' + bid + '\"]');"
  , "    if (!el) return;"
  -- The keys are in the page now, so a caret left in this pane's own address
  -- bar is a lie — and it would also read as \"the chrome wants the keyboard\"
  -- to the visibility self-heal below.
  , "    var ae = document.activeElement;"
  , "    if (ae && ae.blur && ae.closest"
  , "        && ae.closest('.browser') === el.closest('.browser')) ae.blur();"
  , "    try { el.dispatchEvent(new FocusEvent('focusin', {bubbles: true})); } catch(e){}"
  , "  };"
  , "  window.leksahBrowserFocusNative = function(bid){"
  , "    try { H.postMessage({focus: bid}); } catch(e){}"
  , "  };"
  -- \"the page needs the keyboard NOW\" — for keyboard UI that can't wait for
  -- the reporter tick to notice it (the flipper: see 'flipperVisibleD').
  , "  window.leksahBrowserRelease = function(){"
  , "    try { H.postMessage({release: (window.leksahWindowId || 0)}); } catch(e){}"
  , "  };"
  -- The other direction: DOM focus moving is how the page says the keyboard is
  -- ITS again, so take the first responder back from whichever browser view
  -- holds it.  Who gives it TO a view is decided in one place only — the pane
  -- widget's focus pulse ('IDE.Web.Widget.Browser'), which knows whether the
  -- pane wants its page or its (empty) address bar; a rule here would race it,
  -- since the tab-body focus below lands 0.2s BEFORE the widget's pulse and a
  -- fresh pane would lose its address bar to its blank page.
  --
  -- Two exemptions: focus on a pane CONTAINER that holds a browser placeholder
  -- (the tab body a select focuses, a view leaf) is the pane itself being
  -- activated, not the page asking for the keyboard — releasing there would
  -- yank it straight back out of the view; and !isTrusted skips our own
  -- dispatch above, so a click in a native view doesn't bounce the keyboard
  -- into the page.  __lkNbAny keeps the listener idle until a pane exists.
  , "  document.addEventListener('focusin', function(e){"
  , "    if (!e.isTrusted || !window.__lkNbAny) return;"
  , "    var t = e.target;"
  , "    if (!(t && t.matches && t.querySelector)) return;"
  , "    var isPaneBox = t.matches('.tab[data-tabkey]')"
  , "                    || t.matches('.terminal-cc-leaf[data-leaf]');"
  , "    if (isPaneBox && t.querySelector('.browser-native')) return;"
  , "    try { H.postMessage({release: (window.leksahWindowId || 0)}); } catch(e){}"
  , "  }, true);"
  -- Should this pane's view hold the keyboard?  Read straight off the classes
  -- the model drives: the enclosing tab is the selected one and the enclosing
  -- split leaf (if any) is the focused one — plus two abstentions.  DOM focus
  -- in this pane's own chrome means the address bar wants the keys; DOM focus
  -- in ANY text control means the page is being typed into (a terminal's xterm
  -- textarea, an editor, a filter box), and taking the keyboard out of a live
  -- caret is never worth it — the pane's own click or select pulse will hand
  -- the keys over when the user actually goes there.
  , "  function isActiveBrowserPane(el){"
  , "    var tab = el.closest('.tab');"
  , "    if (tab && !tab.classList.contains('tab-active')) return false;"
  , "    var leaf = el.closest('.terminal-cc-leaf');"
  , "    if (leaf && !leaf.querySelector('.pane-chrome.active')) return false;"
  , "    var ae = document.activeElement;"
  , "    if (ae && ae.closest && ae.closest('.browser') === el.closest('.browser'))"
  , "      return false;"
  , "    if (ae && ae.matches"
  , "        && ae.matches('input, textarea, select, [contenteditable=\"true\"]'))"
  , "      return false;"
  , "    return true;"
  , "  }"
  , "  function hasPage(bid){"
  , "    var s = (window.__lkNb || {})[bid];"
  , "    return !!(s && s.u && s.u !== 'about:blank');"
  , "  }"
  , "  var wanted = {};"
  , "  var emptyLeft = 0;"
  , "  setInterval(function(){"
  , "    try {"
  , "      var els = document.querySelectorAll('.browser-native');"
  , "      window.__lkNbAny = els.length > 0;"
  , "      if (els.length === 0 && emptyLeft <= 0) return;"
  , "      emptyLeft = els.length > 0 ? 20 : (emptyLeft - 1);"
  , "      var fl = document.querySelector('.flipper');"
  , "      var overlay = (fl && getComputedStyle(fl).display !== 'none')"
  , "                    || !!document.querySelector('.context-menu')"
  -- The status light's session list (statusLightJs) opens over the top-right
  -- of the window, where a browser pane may well be.
  , "                    || !!document.querySelector('#leksah-status-pop.open');"
  , "      var panes = [];"
  , "      els.forEach(function(el){"
  , "        var bid = parseInt(el.getAttribute('data-bid'), 10);"
  , "        if (isNaN(bid)) return;"
  , "        var r = el.getBoundingClientRect();"
  -- Hidden wide0 tabs keep display:block and hide via visibility:hidden
  -- (.tab-hidden), so offsetParent alone misses a tab switch entirely (the
  -- native view stayed painted over the newly-selected tab).  Check computed
  -- visibility AND that the pane is actually the topmost thing at its centre
  -- (elementFromPoint) — which also yields to any DOM stacked above it.
  , "        var vis = !overlay && el.offsetParent !== null"
  , "                  && r.width > 4 && r.height > 4"
  , "                  && getComputedStyle(el).visibility !== 'hidden';"
  , "        if (vis) {"
  , "          var hit = document.elementFromPoint(r.left + r.width/2,"
  , "                                              r.top + r.height/2);"
  , "          vis = !!(hit && el.contains(hit));"
  , "        }"
  -- The view's own page zoom, as a RATIO — the natural unit for a web page,
  -- where the rest of leksah works in px.  Two things multiply into it: the
  -- pane's font override relative to the monospace preference (⌥⌘=/⌥⌘− on a
  -- browser pane), and the window's page zoom, since the native view is a
  -- sibling of the page rather than part of it and so is not scaled by the CSS
  -- `zoom` that scales everything else.  Computed here because both operands
  -- are already published to the page.
  , "        var ps = parseFloat(getComputedStyle(el)"
  , "                   .getPropertyValue('--leksah-mono-size')) || 0;"
  , "        var gs = window.__leksahMonoSize || 13;"
  , "        var pz = (ps > 0 && gs > 0) ? (ps / gs) : 1;"
  , "        var z = pz * (window.leksahZoom ? window.leksahZoom() : 1);"
  , "        panes.push({bid: bid, x: Math.round(r.left), y: Math.round(r.top),"
  , "                    w: Math.round(r.width), h: Math.round(r.height),"
  , "                    vis: !!vis, z: z});"
  -- Hand the keyboard to the view on the RISING EDGE of \"this pane should have
  -- it\" — never on every tick, so a wrong answer can't fight the page for the
  -- keys, it can only lose them once.  The edge covers what the widget's select
  -- pulse can't: a page that finishes loading in the already-active pane (at
  -- restore the view is recreated and its page commits AFTER the pulse), and a
  -- flipper that hid every pane and then landed back on the pane it started
  -- from (no select pulse at all).
  , "        var want = vis && isActiveBrowserPane(el) && hasPage(bid);"
  , "        if (want && !wanted[bid]) window.leksahBrowserFocusNative(bid);"
  , "        wanted[bid] = want;"
  , "      });"
  , "      var dark = true;"
  , "      try { dark = window.matchMedia('(prefers-color-scheme: dark)').matches; } catch(e){}"
  , "      window.webkit.messageHandlers.leksahBrowserFrame.postMessage("
  , "        {wid: (window.leksahWindowId || 0), dark: !!dark, panes: panes});"
  , "    } catch(e){}"
  , "  }, 250);"
  , "})();"
  ]

-- | @window.leksahSelectRegion()@: the permission-free region picker.  Shows a
-- drag overlay over the leksah window; on mouse-up it removes itself and reports
-- the selected rectangle (viewport CSS px = the WKWebView snapshot coordinate
-- system) to @window.__leksahRegionResult@ as @\"x,y,w,h\"@ (empty on cancel /
-- Esc / a too-small drag).  Reported after two rAFs so the overlay is gone from
-- the painted frame the snapshot then captures.  The reflex side (see the region
-- grab bridge) installs __leksahRegionResult and does the native snapshot.
regionSelectJs :: Text
regionSelectJs = T.unlines
  [ "window.leksahSelectRegion = function(){"
  , "  if (window.__leksahRegionActive) return; window.__leksahRegionActive = true;"
  , "  var ov = document.createElement('div');"
  , "  ov.style.cssText = 'position:fixed;inset:0;z-index:2147483646;cursor:crosshair;background:var(--leksah-scrim-faint)';"
  , "  var box = document.createElement('div');"
  , "  box.style.cssText = 'position:fixed;border:1px solid #4a90d9;background:rgba(74,144,217,0.15);pointer-events:none;display:none';"
  , "  document.body.appendChild(ov); document.body.appendChild(box);"
  , "  var sx=0, sy=0, dragging=false;"
  , "  function report(s){"
  , "    ov.remove(); box.remove();"
  , "    document.removeEventListener('keydown', onKey, true);"
  , "    window.__leksahRegionActive = false;"
  , "    requestAnimationFrame(function(){ requestAnimationFrame(function(){"
  , "      if (window.__leksahRegionResult) window.__leksahRegionResult(s); }); });"
  , "  }"
  , "  function onKey(e){ if (e.key === 'Escape'){ e.preventDefault(); report(''); } }"
  , "  document.addEventListener('keydown', onKey, true);"
  , "  function b4(e){ return { x:Math.min(sx,e.clientX), y:Math.min(sy,e.clientY),"
  , "                           w:Math.abs(e.clientX-sx), h:Math.abs(e.clientY-sy) }; }"
  , "  ov.addEventListener('mousedown', function(e){ dragging=true; sx=e.clientX; sy=e.clientY; box.style.display='block'; e.preventDefault(); });"
  -- 'b4' is VISUAL (pointer coordinates), which is exactly what 'report' below
  -- must stay in — it becomes an NSMakeRect for the native snapshot, and one
  -- CSS px is still one window point at any zoom.  Only the rubber-band, which
  -- is drawn with CSS lengths, converts to LOCAL.
  , "  ov.addEventListener('mousemove', function(e){ if(!dragging) return;"
  , "    var b=b4(e), z=window.leksahZoom();"
  , "    box.style.left=(b.x/z)+'px'; box.style.top=(b.y/z)+'px';"
  , "    box.style.width=(b.w/z)+'px'; box.style.height=(b.h/z)+'px'; });"
  , "  ov.addEventListener('mouseup', function(e){ if(!dragging){ report(''); return; } dragging=false;"
  , "    var b=b4(e); if(b.w<3||b.h<3){ report(''); return; }"
  , "    report(Math.round(b.x)+','+Math.round(b.y)+','+Math.round(b.w)+','+Math.round(b.h)); });"
  , "};"
  ]

-- | A snapped pane's stable key, @\"tid:pid\"@ (e.g. @\"1:%5\"@), shared between
-- the reflex set, the JS snap-rect map, and the native window bindings.
-- | @sessionId:paneId@, e.g. @$3:%7@ (the session id has no colon, so the first
-- colon splits them).
paneKey :: (Text, Text) -> Text
paneKey (n, pid) = n <> ":" <> pid

parsePaneKey :: Text -> Maybe (Text, Text)
parsePaneKey t = case T.breakOn ":" t of
    (a, b) | not (T.null b) -> Just (a, T.drop 1 b)
    _ -> Nothing

main
  :: forall t m . MonadWidget t m
  => Bool             -- ^ render the web menu bar (hidden when there's a native menu)
  -> Bool             -- ^ native mac title bar (the toolbar occupies the title bar)
  -> WindowId         -- ^ which OS window this reflex network drives
  -> Ctx t
  -> m (Event t AppAction)
main showMenubar macTitlebar wid ctx = mdo
  let widN = case wid of WindowId n -> n   -- this window's id as an Int (for JS)
      -- The UI model slice (windows/tabs/splits/AI bindings) — the piece of
      -- the old whole-IDE Dynamic every widget below actually read.
      ide = cUi ctx
      -- The live settings; field access goes through the section records.
      prefsD = cCfg ctx
      externalEditorCmd cfg = case ecEditor (cfgEditor cfg) of
          EditorExternal cmd -> cmd
          _                  -> ""
      useMonaco cfg = ecEditor (cfgEditor cfg) == EditorMonaco
  -- Handoff readiness: when this process is the successor, touch the ready file
  -- once window 0's DOM has built, so the supervisor loop knows it may retire
  -- the predecessor (see IDE.Web.Handoff).  Harmless / no-op otherwise.
  when (isHandoffSuccessor && widN == 0) $ do
    handoffPb <- getPostBuild
    performEvent_ (liftIO signalHandoffReady <$ handoffPb)
  -- This OS window's slice of the shared per-window state (used here for the root
  -- CSS classes and the toolbar's visibility indicators, and inside the inner
  -- widget for wide0 ownership).  Defined in main's outer scope so rootAttrD —
  -- which wraps the inner widget — can read it.
  myWinD <- holdUniqDyn (M.findWithDefault emptyWebWindow wid . _webWindows <$> ide)
  -- All windows' state (shared) — the global flipper reads other windows' wide0
  -- from here, and the session writer serialises every window from it.
  webWindowsD <- holdUniqDyn (_webWindows <$> ide)
  -- No OS window is ever empty.  A window with no wide0 tabs shows nothing at
  -- all — no tab row, no content, and no way to get anything back into it — so
  -- the moment its last tab goes the window either CLOSES (there is another to
  -- fall back to) or picks up a fresh Welcome pane.
  --
  -- Two arms, because "empty" arrives two ways.  At BOOT the window may simply
  -- start that way — File ▸ New Window mints an empty 'WebWindow', and a
  -- restored session whose window held only transient tabs (Preferences,
  -- Shortcuts, a previous Welcome) comes up empty too; that always means
  -- Welcome, never close, or ⌘N would create a window and immediately destroy
  -- it.  At RUNTIME the last tab was closed or dragged to another window, and
  -- closing is the right answer — the same thing a browser does when you drag
  -- its last tab out.  The boot check is delayed and then re-gated on the live
  -- value so a restore that lands late can't be papered over with a Welcome.
  --
  -- The SOLE window never closes: 'closeWindowMerge' quits the app on the last
  -- window, and "I closed a pane" must not mean "quit".  Nor does a front end
  -- with no close handler at all (warp) — hence the 'Bool' from
  -- 'requestCloseWindow'; in both cases a Welcome pane is the fallback.
  emptyWinD  <- holdUniqDyn (null . _wwWide0 <$> myWinD)
  emptyPb    <- getPostBuild
  emptyBoot0 <- delay 0.4 emptyPb
  -- A File ▸ New Window window boots into a terminal instead (in the active
  -- project's directory, else home), placed in THIS window by id — not "the
  -- frontmost window", which it need not be by the time tmux answers (key can
  -- move back, or a second ⌘N's window can take it).  If none has turned up a
  -- few seconds later (no tmux), the boot check below falls back to Welcome
  -- after all.
  freshE <- performEvent $ ffor (gate (current emptyWinD) emptyBoot0) $ \_ -> liftIO $ do
    fresh <- atomicModifyIORef' freshWindowsRef (\ws -> (S.delete wid ws, wid `S.member` ws))
    when fresh $ do
      mws <- getGlobalApp >>= traverse (readCell . wsCell . appWorkspace)
      dir <- maybe getHomeDirectory (return . prDir) (mws >>= activeProject)
      openTerminalInDirFor (Just widN) dir
    return fresh
  freshFallbackE <- delay 3 (ffilter id freshE)
  let emptyBootE = gate (current emptyWinD) $
        leftmost [ () <$ ffilter not freshE, () <$ freshFallbackE ]
      -- True = "this is the boot check", i.e. Welcome unconditionally.
      wantWelcomeE = leftmost [ True <$ emptyBootE
                              , False <$ ffilter id (updated emptyWinD) ]
  welcomeMintE <- performEvent $
      ffor (attach (current webWindowsD) wantWelcomeE) $ \(wins, isBoot) ->
        liftIO $ do
          closed <- if isBoot || M.size wins <= 1
                      then return False
                      else requestCloseWindow widN
          if closed
            then return Nothing
            else Just . WelcomeKey <$> nextWelcomeId
  let welcomeOpenE = fmapMaybe id welcomeMintE
  tallVisD  <- holdUniqDyn (_wwTall  <$> myWinD)
  wide1VisD <- holdUniqDyn (_wwWide1 <$> myWinD)
  -- Is this the KEY OS window?  Same predicate as 'isActiveD' (defined far
  -- below, where the session writer needs it); the root class wants it here.
  -- When the app itself loses focus this stays true for the last key window,
  -- which is the macOS "main window" convention and what we want: the mark
  -- comes back on the window you left it in.
  windowKeyD <- holdUniqDyn ((== Just wid) . _activeWindow <$> ide)
  -- A page with no native window behind it (a phone, a browser tab) never
  -- hears from MacMenu/GtkApp that it became key, so it claims key itself when
  -- the user touches or focuses it.  Without this, requests routed to the key
  -- window (an agent card's "bring here", the keymap bridge) would be served by
  -- the Mac's window even though the tap came from the phone.  Native windows
  -- get the same claim; it agrees with what the native side sets.
  (pageTouchedE, firePageTouched) <- newTriggerEvent
  liftJSM $ do
    w <- jsg ("window" :: Text)
    -- Asynchronous: it fires on every press, and nothing waits for it (a
    -- synchronous callback is a blocking round trip on a phone).
    void $ w ^. jss ("leksahPageTouched" :: Text)
      (asyncFunction $ \_ _ _ -> liftIO (firePageTouched ()))
    void $ eval ("if (!window.__leksahTouchHook) { window.__leksahTouchHook = true;"
      <> " var t = function(){ window.leksahPageTouched && window.leksahPageTouched(); };"
      <> " window.addEventListener('pointerdown', t, true);"
      -- Not on a remote page (https): a phone app's web view is focused
      -- as it loads or comes back to the foreground, which is not the
      -- user choosing it over the Mac.  A tap is.
      <> " if (location.protocol !== 'https:') window.addEventListener('focus', t); }" :: Text)
  let claimKeyE = gate (not <$> current windowKeyD) pageTouchedE
  let menuClass = if showMenubar then "" else " no-menubar"
      titlebarClass = if macTitlebar then " mac-titlebar" else ""
      tallClass TallShow     = ""
      tallClass TallAutoHide = " tall-auto"
      tallClass TallHide     = " tall-hide"
      wide1Class TallShow     = ""
      wide1Class TallAutoHide = " wide1-auto"
      wide1Class TallHide     = " wide1-hide"
      -- Side/bottom pane visibility is now per-OS-window (from this window's
      -- WebWindow), not the global prefs.
      -- window-unfocused: everything that says "the active pane is HERE" is
      -- a statement about where the keyboard is, and the keyboard is in one
      -- OS window at a time — so only the key window draws it (terminalCss
      -- ".leksah.window-unfocused").
      rootAttrD = (\tv wv key ->
          "class" =: ("leksah" <> menuClass <> titlebarClass
                      <> tallClass tv <> wide1Class wv
                      <> (if key then "" else " window-unfocused"))
            <> "tabindex" =: "0") <$> tallVisD <*> wide1VisD <*> windowKeyD
  (top, topEvents) <- elDynAttr' "div" rootAttrD $ mdo
    -- The active pane's soft outward glow: ONE fixed overlay whose position
    -- is tied to the active chrome element (anchor-name --leksah-active-pane,
    -- declared by the .active/.tab-active CSS rules) purely by CSS anchor
    -- positioning — no JS measurement anywhere.  With no anchor on screen the
    -- anchor()/anchor-size() fallbacks park it offscreen at zero size.  See
    -- terminalCss ".leksah-pane-glow".
    elAttr "div" ("class" =: "leksah-pane-glow") blank
    -- …and the per-area variants: tall (anchors --leksah-active-pane-tall;
    -- no border-left, side tabs sit on the screen's left edge) and wide1
    -- (anchors --leksah-active-pane-wide1).  Split per area so each area's
    -- ring and glow can differ (the tall one draws no left border at the
    -- screen edge); anchors follow the auto-hide reveals' transforms, so
    -- none of them needs transform rules of its own.
    elAttr "div" ("class" =: "leksah-pane-glow glow-tall") blank
    elAttr "div" ("class" =: "leksah-pane-glow glow-wide1") blank
    -- The active pane's 1px left ring line, as its own anchored overlay
    -- (--leksah-active-left-line, declared only by active markers provably
    -- NOT flush with the area's left edge): the glow's own border-left is
    -- suppressed whenever the side column is hidden (no line at screen
    -- edges), and this element supplies the line for the interior-edge
    -- actives that must keep it.  See terminalCss ".leksah-pane-left-line".
    elAttr "div" ("class" =: "leksah-pane-left-line") blank
    keymapDomE <- keymapWidget showMenubar top
    -- Commands with no 'IDEAction' are handled by matching the keymap event
    -- stream (flipper, next/previous error, focus-alert, …).  The DOM listener
    -- can't see key events while focus is inside a browser pane's cross-origin
    -- iframe, so the native menus carry real key equivalents for them and
    -- inject the command here via the keymap bridge ('IDE.Web.KeymapRequest',
    -- routed to the active window).  Web-menubar clicks of the same commands
    -- (warp front end, where there is no native menu) join through
    -- 'menubarStreamE' below.  Every downstream extractor sees one stream.
    (keymapBridgeE, fireKeymapCmd) <- newTriggerEvent
    let keymapE = leftmost
          [ keymapDomE
          , KeymapCommand <$> leftmost [keymapBridgeE, menubarStreamE] ]
    -- The web menu bar is suppressed when a native menu is present
    -- (leksah-wkwebview); its command events then simply never fire.
    -- Built in every front end: where the native menu bar exists it stays
    -- hidden (CSS), except in narrow mode, where ☰ opens it as a drop-down.
    menubarE   <- menubarWidget
    -- The active-pane details shown in the toolbar strip (after the toggle,
    -- sliding right when the buttons are shown): the same label and icon the
    -- FLIPPER gives the pane ('flipPaneLabel' / 'flipIconSrc' — a terminal
    -- window tab shows "session · window · pane" with the state-carrying tmux
    -- window icon), plus a dim full path for file/checkout-backed tabs.
    let activePaneInfoD = (\mk lws names tree ->
          case mk of
            Nothing -> Nothing
            Just k  ->
              let fullOf k' = case k' of
                    EditorKey f    -> T.pack f
                    GitLogKey d _  -> T.pack d
                    ReviewKey d    -> T.pack d
                    PlanKey d _    -> T.pack d
                    CompareKey d _ -> T.pack d
                    _              -> ""
                  -- A terminal pane's "full path" is its working directory
                  -- (tmux #{pane_current_path}, polled with the tree).
                  panePathOf s w p = fromMaybe "" $ do
                    (_, wins) <- M.lookup s tree
                    win <- find ((== w) . twIndex) wins
                    pn  <- find ((== p) . tpIndex) (twPanes win)
                    pure (tpPath pn)
              in Just $ case k of
                   LeksahWinKey n | Just lw <- M.lookup n lws ->
                     case lwSession lw of
                       -- Session-backed: THIS window's focused tmux window
                       -- and its active pane, exactly as the flipper would
                       -- list it — not the session's active window, which
                       -- belongs to another tab when tabs share a session
                       -- (every agent's tab, in the Agents session).
                       Just s | Just (w, p) <- (lwFocusedWindow tree lw >>= \win ->
                                  (,) (twIndex win) . tpIndex <$> windowActivePane win)
                                <|> activePaneOfSession s tree ->
                         ( flipIconSrc lws tree (FlipPane s w p)
                         , flipPaneLabel s w p tree
                         , panePathOf s w p )
                       -- Views-only window: its focused (or first) view leaf.
                       _ -> case maybe [] (: []) (lwFocused lw)
                                   ++ treeLeafIds (lwTree lw) of
                              (LeafId l : _) ->
                                ( flipIconSrc lws tree (FlipView n l)
                                , flipViewLabel lws names tree n l
                                , maybe "" fullOf (viewKeyOf lws n l) )
                              [] -> (Nothing, tabLabelText k names, "")
                   _ -> ( flipIconSrc lws tree (FlipTab k)
                        , tabLabelText k names, fullOf k ))
          <$> activePaneD <*> leksahWindowsD' <*> terminalNamesD <*> allTreeD
    activePaneInfoD' <- holdUniqDyn activePaneInfoD
    -- The active PROJECT follows the active pane: the project of whatever the
    -- key window's focused pane shows becomes the active one — including a
    -- terminal's working directory, which the tree poll keeps current, so a
    -- `cd` into another project switches too.  A path in a project the
    -- workspace doesn't have opens that project as a temporary one, and a
    -- temporary project goes again once no pane anywhere shows anything in
    -- it ('workspaceFollowPath' / 'workspaceSweepTemporary').  Both run
    -- off-frame (detection reads the disk).
    followD <- holdUniqDyn $
        (\key mk ui tree -> if key then mk >>= panePathOfKey ui tree else Nothing)
          <$> windowKeyD <*> activePaneD <*> ide <*> allTreeD
    followPb <- getPostBuild
    performEvent_ $ ffor (fmapMaybe id (leftmost [updated followD, tag (current followD) followPb]))
      $ \p -> liftIO . void . forkIO $ withApp $ \app -> do
          home <- getHomeDirectory
          workspaceFollowPath (appWorkspace app) [home] p
    usedPathsD <- holdUniqDyn $ referencedPaths <$> ide <*> paneTreeD
    -- A `cd` changes nothing tmux tells leksah about, so the tree would only
    -- catch up on the next unrelated refresh: while this is the key window
    -- and its focused pane is a terminal, look at that pane's directory every
    -- 2s, and re-read the tree (which the two above follow) when it moved.
    cwdTickE <- tickLossyFromPostBuildTime 2
    let cwdPaneD = (\key mk ui tree -> if key then mk >>= focusedTmuxPane ui tree else Nothing)
          <$> windowKeyD <*> activePaneD <*> ide <*> paneTreeD
    (cwdMovedE, fireCwdMoved) <- newTriggerEvent
    performEvent_ $ ffor (fmapMaybe id (tag (current cwdPaneD) cwdTickE)) $ \p ->
      liftIO . void . forkIO $ do
        now <- paneCurrentPath (tpId p)
        when (maybe False ((/= tpPath p) . T.pack) now) $ fireCwdMoved ()
    performEvent_ $ ffor (fmapMaybe id (updated usedPathsD)) $ \ps ->
      liftIO . void . forkIO $ withApp $ \app ->
        workspaceSweepTemporary (appWorkspace app) (S.toList ps)
    toolbarE   <- toolbarWidget ctx tallVisD wide1VisD $
      void . dyn $ ffor activePaneInfoD' $ \case
        Nothing -> return ()
        Just (mIcon, label, full) -> do
          mapM_ (\src -> elAttr "img" ("class" =: "tab-icon" <> "src" =: src) (pure ()))
                mIcon
          elAttr "span" ("class" =: "toolbar-pane-label"
                      <> "title" =: (if T.null full then label else full)) (text label)
          unless (T.null full) $
            elAttr "span" ("class" =: "toolbar-pane-path") (text full)
    -- Transparent, click-through overlays over the side pane / bottom bar that
    -- draw the divider line next to the editor area and (via CSS :has focus) a
    -- drop shadow when one of that panel's panes is active — see layoutCss.
    elAttr "div" ("class" =: "tall-divider") (pure ())
    elAttr "div" ("class" =: "wide1-divider") (pure ())
    -- A click-through box over the whole editor (wide0) grid cell, so JS can
    -- measure that cell even when the window has no wide0 tab at all — see
    -- 'wide0AreaRect' (the cross-window drag's empty-window drop target) and
    -- the .wide0-anchor rule in "IDE.Web.Layout".
    elAttr "div" ("class" =: "wide0-anchor") (pure ())
    -- The auto-hide activation strip: an invisible 3px zone over the editor's left
    -- padding whose hover re-opens the collapsed side pane (see layoutCss).
    elAttr "div" ("class" =: "tall-sensor") (pure ())
    -- The Open / Open Project commands (from the toolbar or web menubar) show the
    -- native open panels.  (The native macOS menu triggers these directly.)
    let panelCmdE = leftmost
          [ fmapMaybe (^? _ToolbarCommand) toolbarE
          , fmapMaybe (^? _MenubarCommand) menubarE ]
        -- Web-menubar clicks of the stream-handled commands (no 'IDEAction';
        -- see keymapBridgeE above) — without this they would be no-ops on the
        -- front ends that show the web menubar.
        menubarStreamE = fmapMaybe (\c -> case c of
          CommandFlipDown      -> Just c
          CommandFlipUp        -> Just c
          CommandNextError     -> Just c
          CommandPreviousError -> Just c
          CommandFocusAlert    -> Just c
          CommandNewTerminal   -> Just c
          _                    -> Nothing) panelCmdE
    performEvent_ $ ffor panelCmdE $ \case
      CommandFileOpen          -> liftIO runOpenFilePanel
      _                        -> return ()
    -- The web toolbar/menubar's Preferences command, ⌘, (keymap), or the native
    -- macOS app-menu "Settings…" item (via the bridge) opens the Preferences pane.
    (prefsBridgeE, firePrefsReq) <- newTriggerEvent
    -- The native menu's "Keyboard Shortcuts…" item (Mac/Win32/Gtk) can't touch
    -- reflex state, so it drops a token drained here (mirrors prefsBridgeE).
    (shortcutsBridgeE, fireShortcutsReq) <- newTriggerEvent
    let showPrefsE = leftmost
          [ fmapMaybe (\case CommandShowPreferences -> Just (); _ -> Nothing) panelCmdE
          , fmapMaybe (\e -> case e ^? _KeymapCommand of
                               Just CommandShowPreferences -> Just (); _ -> Nothing) keymapE
          , prefsBridgeE ]
        -- The Edit ▸ Keyboard Shortcuts command, ⌘/ (keymap), or the native menu
        -- item (via the bridge) opens the read-only cheat-sheet pane, like Preferences.
        showShortcutsE = leftmost
          [ fmapMaybe (\case CommandShowShortcuts -> Just (); _ -> Nothing) panelCmdE
          , fmapMaybe (\e -> case e ^? _KeymapCommand of
                               Just CommandShowShortcuts -> Just (); _ -> Nothing) keymapE
          , shortcutsBridgeE ]
        -- AI ▸ Team, the Agents pane's 👥, or `leksah-cmd team` (all via the
        -- keymap command bridge) opens the Team pane.
        showTeamE = leftmost
          [ fmapMaybe (\case CommandShowTeam -> Just (); _ -> Nothing) panelCmdE
          , fmapMaybe (\e -> case e ^? _KeymapCommand of
                               Just CommandShowTeam -> Just (); _ -> Nothing) keymapE ]
    -- View ▸ New Browser Pane, ⌃⌘B (keymap), or the native menu item (via the
    -- bridge): mint a fresh persistent pane id and open its tab.  A terminal
    -- URL click arrives with the URL to load ('Just'); the menu paths start
    -- blank ('Nothing').
    (browserBridgeE, fireBrowserReq) <- newTriggerEvent
    (browserUrlTabE, fireBrowserUrlTab) <- newTriggerEvent
    (browserKeyOpenE, fireBrowserKeyOpen) <- newTriggerEvent
    let openBrowserReqE = leftmost
          [ Nothing <$ fmapMaybe (\case CommandOpenBrowser -> Just (); _ -> Nothing) panelCmdE
          , Nothing <$ fmapMaybe (\e -> case e ^? _KeymapCommand of
                               Just CommandOpenBrowser -> Just (); _ -> Nothing) keymapE
          , Nothing <$ browserBridgeE
          , Just <$> browserUrlTabE ]
    mintedBrowserKeyE <- performEvent $
        ffor openBrowserReqE $ \mu -> liftIO $ do
          n <- nextBrowserId
          mapM_ (rememberUrl n) mu
          return (BrowserKey n)
        -- browserKeyOpenE: a PRE-minted pane (its URL already remembered) —
        -- the ⌥-split fallback path when no split target exists.
    let newBrowserKeyE = leftmost [mintedBrowserKeyE, browserKeyOpenE]
    -- Terminal URL links (see URLRE in terminalLinksJs): plain click → a
    -- browser pane tab on that URL; ⌥-click → mint the pane and route it
    -- through the split-open pipeline (a native split beside the session).
    (urlClickE, fireUrlClick) <- newTriggerEvent
    _ <- liftJSM $ jsg ("window" :: Text) ^. jss ("__leksahOpenUrl" :: Text)
           (fun $ \_ _ args -> case args of
              (u : rest) -> do
                url <- valToText u
                alt <- case rest of (a : _) -> valToBool a; _ -> pure False
                sh  <- case rest of (_ : s : _) -> valToBool s; _ -> pure False
                liftIO $ fireUrlClick (url, alt, sh)
              _ -> return ())
    performEvent_ $ ffor urlClickE $ \(url, alt, sh) -> liftIO $
        if isOwnUrl url
          -- leksah's own UI must never nest inside itself (recursive jsaddle
          -- clients wedge the bridge) — view it in the system browser.
          then openUrl url
          else if alt
            then void . forkIO $ do
                   n <- nextBrowserId
                   rememberUrl n url
                   requestSplitOpen (STBrowser n, sh)
            else fireBrowserUrlTab url

    -- Links in an Agents-pane description (see 'agentLinksJs').  Same two
    -- destinations as a terminal link, opposite default: these are PRs, CI
    -- builds and issues — pages you go and deal with — so a plain click hands
    -- them to the real browser, and ⌥ (⌥⇧ for the other direction) is how you
    -- keep one inside leksah, in a split beside what you were reading.
    (extUrlClickE, fireExtUrlClick) <- newTriggerEvent
    _ <- liftJSM $ jsg ("window" :: Text) ^. jss ("__leksahOpenExtUrl" :: Text)
           (fun $ \_ _ args -> case args of
              (u : rest) -> do
                url <- valToText u
                alt <- case rest of (a : _) -> valToBool a; _ -> pure False
                sh  <- case rest of (_ : s : _) -> valToBool s; _ -> pure False
                liftIO $ fireExtUrlClick (url, alt, sh)
              _ -> return ())
    performEvent_ $ ffor extUrlClickE $ \(url, alt, sh) -> liftIO $
        -- isOwnUrl wins over ⌥: leksah's own UI must never nest inside itself.
        if alt && not (isOwnUrl url)
          then void . forkIO $ do
                 n <- nextBrowserId
                 rememberUrl n url
                 requestSplitOpen (STBrowser n, sh)
          else openUrl url

    -- AI ▸ Grab Region / `leksah-cmd grab-region`.  Choose the capture path by
    -- whether Screen Recording permission is granted (probed off-thread):
    -- granted → the system crosshair (screencapture, real screen — transparent/
    -- snapped holes captured correctly); missing → an in-leksah drag overlay +
    -- WKWebView snapshot of the selected rect (permission-free; holes it can't
    -- see are simply transparent).  Either way the PNG path is typed into the
    -- target pane (regionCaptureTarget pref, or a leksah-cmd override).
    (regionGrabE, fireRegionGrab)     <- newTriggerEvent
    (regionStartOverlayE, fireOverlay) <- newTriggerEvent
    (regionRectE, fireRegionRect)     <- newTriggerEvent
    regionTargetRef <- liftIO $ newIORef ("" :: Text)
    -- Install the overlay's result callback (\"x,y,w,h\" | \"\").
    _ <- liftJSM $ jsg ("window" :: Text) ^. jss ("__leksahRegionResult" :: Text)
           (fun $ \_ _ args -> case args of
              (v : _) -> do
                s <- valToText v
                case map (readMaybe . T.unpack) (T.splitOn "," s) of
                  [Just x, Just y, Just w, Just h] -> liftIO $ fireRegionRect (x, y, w, h)
                  _ -> return ()
              _ -> return ())
    -- The destination is chosen AFTER the capture (a cancelled grab asks
    -- nothing), so the PNG path is delivered through the AI-session picker like
    -- any other payload.  An explicit `leksah-cmd grab-region TARGET` names a
    -- tmux pane itself and keeps the old one-shot path — no picker.
    performEvent_ $ ffor regionGrabE $ \mbT -> liftIO . void . forkIO $ do
        allowed <- screenCaptureAllowed
        case mbT of
            Just t -> if allowed then void (grabRegionToTarget t) else fireOverlay t
            Nothing
              | allowed -> grabRegionToFile >>= \case
                    -- Left = cancelled, or blocked after all; nothing to send.
                    Right f -> fireAIPayload (AIText (T.pack f <> " "))
                    Left _  -> return ()
              | otherwise -> fireOverlay ""
    performEvent_ $ ffor regionStartOverlayE $ \target -> do
        liftIO $ writeIORef regionTargetRef target
        liftJSM . void $ eval ("window.leksahSelectRegion && window.leksahSelectRegion()" :: Text)
    performEvent_ $ ffor regionRectE $ \rect -> liftIO $ do
        target <- readIORef regionTargetRef
        file <- nextRegionFile
        -- widN, not 0: the picker ran in THIS window, so the rect is in this
        -- window's coordinates and must be cropped out of this window's page.
        ok <- requestScreenshotRegion (T.pack file) widN rect
        when ok $ if T.null target
            then fireAIPayload (AIText (T.pack file <> " "))
            else void $ sendPathToTarget target file

    -- AI menu ▸ Send… / Focus: type an @file / @file#Lx-Ly reference (or the
    -- current error) into the AI terminal, or focus it.  The active editor's
    -- file + selection live in CodeMirror (JS, read via LeksahCM.activeView);
    -- the current error is in IDE state.  Paths are made relative to leksah's
    -- cwd (usually the project root the AI session also runs in).
    -- The payload is computed HERE, before the picker opens, because committing
    -- moves focus to the chosen session — the editor selection has to be read
    -- while the editor still has it.
    (aiActionE, fireAIAction) <- newTriggerEvent
    performEvent_ $ ffor (attach (current (cProblems ctx)) aiActionE) $ \(probsNow, act) -> do
        let mkRel absf suffix = liftIO $ do
                rel <- makeRelativeToCurrentDirectory (T.unpack absf)
                return (Just (AIText ("@" <> T.pack rel <> suffix <> " ")))
            -- The worst problem on record, its path resolved against the
            -- producing source key's root (@build:\/root@ \/ @lsp:\/root@).
            firstProblem =
              let all' = [ (fullPath src p, p)
                         | (src, ps) <- M.toList probsNow, p <- ps ]
                  srcRoot src = T.unpack . fromMaybe src $
                      maybe (T.stripPrefix "lsp:" src) Just
                            (T.stripPrefix "build:" src)
                  fullPath src p
                    | isRelative' (pPath p) = srcRoot src </> pPath p
                    | otherwise             = pPath p
                  isRelative' ('/' : _) = False
                  isRelative' _         = True
              in listToMaybe ([ e | e@(_, p) <- all', pSeverity p == SevError ]
                              ++ all')
        mPayload <- case act of
          -- Focus carries nothing: the picker still opens, so "go to my AI
          -- session" and "go to a DIFFERENT one" are the same gesture.
          FocusAITerminal -> return (Just AIFocusOnly)
          SendError -> case firstProblem of
              Nothing -> return Nothing
              Just (fp, p) -> liftIO $ do
                  rel <- makeRelativeToCurrentDirectory fp
                  let ln  = posLine (rFrom (pRange p)) + 1
                      msg = T.takeWhile (/= '\n') (pMessage p)
                  return . Just . AIText $
                      "@" <> T.pack rel <> "#L" <> T.pack (show ln)
                      <> " " <> msg <> " "
          SendFileRef ->
              liftJSM activeEditorFile >>= \case
                  Just absf -> mkRel absf ""
                  Nothing   -> return Nothing
          SendSelection ->
              liftJSM activeEditorSelection >>= \case
                  Just (absf, a, b) ->
                      mkRel absf $ if a == b
                          then "#L" <> T.pack (show a)
                          else "#L" <> T.pack (show a) <> "-L" <> T.pack (show b)
                  Nothing -> return Nothing
        liftIO $ mapM_ fireAIPayload mPayload

    --
    -- The AI-session picker.  Every AI tool aims at the ACTIVE PANE's default
    -- session and shows the list with that default on top, so you can always see
    -- where the payload is about to go: tap the chord and let go → the default;
    -- keep the modifier down and press again (or ↓/↑) to walk the list; the
    -- modifier coming up commits, as does Enter or a click; Escape cancels.
    --
    -- Commit-on-release works for the same reason the flipper's does: ⌘⌃S is a
    -- native menu key equivalent, so the page never sees the keyDOWN — but a
    -- keyUP is not a key equivalent, so 'rawFlipDoneE' (Command released) does
    -- arrive.  Each overlay gates that signal on its own visibility, so the two
    -- can share it.
    --
    (aiPayloadE, fireAIPayload) <- newTriggerEvent
    -- The payload waiting for a destination, and the pane it came from (captured
    -- on open, so later focus changes can't re-aim it).
    aiPendingRef <- liftIO $ newIORef (Nothing :: Maybe AIPayload)
    (aiKeyE, fireAIKey) <- newTriggerEvent
    aiPb <- getPostBuild
    performEvent_ $ ffor aiPb $ \_ -> liftJSM $ do
        void $ eval aiPickerKeysJs
        void $ jsg ("window" :: Text) ^. jss ("leksahAIPickerKey" :: Text)
               (fun $ \_ _ args -> case args of
                  (v : _) -> valToText v >>= liftIO . fireAIKey
                  _       -> return ())
    -- A payload arriving while the picker is already up is the same chord pressed
    -- again: step, don't reopen (and keep the payload we already hold).
    let aiOpenPayloadE = gate (not <$> current aiPickerVisibleD) aiPayloadE
        aiStepPayloadE = gate (current aiPickerVisibleD) aiPayloadE
    -- Opening reads the live sessions once and snapshots the list, so it can't
    -- change under the highlight while you are choosing.
    -- Gathering the list is NOT frame-thread work (two `ps` calls, sometimes a
    -- tmux round trip and a transcript read), so it happens on a forked thread
    -- and arrives back as an event.  The snapshots it needs — the IDE value and
    -- the pane tree — are taken here, so a later change can't re-aim it.
    (aiOpenRowsE, fireAIRows) <- newTriggerEvent
    performEvent_ $ ffor
        (attach ((,) <$> current ide <*> current allTreeD) aiOpenPayloadE) $
        \((uiNow, tree), payload) -> liftIO $ do
            writeIORef aiPendingRef (Just payload)
            void . forkIO $ do
                let mref = activeAIPaneRef uiNow tree
                (choices, _) <- aiPickerChoices (cApp ctx) tree mref
                fireAIRows (mref, choices)
    -- Nothing to offer at all (no session running anywhere, and no directory to
    -- start one in): fall back to what the AI tools did before — the
    -- 'regionCaptureTarget' pref — rather than opening an empty overlay.
    let aiHaveChoicesE = ffilter (not . null . snd) aiOpenRowsE
    performEvent_ $ ffor (attach (current prefsD) (ffilter (null . snd) aiOpenRowsE)) $
        \(cfgNow, _) -> liftIO $ do
            mp <- readIORef aiPendingRef
            writeIORef aiPendingRef Nothing
            let target = acCaptureTarget (cfgAi cfgNow)
            void . forkIO $ case mp of
                Just (AIText txt) -> void $ sendTextToTarget target txt
                -- Focus-only: resolve the pref's session name to the tmux id
                -- leksah keys its terminal tabs by, and raise that tab.
                _ -> forM_ (aiTargetSession target) $ \sess ->
                        resolveTmuxSessionId sess >>= mapM_ (fireTermRequest . (,) False)
    aiRefD   <- holdDyn Nothing (fst <$> aiHaveChoicesE)
    aiItemsD <- holdDyn [] (map (\c -> (choiceKey c, c)) . snd <$> aiHaveChoicesE)
    let aiOpenE   = () <$ aiHaveChoicesE
        aiStepE   = leftmost
          [ True  <$ aiStepPayloadE
          , True  <$ ffilter (== "down") aiKeyE
          , False <$ ffilter (== "up")   aiKeyE ]
        aiCancelE = gate (current aiPickerVisibleD) (() <$ ffilter (== "cancel") aiKeyE)
        aiDoneE   = gate (current aiPickerVisibleD) $
            leftmost [ rawFlipDoneE, () <$ ffilter (== "enter") aiKeyE ]
    -- Failures worth a word (nothing to resume, the session went away between
    -- opening the picker and committing): a transient toast, on the frame thread.
    (aiStatusE, fireAIStatus) <- newTriggerEvent
    performEvent_ $ ffor aiStatusE $ \msg -> liftJSM . void $
        jsg ("window" :: Text) ^. js1 ("__leksahBridgeToast" :: Text)
            ("AI: " <> msg :: Text)
    -- Remembering a pane's chosen session joins the shared-state mutation stream
    -- (below) rather than writing from the delivery thread.
    (aiBindE, fireAIBind) <- newTriggerEvent
    let aiStatus = fireAIStatus
        -- Bring a chosen-but-exited session back: `claude --resume <id>` in the
        -- directory it ran in, then wait for its pane to appear.  Returns the id
        -- that is now live — normally the same one, but if --resume ever mints a
        -- fresh id we adopt whatever turned up in that directory instead of
        -- silently sending nowhere.
        resumeClosedSession :: AIRow -> IO (Maybe Text)
        resumeClosedSession row = do
            let dir = arDir row
                sid = arSession row
            here <- if null dir then return False else doesDirectoryExist dir
            if not here
              -- An archived/deleted worktree: nothing to resume into.
              then return Nothing
              else do
                runClaudeCmd (ClaudeResume dir sid)
                let wait :: Int -> IO Bool
                    wait 0 = return False
                    wait n = paneForSession sid >>= \case
                        Just _  -> return True
                        Nothing -> threadDelay 500000 >> wait (n - 1)
                back <- wait 30            -- ~15s: claude's own start-up
                if back then return (Just sid) else do
                    live <- claudeLiveBySession
                    return $ listToMaybe
                        [ s | (s, l) <- M.toList live, clDir l == dir ]
    -- Arm/disarm the capture-phase key gate, and take the keyboard back from a
    -- native browser pane the instant we open (its WKWebView is a first
    -- responder of its own, and would otherwise swallow the committing keyup —
    -- the same fix the flipper needs).
    performEvent_ $ ffor (updated aiPickerVisibleD) $ \v -> liftJSM . void . eval $
        "window.leksahAIPicker && window.leksahAIPicker("
        <> (if v then "true" else "false") <> ");"
        <> (if v then "window.leksahBrowserRelease && window.leksahBrowserRelease();"
                 else "" :: Text)
    -- Commit: deliver the payload, remember the choice, and go there.
    performEvent_ $ ffor (attach (current aiRefD) aiCommitE) $ \(mref, m) ->
        forM_ (listToMaybe (M.elems m)) $ \choice -> liftIO $ do
            mPayload <- readIORef aiPendingRef
            writeIORef aiPendingRef Nothing
            -- Off the frame thread: this spawns tmux processes, and resuming a
            -- closed session means waiting for it to come up.
            void . forkIO $ case choice of
              AINewSession cli dir -> do
                  -- A brand-new session has no id yet, so there is nothing to
                  -- bind or to send to; start it and leave the payload for the
                  -- user to re-send once it is up (its pane gets focus).
                  runClaudeCmd (CliNew cli dir)
              AISessionChoice row -> do
                  -- Explicitly choosing a session makes it this pane's default
                  -- (an unchanged default writes nothing).
                  when (not (arDefault row)) $
                      forM_ mref $ \ref -> fireAIBind (ref, arSession row)
                  msid <- if arLive row then return (Just (arSession row))
                                        else resumeClosedSession row
                  case msid of
                    Nothing -> aiStatus $
                        if null (arDir row)
                          then "that session has exited, and left no directory"
                                 <> " to resume it in"
                          else T.pack (arDir row)
                                 <> " is gone, so that session can't be resumed"
                    Just sid -> do
                      -- A resume that came back under a different id: re-point the
                      -- pane at the one that is actually live.
                      when (sid /= arSession row) $
                          forM_ mref $ \ref -> fireAIBind (ref, sid)
                      forM_ mPayload $ \p -> case p of
                          AIFocusOnly -> return ()
                          AIText txt  -> do
                              ok <- sendToSession sid txt
                              when (not ok) $ aiStatus
                                  "couldn't reach that session's pane to send to it"
                      void $ showLiveSession sid

    let initialTabs =
               WorkspaceKey =: ("tall", Just ())
            <> ErrorsKey    =: ("wide1", Just ())
            <> LogKey       =: ("wide1", Just ())
            <> GrepKey      =: ("wide1", Just ())
            <> ChangesKey   =: ("wide1", Just ())
            <> ManagerKey   =: ("wide1", Just ())
            <> TerminalsKey =: ("tall", Just ())
            <> AgentsKey    =: ("tall", Just ())
        -- Which side- and bottom-bar pane each window starts on (not saved
        -- in the session: every window starts here).  The browser demo
        -- starts the side bar on Agents, beside its showcase of the game and
        -- the agent working on it.
        initialVisibleTabs =
#if defined(ghcjs_HOST_OS)
               "tall" =: AgentsKey
#else
               "tall" =: WorkspaceKey
#endif
            <> "wide1" =: LogKey

    -- Clicking a leksah-window tab promotes ITS focused pane in the flip MRU
    -- (terminal tabs are excluded from the generic tab-activation float, and
    -- the old session tiles' select trigger went with them) — without this a
    -- clicked terminal tab never rises in the flipper or the tab row.
    (lwTabClickE, fireLwTabClick) <- newTriggerEvent
    -- Render the bar button(s) for one tab.  Non-terminal tabs get a single
    -- button (label + optional × close).  A terminal gets one button per tmux
    -- window — all selecting the one session body, each with its own detach × —
    -- so a session with two windows shows two tabs (ordered independently, not
    -- grouped), and clicking a window tab also switches the shared terminal to
    -- that window (select-window).
    let
      -- The flipper's item list mapped to wide0 button order (per-window, not
      -- grouped by session); every window/tab button looks up its slot here.
      -- 'ownerOfD' (the pane→owning-lw resolver over the live maps) is defined
      -- beside leksahWindowsD' below and referenced here recursively.
      winOrderListD = buttonOrderOf <$> ownerOfD <*> flipLiveD
      -- The common tab-button shape: a .tab-wrap carrying the selected/hover
      -- highlight (and wide0 MRU order), an optional × close on the left, and a
      -- label button; clicking the label selects `k` in `area` and runs `onSel`.
      tabButton :: Text -> Text -> TabKey -> Dynamic t Bool -> Dynamic t (Map Text Text)
                -> Dynamic t (Maybe Int)
                -> Maybe Text -> Maybe Text -> m () -> IO ()
                -> m (Event t (Map Text TabKey, [TabKey]))
      tabButton area flipKey k selectedD orderStyleD badgeD mbTitle mbCloseTip labelW onSel =
        elDynAttr "span"
            -- data-flipkey lets the ⌘` flip-target hint (hintsJs) find this
            -- button; data-tabkey lets the ⌘-drag pane move (leafDragJs)
            -- report tab-button hovers/drops (resolved back by show-key).
            ((\sel ost -> "class" =: ("tab-wrap" <> if sel then " selected" else "")
                          <> "data-flipkey" =: flipKey
                          <> "data-tabkey" =: T.pack (show k) <> ost)
               <$> selectedD <*> orderStyleD) $ do
          closeE <- case mbCloseTip of
            Just tip -> do
              (xe, _) <- elAttr' "span" ("class" =: "tab-close" <> "title" =: tip) $ text "×"
              pure ([k] <$ domEvent Click xe)
            Nothing  -> pure never
          (be, _) <- elAttr' "button" (maybe mempty ("title" =:) mbTitle) labelW
          -- Side-/bottom-bar tabs carry a static ⌥⌘/⌃⌘ badge; wide0 tabs a
          -- dynamic ⌘-number (their bar position, minus the active one).
          tabShortcutBadge area k
          elDynAttr "span"
              ((\mb -> "class" =: maybe "" (const "leksah-shortcut-badge") mb) <$> badgeD) $ do
              dynText =<< holdUniqDyn ((\mb -> maybe "" (\n -> "\8984" <> T.pack (show n)) mb) <$> badgeD)
              -- Hidden flip suffix (⌘`, or ⌃` browser-hosted), revealed by
              -- hintsJs when this button is the flip target — so a numbered
              -- tab reads "⌘N ⌘`" as one hint.
              elAttr "span" ("class" =: "leksah-flip-suffix") $ text (flipHintText showMenubar)
          let clickE = domEvent Click be
          performEvent_ (liftIO onSel <$ clickE)
          pure $ leftmost [ (\_ -> (area =: k, [])) <$> clickE, (,) mempty <$> closeE ]
      -- CSS order for one wide0 button, by its identity's place in the flipper's
      -- item list; Nothing off the wide0 row.  (`ident <$ baseOrderD` keeps the
      -- Just/Nothing of baseOrderD as the "is this wide0?" flag.)
      buttonOrderStyleD ident baseOrderD =
        (\mb order -> orderStyle (fromMaybe 99999 (elemIndex ident order) <$ mb))
          <$> baseOrderD <*> winOrderListD
      mkTabButtons :: Text -> TabKey -> Dynamic t (Maybe ()) -> Dynamic t Bool
                   -> Dynamic t (Maybe Int) -> m (Event t (Map Text TabKey, [TabKey]))
      mkTabButtons area k _v isVisibleD baseOrderD = case k of
        LeksahWinKey n -> do
          -- ONE tab per leksah window, and the button IS its own identity
          -- (flipper order / ⌘-badges / hint chips key @Right k@): several
          -- leksah windows on one session each have their own button, and
          -- the flipper's pane items resolve to their owning window's (see
          -- 'flipButtonId'/'paneOwnerLw').  A session-backed window is
          -- labelled by its session name and carries ITS OWN focused tmux
          -- window's alert icon (a leksah-tracked session bell beats it);
          -- a sessionless window is labelled by its first native view.
          let ident = Right k
              fkey  = tabFlipKey k
              lwD'  = (\i -> M.lookup n (i ^. leksahWindows)) <$> ide
              -- The focused-or-first VIEW leaf's icon — what a window with no
              -- tmux window to show (views-only, e.g. a lone browser pane)
              -- carries instead of the idle-terminal glyph.
              viewIcon lw = listToMaybe
                [ src | l <- maybe [] (:[]) (lwFocused lw) ++ treeLeafIds (lwTree lw)
                      , Just pc <- [M.lookup l (lwPanes lw)]
                      , PaneView vk <- [pcKind pc]
                      , Just src <- [tabIconSrc vk] ]
              idleOrView mlw =
                fromMaybe "/pics/tree-window-idle.svg" (mlw >>= viewIcon)
              iconD = (\mlw tree att -> case mlw >>= lwSession of
                        Just _
                          | LeksahWinKey n `S.member` att -> "/pics/tree-window-bell.svg"
                          | otherwise ->
                              maybe (idleOrView mlw) windowIconSrc
                                (mlw >>= lwFocusedWindow tree)
                        Nothing -> idleOrView mlw)
                      <$> lwD' <*> allTreeD <*> attentionTabsD
              -- First-pane label, for sessionless windows and to tell apart
              -- SEVERAL leksah windows backed by one session.
              contentLabel lw tree = fromMaybe "(empty)" $ listToMaybe $
                  [ case pcKind pc of
                      PaneView (EditorKey f)   -> T.pack (takeFileName f)
                      PaneView (GitLogKey _ b) -> b
                      PaneView k               -> tabLabelText k M.empty
                      PaneNested _             -> "nested"
                      PaneTmux w ->
                        let wins = maybe [] snd
                              (lwSession lw >>= \s -> M.lookup s tree)
                        in maybe w windowTabLabel
                             (find ((== rawTmuxId w) . twId) wins)
                  | l <- treeLeafIds (lwTree lw)
                  , Just pc <- [M.lookup l (lwPanes lw)] ]
              -- The agent in the window's first pane, when there is one: the
              -- tab is then labelled by that agent alone, whatever tmux session
              -- it happens to live in (a pane dragged into Koala's window and
              -- split out again stays in Koala's session, and "Koala · Wolf"
              -- named the wrong agent first).
              agentShown lw tree = case listToMaybe
                  [ pc | l <- treeLeafIds (lwTree lw)
                       , Just pc <- [M.lookup l (lwPanes lw)] ] of
                Just PaneContent { pcKind = PaneTmux w } ->
                  find ((== rawTmuxId w) . twId)
                       (maybe [] snd (lwSession lw >>= \s -> M.lookup s tree))
                    >>= windowActivePane >>= tpAgentName
                _ -> Nothing
              labelD = (\i names tree -> case M.lookup n (i ^. leksahWindows) of
                        Just lw | Just a <- agentShown lw tree -> a
                        Just lw -> case lwSession lw of
                          Just s ->
                            -- (a remote session's label — "host · name" —
                            -- comes from its host's tree, not the local names)
                            let base = M.findWithDefault
                                         (maybe s fst (M.lookup s tree)) s names
                                siblings = length
                                  [ () | (_, lw') <- M.toAscList (i ^. leksahWindows)
                                       , lwSession lw' == Just s ]
                            in if siblings <= 1 then base
                               else base <> " · " <> contentLabel lw tree
                          Nothing -> contentLabel lw tree
                        Nothing -> "")
                      <$> ide <*> terminalNamesD <*> allTreeD
              -- The window's own panes as the FLIPPER lists them — its tmux
              -- panes (resolved to their owning leksah window, as the flipper
              -- does) and its view leaves, in flipper (MRU) order — each with
              -- the flipper's icon and label.
              paneIconsD = (\items lws tree names ->
                  [ (src, lbl, dragAttrs lws tree fi)
                  | (_, fi) <- items
                  , case fi of
                      FlipPane s w _ -> paneOwnerLw lws tree s w == Just n
                      FlipView n' _  -> n' == n
                      FlipTab _      -> False
                  , Just src <- [flipIconSrc lws tree fi]
                  , let lbl = case fi of
                          FlipPane s w p -> flipPaneLabel s w p tree
                          FlipView n' l  -> flipViewLabel lws names tree n' l
                          FlipTab t      -> tabLabelText t names ])
                <$> flipLiveD <*> leksahWindowsD' <*> allTreeD <*> terminalNamesD
              -- Which pane an icon stands for, for 'leafDragJs': dragging the
              -- icon picks that pane up (no ⌘ needed) — its leaf, or the one
              -- tmux pane when its tmux window holds several.
              dragAttrs lws tree fi = case fi of
                FlipView n' l -> "data-drag-lw" =: n' <> "data-drag-leaf" =: T.pack (show l)
                FlipPane s w p -> case flipPaneLeaf lws tree s w of
                  Just (lwi, LeafId l) ->
                    let panes = maybe [] twPanes
                          (M.lookup s tree >>= find ((== w) . twIndex) . snd)
                        pid = [ tpId pn | length panes > 1
                                        , pn <- panes, tpIndex pn == p ]
                    in "data-drag-lw" =: lwi <> "data-drag-leaf" =: T.pack (show l)
                       <> mconcat [ "data-drag-pane" =: x | x <- take 1 pid ]
                  Nothing -> mempty
                FlipTab _ -> mempty
              -- One pane: its icon and the window's name.  Several: just the
              -- panes' icons — the same ones, in the same order, as the
              -- flipper shows — each naming its pane on hover.
              labelW = do
                  paneIconsD' <- holdUniqDyn paneIconsD
                  multiD <- holdUniqDyn ((> 1) . length <$> paneIconsD')
                  dyn_ $ ffor multiD $ \case
                    False -> do
                      void $ elDynAttr' "img"
                          ((\src -> "class" =: "tab-icon term-alert-icon" <> "src" =: src) <$> iconD)
                          (pure ())
                      dynText =<< holdUniqDyn labelD
                    True -> void $ simpleList paneIconsD' $ \pD ->
                      elDynAttr "img"
                        ((\(src, lbl, drag) -> "class" =: "tab-icon tab-pane-icon term-alert-icon"
                                       <> "src" =: src <> "title" =: lbl
                                       <> "draggable" =: "false" <> drag) <$> pD)
                        (pure ())
              orderStyleD = buttonOrderStyleD ident baseOrderD
              badgeD = M.lookup ident <$> badgeNumsD
          tabButton area fkey k isVisibleD orderStyleD badgeD Nothing Nothing labelW
              (fireLwTabClick n)
        TerminalKey s -> do
          -- RETAINED for remote (ssh://) session tabs (local terminals are
          -- LeksahWinKey tabs now).  Labelled by the session name; the icon
          -- carries the session-level alert.
          let iconD = (\tree att ->
                        let wins = maybe [] snd (M.lookup s tree) in
                        if s `S.member` att
                          then "/pics/tree-window-bell.svg"
                          else maybe "/pics/tree-window-idle.svg" windowIconSrc
                                 (listToMaybe (filter twActive wins ++ wins)))
                      <$> allTreeD <*> attentionD
              labelW = do
                  void $ elDynAttr' "img"
                      ((\src -> "class" =: "tab-icon term-alert-icon" <> "src" =: src) <$> iconD)
                      (pure ())
                  dynText (M.findWithDefault s s <$> terminalNamesD)
              orderStyleD = buttonOrderStyleD (Right k) baseOrderD
              badgeD = M.lookup (Right k) <$> badgeNumsD
          tabButton area (tabFlipKey k) k isVisibleD orderStyleD badgeD Nothing Nothing labelW (pure ())
        _ ->
          let mbTitle    = case k of EditorKey f -> Just (T.pack f); _ -> Nothing
              -- No close × on tab buttons: close via ⌘W / File ▸ Close instead.
              mbCloseTip = Nothing
              orderStyleD = buttonOrderStyleD (Right k) baseOrderD
              -- Side-pane tree tabs carry a leading B&W icon before their label.
              labelW = do
                mapM_ (\s -> elAttr "img" ("class" =: "tab-icon" <> "src" =: s) (pure ()))
                      (tabIconSrc k)
                dynText (tabLabelText k <$> terminalTabLabelsD)
              badgeD = M.lookup (Right k) <$> badgeNumsD
          in tabButton area (tabFlipKey k) k isVisibleD orderStyleD badgeD mbTitle mbCloseTip labelW (pure ())

    -- File ▸ Save / the Save toolbar button: a background thread turns native-
    -- menu save requests into a reflex event; the in-page toolbar/menubar Save
    -- command routes to the same event (without the round-trip).  We save
    -- whichever editor is the active pane (a non-editor active pane saves nothing).
    (saveBridgeE, fireSaveReq) <- newTriggerEvent
    let inPageSaveE = fmapMaybe (\case CommandFileSave -> Just (); _ -> Nothing) panelCmdE
        -- A request may carry a completion slot ('requestSaveActiveFileWait'
        -- callers block on it — the ⌘D save-then-split sequences).
        saveReqE    = leftmost [saveBridgeE, Nothing <$ inPageSaveE]
        -- The file a save request targets: the active editor tab, else the
        -- active leksah window's FOCUSED editor view leaf (pure lookups on
        -- shared state); Nothing = nothing to save.
        saveTargetOf mk i = case mk of
          Just (EditorKey f)    -> Just f
          Just (LeksahWinKey n) -> do
              lw <- M.lookup n (i ^. leksahWindows)
              l  <- lwFocused lw
              case M.lookup l (lwPanes lw) of
                Just (PaneContent (PaneView (EditorKey f)) _) -> Just f
                _                                             -> Nothing
          _ -> Nothing
        saveReqTargetE = attachWith
          (\(mk, i) mv -> (saveTargetOf mk i, mv))
          ((,) <$> current activePaneD <*> current ide) saveReqE
    let saveFileE   = leftmost
          [ fmapMaybe fst saveReqTargetE
          -- The save prompt's "Save" button (dirty editor being closed).
          , promptSaveE
          -- ⌘W on a dirty view-leaf editor saves it before the leaf closes.
          , leafCloseSaveE
          -- ⌘D conversion of a dirty editor saves it first.
          , convertSaveE ]
    (openFileE, fileLineE, lspRefsE, savedFileE, makeEditor) <- editorWidget ctx allE saveFileE
    -- Completion routing for waiting save requests: acked when the target
    -- file's editor reports its write settled ('savedFileE'), or at once
    -- when there was nothing to save.  This is what replaced the guessed
    -- \"sleep 250ms and hope the save landed\" in the ⌘D paths.
    pendingSaveAcksRef <- liftIO $ newIORef (M.empty :: M.Map FilePath [MVar ()])
    performEvent_ $ ffor saveReqTargetE $ \(mf, mmv) -> liftIO $
        forM_ mmv $ \mv -> case mf of
          Nothing -> void $ tryPutMVar mv ()
          Just f  -> atomicModifyIORef' pendingSaveAcksRef $ \m ->
                       (M.insertWith (++) f [mv] m, ())
    performEvent_ $ ffor savedFileE $ \f -> liftIO $ do
        mvs <- atomicModifyIORef' pendingSaveAcksRef $ \m ->
                 (M.delete f m, M.findWithDefault [] f m)
        mapM_ (`tryPutMVar` ()) mvs
    -- Change pulses from native view-leaf editors (see leafViewW below).
    (layoutEditorChangedE, fireLayoutEditorChanged) <- newTriggerEvent
    -- Native VIEW LEAVES ('LeafView' in a session's split layout): the tab
    -- widgets, living directly in the layout — no tmux pane underneath, so no
    -- kill-at-any-moment data-loss hazard and NO autosave.  Changes route
    -- through their own trigger into dirtyFilesD / the build trigger (the tab
    -- fan never sees them).
    -- View-leaf bodies get the convertible marker too: in a SESSIONLESS
    -- leksah window there are no tmux pane markers, so hintsJs falls back to
    -- the first shown .leksah-convertible — without it the ⌘D/⌘⇧D chips
    -- never show even though ⌘D works (terminal-beside-view).  Session-backed
    -- windows are unaffected (their shown .terminal-cc-hl wins first).
    -- 'focusE' is the leaf's OWN \"take keyboard focus\" pulse (fired by the
    -- widgets' focus reconciler for the focused leaf only — never the shared
    -- tab select, which had every view grabbing the keyboard at once);
    -- 'focD' gates grab-on-create to the leaf that is actually focused.
    let leafViewW k focusE focD = withConvertHint $ case k of
          EditorKey f -> do
            changeE <- makeEditor f focusE focD
            performEvent_ $ liftIO (fireLayoutEditorChanged f) <$ changeE
          GitLogKey d b -> do
            mon <- useMonaco <$> sample (current prefsD)
            void $ gitLogWidget mon d b
          ReviewKey d -> do
            mon <- useMonaco <$> sample (current prefsD)
            void $ reviewWidget mon d
          BrowserKey n -> void $ browserWidget n focusE focD
#if defined(ghcjs_HOST_OS)
          -- The demo showcase's agent: a canned terminal as a view leaf (no
          -- tmux in the browser to give it a pane of its own).
          TerminalKey sid -> void $ terminalWidget ctx sid focusE
#endif
          _ -> return ()
        -- Mark convertible tab bodies (editor / git-log) so the ⌘-held
        -- navigation hints (hintsJs) can drop their yellow ⌘D / ⌘⇧D chips on
        -- them — here the keys move the tab into a session tab's native split
        -- layout as a view leaf.
        -- A SPLIT LEAF's body: no font declaration of its own.  Its size comes
        -- from the enclosing '.terminal-cc-view-leaf', which the split renderers
        -- already set from 'pcFontSize'; emitting nothing here lets that value
        -- inherit instead of the two fighting.
        withConvertHint = withPaneFont (constDyn Nothing)
        -- A wide0 TAB's body: carries the tab's own override (⌥⌘=/⌥⌘−/⌥⌘0 on a
        -- tab, which has no 'PaneContent' to hang a size on — see
        -- '_tabFontSize').
        withTabFont k body = do
          fontD <- holdUniqDyn ((\i -> M.lookup k (i ^. tabFontSize)) <$> ide)
          withPaneFont fontD body
        -- The override rides a CSS-var wrapper: CodeMirror reads
        -- --leksah-mono-size live, so it needs nothing else.  Monaco snapshots
        -- its font at creation, so a CHANGE also has to poke the editors inside
        -- (0 = back to the global size).  Same shape as the split renderers'
        -- view-leaf wrapper in 'IDE.Web.Widget.TerminalCC'.
        withPaneFont fontD body = do
          let attrs mf = "class" =: "leksah-convertible"
                <> "style" =: ("position:relative;width:100%;height:100%"
                     <> maybe "" (\n -> ";--leksah-mono-size:"
                                        <> T.pack (show n) <> "px") mf)
          (vEl, r) <- elDynAttr' "div" (attrs <$> fontD) body
          -- On CHANGE, and once at postBuild.  The postBuild pass is what makes
          -- a pane that is BORN with an override come up at the right size:
          -- Monaco reads its font when it is created, and at that moment the
          -- wrapper is not in the document yet (jsaddle batches the DOM), so
          -- there is no computed --leksah-mono-size for it to inherit.  Reading
          -- the container instead of the root — which the bundle now also does —
          -- cannot fix that on its own, because the element is still detached.
          pbFont <- getPostBuild
          performEvent_ $ ffor (leftmost [updated fontD, tag (current fontD) pbFont]) $ \mf ->
              liftJSM . void $ jsg ("window" :: Text)
                  ^. js2 ("leksahSetLeafFont" :: Text) (_element_raw vEl)
                        (fromMaybe (0 :: Int) mf)
          return r
    -- File ▸ Open (the native NSOpenPanel on wkwebview) delivers chosen files via
    -- a background thread; open each one in the editor area like any other file.
    (nativeOpenedFileE, fireOpenedFile) <- newTriggerEvent
    -- Terminal tabs requested from outside the reflex network: `leksah-cmd
    -- cc-connect HOST` (a remote control-mode tab keyed "ssh://HOST") and the
    -- workspace-tree repl buttons (a local session id from
    -- 'IDE.Web.RemoteTermRequest.requestLocalTerm').
    -- BROADCAST, not a queue: see "IDE.Web.RemoteTermRequest".  Every window
    -- hears every request and 'termRequestMineE' below picks the one that acts.
    (termRequestE0, fireTermRequest) <- newTriggerEvent
    termReqChan <- liftIO dupTermRequests
    -- Window-lived: killed when the window closes (an orphaned reader would
    -- keep draining this window's copy of the broadcast forever).
    _ <- liftIO . forkInCurrentScope . forever $ nextTermRequest termReqChan >>= fireTermRequest
    -- …and here is where a window decides a broadcast request is ITS to serve.
    -- The window that ALREADY owns the resolved tab serves it, so bringing a
    -- tab up never MOVES it — the cross-window flipper's rule, and the reason
    -- cancelling a ⌘-drag (which asks for the source's own tab back) used to
    -- fling the pane into whichever window's drain thread won the race.  Only
    -- a tab no window owns yet — a session just created — falls to the active
    -- window.  Both facts are shared state read the same way everywhere, so
    -- exactly one window answers.
    let tabOwner wws lws key = listToMaybe
          [ w | Just k <- [termTabKey lws key]
              , (w, ww) <- M.toList wws, k `elem` _wwWide0 ww ]
        -- A "bring here" request ('requestBringTerm': an agent-card click)
        -- is the exception: the key window — the one clicked in — serves it,
        -- so the tab moves over to it.  (A phone is a window like any other:
        -- tap an agent there and its terminal moves to the phone.)
        termRequestE = attachWithMaybe
          (\(wws, lws, iAmKey) (bring, key) -> case tabOwner wws lws key of
              _ | bring  -> if iAmKey       then Just key else Nothing
              Just owner -> if owner == wid then Just key else Nothing
              Nothing    -> if iAmKey       then Just key else Nothing)
          ((,,) <$> current webWindowsD <*> current leksahWindowsD'
                <*> current windowKeyD)
          termRequestE0
    -- Serving one while we are NOT the key window means the tab the user asked
    -- for lives over here: come forward, or "bring up" would be invisible.
    -- (Same move the cross-window flip makes for the window it selects into.)
    performEvent_ $ ffor (gate (not <$> current windowKeyD) termRequestE) $ \_ ->
        liftIO (requestRaiseWindow widN)
    -- A remote session asked for (cc-connect, a Terminals-tree click, …) that
    -- no leksah window shows yet: resolve the key over ssh to the session's
    -- canonical @ssh://host#$N@ and its current window, then bring up the
    -- leksah window already bound to it or mint one (serialised, so two quick
    -- requests can't mint twice).  An unreachable host falls back to the
    -- legacy remote tab, whose connection-error page says why and offers Retry.
    -- A tmux window a control client saw close (and confirmed gone): drop
    -- its leaf now — the reconcile would, but only after the next tree poll,
    -- which for a remote host is a fresh ssh connection (seconds).  Not while
    -- leksah's own tmux surgery is in flight (a consolidation closes windows
    -- on purpose and edits the model itself).
    pbGone <- getPostBuild
    performEvent_ $ ffor pbGone $ \_ -> liftIO . setWindowGoneHandler $ \w -> do
        busy <- conversionActive
        unless busy . withApp $ \app -> modifyCell (appUi app) $ \i ->
          case windowOwner w (i ^. leksahWindows) of
            Nothing -> i
            Just (lwi, l) -> syncLwTabs $ i & leksahWindows %~ \lws ->
              case M.lookup lwi lws >>= withoutLeaf l of
                Just lw' -> M.insert lwi lw' lws
                Nothing  -> M.delete lwi lws
    (remoteFailE, fireRemoteFail) <- newTriggerEvent
    performEvent_ $ ffor (attachWithMaybe
            (\lws k -> if "ssh://" `T.isPrefixOf` k && isNothing (termTabKey lws k)
                         then Just k else Nothing)
            (current leksahWindowsD') termRequestE) $ \key ->
        liftIO . void . forkIO . withMVar remoteOpenLock $ \_ ->
          resolveRemoteSession key >>= \case
            Nothing -> fireRemoteFail key
            Just (canon, win) -> do
              existing <- getGlobalApp >>= \case
                Nothing  -> return []
                Just app -> do
                  lws <- view leksahWindows <$> readCell (appUi app)
                  return [ i | (i, lw) <- M.toAscList lws, lwSession lw == Just canon ]
              case existing of
                -- (its tree may not have the window it shows now: refresh it)
                (i : _) -> fireRemotePoke () >> requestLocalTerm i
                [] -> do
                  mlwi <- mintLeksahWindowIn Nothing (Just canon)
                            (PaneContent (PaneTmux win) Nothing)
                  fireRemotePoke ()   -- the host's tree must learn the session
                  mapM_ requestLocalTerm mlwi
    -- Fresh tmux windows from the session-per-open paths (openTerminalInDir /
    -- runClaudeCmd): mint the leksah window and open its tab at once.
    (newLwReqE, fireNewLwReq) <- newTriggerEvent
    performEvent_ $ ffor newLwReqE $ \(target, (sid, wid')) ->
        liftIO . void . forkIO $ do
            mlwi <- mintLeksahWindowIn (WindowId <$> target) (Just sid)
                      (PaneContent (PaneTmux wid') Nothing)
            -- (a window on another host — an agent launched there: its host's
            -- tree must learn it, or its panes can't be told apart — the
            -- flipper, and the Agents pane's "which agent is in front")
            when ("ssh://" `T.isPrefixOf` sid) $ fireRemotePoke ()
            mapM_ requestLocalTerm mlwi
    -- ⌥⌘=/⌥⌘− on a tmux pane in a MULTI-pane window (see paneFontAdjust):
    -- isolate the pane first (per-pane fonts can't share a tmux window),
    -- then apply the size to the isolated leaf.
    (fontConvE, fireFontConv) <- newTriggerEvent
    performEvent_ $ ffor fontConvE $ \(lwi, w, f) ->
        liftIO . void . forkIO $ do
            -- Serialized under the consolidate lock: a second font key
            -- arriving while the first conversion's tmux work is in flight
            -- used to start a CONCURRENT conversion (paneFontAdjust's
            -- pane-count check still saw the old window) — the interleaved
            -- conversions duplicated leaves and corrupted the tree.  Inside
            -- the lock the pane count is re-checked: by the time a queued
            -- request runs, the window may already be single-pane (the
            -- previous conversion isolated it) and needs no conversion.
            ok <- withMVar consolidateLock $ \_ -> do
                n  <- paneCountOfWindow w
                ok <- if n > 1 then convertWindowMinimal lwi w else pure True
                when ok $ withApp (\app -> do
                    ps <- currentConfig (appConfig app)
                    modifyCell (appUi app) $ \i ->
                      case M.lookup lwi (i ^. leksahWindows)
                             >>= \lw -> (,) lw <$> lwFocused lw of
                        Just (lw, l)
                          | Just (PaneContent _ cur) <- M.lookup l (lwPanes lw) ->
                            let eff = fromMaybe (fcMonoSize (cfgFont ps)) cur
                            in i & leksahWindows
                                   %~ M.adjust (setPaneFont l (f eff)) lwi
                        _ -> i)
                pure ok
            -- The isolated pane's new size may now match a neighbour.
            when ok $ consolidateLw lwi
    -- Consolidation requests from the command layer (a direct leaf font
    -- change, see paneFontAdjust) — same Chan seam as the font converts.
    (consolidateReqE, fireConsolidateReq) <- newTriggerEvent
    performEvent_ $ ffor consolidateReqE $ \lwi ->
        liftIO . void . forkIO $ consolidateLw lwi
    -- Git log viewer requested from the workspace git tree (a branch click drops
    -- (repo dir, branch) on the GitLogRequest queue); open it as a center tab.
    (gitLogReqE, fireGitLogReq) <- newTriggerEvent
    -- Review pane requested from the git tree ("Review Changes…" / "Review
    -- Worktree…") or the Claude worktree flow; opens as a center tab too.
    (reviewReqE, fireReviewReq) <- newTriggerEvent
    -- The Claude task queue ("Agent Task Queue…" on an Agents node) and the
    -- plan-review pane ("Review Plan…" on a session row).  TasksKey is one
    -- global tab; the requesting dir seeds its add-form via the ref.
    tasksSeedRef <- liftIO (newIORef ".")
    (tasksReqE, fireTasksReq) <- newTriggerEvent
    (planReqE, firePlanReq) <- newTriggerEvent
    (compareReqE, fireCompareReq) <- newTriggerEvent
    -- The queue scheduler (one background loop per process; idempotent).
    liftIO armQueueScheduler
    -- Hosts shown as top-level Terminals-tree nodes: the preference list plus
    -- any host that has an open ssh:// tab or a leksah window on one of its
    -- sessions (whose tree the remote reconcile needs).
    remoteHostsD <- holdUniqDyn $ (\p rt lws -> nub $ rcHosts (cfgRemote p) ++
          [ T.takeWhile (/= '#') rest
          | (_, TerminalKey n) <- rt, Just rest <- [T.stripPrefix "ssh://" n] ] ++
          [ h | lw <- M.elems lws, SshServer h <- [windowServer lw] ])
        <$> prefsD <*> recentTabs <*> leksahWindowsD'
    -- Native File▸Open / `leksah-cmd editor open` honour the external-editor pref too:
    -- when set, they open in the external editor (line 1) rather than CodeMirror.
    let extActiveMainB = current ((not . T.null . externalEditorCmd) <$> prefsD)
        -- fileLineE is UNGATED (every open, with its line); external-editor
        -- opens are the gated slice, and the built-in slice drives the
        -- backing shell panes below.
        openExternalE = gate extActiveMainB fileLineE
        nativeOpenE0 = (\fp -> EditorKey fp =: ("wide0", Just ()))
                        <$> gate (not <$> extActiveMainB) nativeOpenedFileE
        nativeOpenExtE = (\fp -> (fp, 1)) <$> gate extActiveMainB nativeOpenedFileE
    -- (The hidden backing-twin panes that used to shadow every built-in
    -- editor open in the leksah-editor session are gone with the pane
    -- overlays; 'cleanupStaleTwinPanes' retires leftovers at startup.)
    -- The tmux pane tree, re-read whenever the active pane might have changed, so
    -- the flipper's per-pane list + MRU stay current (tmux-internal switches like
    -- ⌃B o / clicking a split aren't otherwise visible to leksah).
    treePb <- getPostBuild
    -- Flip commands from the keymap: a step (True = forward/⌘`, False = back/⌘⇧`)
    -- and the commit (Command released).
    let rawFlipStepE = fmapMaybe (\e -> case e ^? _KeymapCommand of
                                      Just CommandFlipDown -> Just True
                                      Just CommandFlipUp   -> Just False
                                      _                    -> Nothing) keymapE
        rawFlipDoneE = fmapMaybe (\e -> case e ^? _KeymapCommand of
                                      Just CommandFlipDone -> Just ()
                                      _                    -> Nothing) keymapE
    -- A flip step while keyboard focus is inside a browser pane's cross-origin
    -- iframe (the step arrived via the native menu's ⌘` key equivalent — the
    -- DOM keymap can't see keys in there): the ⌘ keyup that commits the flip
    -- would ALSO be invisible, so pull focus back to the page for the duration
    -- of the flip.  blur() alone does NOT move focus out of a cross-origin
    -- iframe in WebKit (activeElement stays the iframe) — focus the body
    -- instead.  The commit refocuses whatever pane it selects.
    performEvent_ $ ffor rawFlipStepE $ \_ -> liftJSM . void . eval $
      ("(function(){var a=document.activeElement;"
       <> "if(a&&a.tagName==='IFRAME'){document.body.tabIndex=-1;"
       <> "document.body.focus();}})()" :: Text)
    -- Opening the flipper must reflect the *current* active tmux pane, which can
    -- have changed invisibly (⌃B o, clicking a split).  So the first press (while
    -- the flipper is hidden) polls the pane tree, and only once that result is in
    -- — the list reordered while still hidden — do we actually open, one frame
    -- later (changing the list on the same frame the flipper opens crashes its
    -- selectViewListWithKey).  Presses while it's already up just advance.
    let taggedStepE  = attach (current flipperVisibleD) rawFlipStepE
        advanceStepE = fmapMaybe (\(vis, dir) -> if vis     then Just dir else Nothing) taggedStepE
        openStepE    = fmapMaybe (\(vis, dir) -> if vis     then Nothing else Just dir) taggedStepE
    -- On the *first* press (flipper hidden) poll the tree so the pane list/labels
    -- are current when the flipper opens (a pane created/renamed elsewhere shows
    -- up).  Membership only — the MRU order is our own and is left untouched here.
    openPollE <- performEvent $ ffor openStepE $ \dir -> do
        tree <- liftIO listTerminalTree
        pure (dir, tree)
    -- Only open once the poll is in and the list has reordered (one frame later —
    -- opening on the same frame the list changes crashes selectViewListWithKey).
    openStepDelayedE <- performEvent $ ffor openPollE $ \(dir, _) -> pure dir
    let flipStepE = leftmost [ advanceStepE, openStepDelayedE ]
    -- Other reasons to re-read the tree (labels, MRU while hidden): post-build,
    -- terminal activity (click / ⌃B poll), open/close/select, session save.
    -- A freshly minted session's grace period ran out ('freshSessionsFor'):
    -- re-read once more, so a terminal that died DURING the grace period (its
    -- prune was suppressed) is reconciled away without waiting for some
    -- unrelated tmux change.  Fired from the reconcile below.
    (graceEndE, fireGraceEnd) <- newTriggerEvent
    graceEndArmed <- liftIO $ newIORef False
    let treeRefreshE = leftmost
          [ () <$ treePb, termActivityE, graceEndE
          , () <$ closeTermE, () <$ selectAnyTermE, () <$ saveSessE
          -- A requested tab may be a freshly-created session/window (e.g. a
          -- workspace repl button): re-read the tree so it shows at once.
          , () <$ termRequestE
          -- The focused terminal's shell changed directory (polled above).
          , cwdMovedE
          -- A local CC tab saw a window created/closed.
          , () <$ ffilter (any (not . ("ssh://" `T.isPrefixOf`))) treeChangedTabsE
          -- A session just died (its client exited): re-read + reconcile NOW,
          -- so a leksah window healing to sessionless (view panes kept, tab
          -- label back to the view's) does so at once, not on the next
          -- debounced poll.
          , () <$ exitedRawE ]
    -- Same for remote CC tabs: poke the ssh poll.
    performEvent_ $ ffor (ffilter (any ("ssh://" `T.isPrefixOf`)) treeChangedTabsE) $ \_ ->
        liftIO $ fireRemotePoke ()
    -- …and for a LOCAL tab showing a remote nested child window (its window
    -- changes arrive as the parent tab's, keyed by the parent's session).
    performEvent_ $ ffor (ffilter id $ attachWith
            (\lws ks -> or [ windowServer clw /= LocalServer
                           | LeksahWinKey n <- ks, Just lw <- [M.lookup n lws]
                           , PaneContent (PaneNested c) _ <- M.elems (lwPanes lw)
                           , Just clw <- [M.lookup c lws] ])
            (current leksahWindowsD') treeChangedKeysE) $ \_ ->
        liftIO $ fireRemotePoke ()
    -- OFF the reflex thread: a tmux subprocess per poke (term-activity fires
    -- on every window/pane select) would hitch the UI run synchronously.
    (otherPollE, fireOtherPoll) <- newTriggerEvent
    -- Each read also (idempotently) ensures the tmux control-mode monitor is
    -- running — the source of the structural pokes below.  Without this the tab
    -- row would depend on the Terminals side pane having been built to start it.
    performEvent_ $ ffor treeRefreshE $ \_ ->
        liftIO . void . forkIO $ ensureTerminalMonitor >> listTerminalTree >>= fireOtherPoll
    -- A freshly-created terminal, polled once it exists: carries the new tree and
    -- the new session's active-pane flip item, so the pane both appears in the
    -- list and is floated to the MRU front (creating a terminal makes it current,
    -- but no mouse-down set activePaneD to it).  Fired from newTermIdE below; a
    -- trigger event (defined here, fired later) avoids a forward performEvent ref.
    (newTermPolledE, fireNewTermPolled) <- newTriggerEvent
    paneTreeD <- holdUniqDyn =<< holdDyn mempty
      (leftmost [ otherPollE, snd <$> openPollE, fst <$> newTermPolledE ])
    -- A Claude window's tab/flipper label is its session's title
    -- ('tpClaudeTitle' of its active pane), which can change with nothing
    -- tmux-visible happening at all — a @/rename@ inside the session, or its
    -- first prompt landing.  None of the refresh triggers above fire for that
    -- (typing in a terminal isn't a mouse-down, and tmux sees no event at all),
    -- so poll while any Claude pane is open.  Gated on that, so the usual case
    -- costs nothing.
    claudeTitleTick <- tickLossyFromPostBuildTime 5
    let anyClaudeWinD = (\tree -> or
            [ isClaudePane p
            | (_, (_, ws)) <- M.toList tree, w <- ws, p <- twPanes w ]) <$> paneTreeD
    performEvent_ $ ffor (gate (current anyClaudeWinD) claudeTitleTick) $ \_ ->
        liftIO . void . forkIO $ listTerminalTree >>= fireOtherPoll
    -- Pane splits/kills/moves change a window's pane set without adding or
    -- closing a window, and the tab-row tile reads its ACTIVE pane — so the tile
    -- has to be recomputed whenever that set changes.  A mounted control-mode tab
    -- reports its OWN session (TerminalTreeChanged above), but nothing covered a
    -- change made in a session with no open tab, or by an external tmux client.
    -- So listen to the same server-wide control-mode monitor the Terminals tree
    -- uses: it fires on every structural notification (%layout-change included)
    -- for every session on the socket.
    (tmuxStructE, fireTmuxStruct) <- newTriggerEvent
    _ <- liftIO $ registerTerminalRefresh (fireTmuxStruct ())
    -- One logical change arrives as a burst (a window add is add + layout-change
    -- + rename), so read the tree once it settles rather than once per line.
    tmuxStructE' <- debounce 0.3 tmuxStructE
    performEvent_ $ ffor tmuxStructE' $ \_ ->
        liftIO . void . forkIO $ listTerminalTree >>= fireOtherPoll
    -- ONE ssh poll per remote host (10s, off the reflex thread, plus pokes),
    -- feeding BOTH remote surfaces: the Terminals tree's host nodes (all
    -- sessions of each host, with reachability) and the flipper/tab row's
    -- per-tab trees (derived below).  Previously each surface ran its own
    -- ssh — per host AND per open tab.
    remoteTabsD <- holdUniqDyn $
        (\rt lws -> nub $ [ n | (_, TerminalKey n) <- rt, "ssh://" `T.isPrefixOf` n ]
                       ++ [ s | lw <- M.elems lws, Just s <- [lwSession lw]
                              , "ssh://" `T.isPrefixOf` s ])
          <$> recentTabs <*> leksahWindowsD'
    (hostTreesE, fireHostTrees) <- newTriggerEvent
    -- No periodic remote polling (a high-latency ssh link must not tick): the
    -- host trees load once on post-build and re-load only when the host set
    -- changes or something pokes — a remote window/pane select and remote CC
    -- window add/close both fire 'fireRemotePoke' (see treeChangedTabsE above),
    -- so the active-window highlight and tree still track user actions.
    (remotePokeE, fireRemotePoke) <- newTriggerEvent
    performEvent_ $ ffor (leftmost [ tag (current remoteHostsD) treePb
                                   , tag (current remoteHostsD) remotePokeE
                                   , updated remoteHostsD ]) $ \hosts ->
        liftIO . void . forkIO $ do
            entries <- forM hosts $ \h -> (,) h <$> listRemoteTerminalTree h
            fireHostTrees (M.fromList entries)
    -- host -> (reachable, sessions).  An unreachable host keeps its last-known
    -- sessions (marked unreachable); hosts no longer listed drop out.
    hostTreesD <- holdUniqDyn =<< foldDyn
        (\new old -> M.mapWithKey
            (\h mb -> case (mb, M.lookup h old) of
                (Just t,  _)                -> (True, t)
                (Nothing, Just (_, oldT))   -> (False, oldT)
                (Nothing, Nothing)          -> (False, M.empty))
            new)
        M.empty hostTreesE
    -- What the Workspace tree's server nodes show: every host the Terminals
    -- tree lists plus every host whose agents this leksah shares — reachable
    -- (the agents poll's 3s look where there is one, else the tree poll),
    -- whether a leksah runs there, its home, and its menu's ticks.
    hostStatusPb   <- getPostBuild
    hostStatusTick <- tickLossyFromPostBuildTime 3
    hostStatusE <- performEvent $ liftIO remoteHostStatus
                     <$ leftmost [() <$ hostStatusPb, () <$ hostStatusTick]
    hostStatusD <- holdDyn M.empty hostStatusE
    serverStatesD <- holdUniqDyn $ (\p hosts trees st ->
        let rc = cfgRemote p
            one h = let ms = M.lookup h st in ServerState
              { svReachable = maybe (fst <$> M.lookup h trees) (Just . hstFresh) ms
              , svLeksah    = hstLeksah <$> ms
              , svStartup   = h `elem` rcStartup rc
              , svWake      = h `elem` map wolHost (rcWake rc) }
        in M.fromList [ (h, one h) | h <- nub (hosts <> M.keys (rcTmuxSockets rc)) ])
      <$> prefsD <*> remoteHostsD <*> hostTreesD <*> hostStatusD
    -- The open remote tabs' trees, keyed by TAB key and merged into the same
    -- tree the flipper and tab ordering consume ('allTreeD'), so remote
    -- windows flip and order exactly like local ones.  A tab's target may be
    -- the session's name or its id.
    remoteFlipD <- holdUniqDyn $
        (\hostTrees tabs -> M.fromList
            [ (n, (host <> " · " <> nm, ws))
            | n <- tabs
            , Just (host, target) <- [remoteTabHostTarget n]
            , Just (_, tree) <- [M.lookup host hostTrees]
            , Just (_, (nm, ws)) <- [find (\(sid, (nm', _)) -> nm' == target || sid == target)
                                          (M.toList tree)] ])
          <$> hostTreesD <*> remoteTabsD
    let allTreeD = M.union <$> paneTreeD <*> remoteFlipD
    -- The MRU is built ENTIRELY from leksah-originated interactions — never from
    -- reading "which pane tmux thinks is active" (that follows any client on the
    -- session, and races the tree poll).  The tmux tree is used only to LIST
    -- panes/labels and to TRANSLATE a pane leksah already identified into indices.
    --
    -- Terminal recency comes solely from precise pane signals that carry an exact
    -- pane id: a pane click (jsPaneFocusE, from the global mousedown listener), a
    -- ⌘-number split select and a flipper pane commit (both via TerminalPaneFocused
    -- / flipSelE), and terminal creation (newTermPolledE).  A bare tab-activation
    -- (activePaneD) floats only NON-terminal tabs — a terminal already sits in the
    -- MRU from whichever pane signal last touched it, so there is no stale-tree
    -- resolution to double-bump the wrong pane.
    let notTermKey (TerminalKey _)  = False
        notTermKey (LeksahWinKey _) = False
        notTermKey _                = True
        -- A non-terminal tab gaining focus/click (side bar, bottom bar, editor).
        tabFlipE = fmapMaybe (\mk -> case mk of
                     Just k | notTermKey k -> Just (FlipTab k)
                     _                     -> Nothing) (updated activePaneD)
        -- A leksah-issued pane focus bubbled up from a CC tab (⌘-number split).
        ccPaneFocusE = fmapMaybe (\m -> listToMaybe
                     [ (s, p) | (_, dm) <- M.toList m
                         , Just (Identity (TerminalPaneFocused s p)) <- [DM.lookup TerminalTab dm] ]) tabE
        -- A leksah-window tab clicked in the tab row: promote its focused
        -- pane (see fireLwTabClick) — a focused VIEW leaf as its 'FlipView',
        -- a tmux window's active pane as its 'FlipPane' (falling back to any
        -- view for a views-only window).  This is what floats a clicked tab
        -- in the flipper/tab order — terminal tabs are excluded from tabFlipE
        -- (a bare activation isn't a pane recency signal) and the pane click
        -- promoter needs a real mousedown.
        lwTabFlipE = fmapMaybe id $ attachWith
          (\(lws, tree) lwi0 -> do
              -- (through nested leaves: the pane that really has the focus)
              let lwi = focusedLwOf lws lwi0
              lw <- M.lookup lwi lws
              let viewAt ls = listToMaybe
                    [ FlipView lwi l
                    | LeafId l <- ls
                    , Just pc <- [M.lookup (LeafId l) (lwPanes lw)]
                    , PaneView _ <- [pcKind pc] ]
                  focusedView = viewAt (maybe [] (:[]) (lwFocused lw))
                  anyView     = viewAt (treeLeafIds (lwTree lw))
                  tmuxPane = do
                    s   <- lwSession lw
                    win <- lwFocusedWindow tree lw
                    p   <- listToMaybe (filter tpActive (twPanes win) ++ twPanes win)
                    pure (FlipPane s (twIndex win) (tpIndex p))
              case focusedView of
                Just v  -> Just v
                Nothing -> case tmuxPane of
                  Just fp -> Just fp
                  Nothing -> anyView)
          ((,) <$> current leksahWindowsD' <*> current allTreeD) lwTabClickE
        -- Translate a clicked/selected pane id to its FlipPane (pure tree lookup).
        paneFocusFlipE = fmapMaybe id $ attachWith (\tree (s, pid) -> flipForPaneId s pid tree)
                     (current allTreeD) (leftmost [ splitPaneRef <$> jsPaneFocusE, ccPaneFocusE ])
        -- The user went to a terminal's Retry/error page: (deliberate?, session)
        -- from the tab that bubbled TerminalConnErrShown.  Resolve the session
        -- to its current pane via the tree and float it to the flipper MRU
        -- front.  A deliberate navigation (nav) always floats; the page merely
        -- appearing on a drop floats only when that terminal is the visible
        -- wide0 tab, so a background drop doesn't reorder tabs under the user.
        connErrShownE = fmapMaybe (\m -> listToMaybe
                     [ (nav, s) | (TerminalKey s, dm) <- M.toList m
                         , Just (Identity (TerminalConnErrShown nav)) <- [DM.lookup TerminalTab dm] ]) tabE
        connErrFlipE = fmapMaybe id $ attachWith
                     (\(tree, vis) (nav, s) ->
                        if nav || vis == Just (TerminalKey s)
                          then flipForSession s tree else Nothing)
                     ((,) <$> current allTreeD <*> current wide0ActiveD) connErrShownE
        -- A terminal's Retry attempt reconnected: the session id whose tab
        -- bubbled TerminalReconnected (see the raise-window handler below).
        reconnectedE = fmapMaybe (\m -> listToMaybe
                     [ s | (TerminalKey s, dm) <- M.toList m
                         , Just (Identity TerminalReconnected) <- [DM.lookup TerminalTab dm] ]) tabE
        -- A tab focused programmatically (editor opened by workspace double-click
        -- or terminal link) arrives as a focusin.  Float NON-terminal tabs only:
        -- a terminal's programmatic focus also fires on a control-mode follow of
        -- another client, so it is not a trustworthy pane-recency signal — real
        -- terminal focus comes through paneFocusFlipE instead.
        focusFlipE = fmapMaybe id $ attachWith
          (\rt str -> case [ k | (_, k) <- rt, T.pack (show k) == str ] of
             (TerminalKey _ : _)  -> Nothing
             (LeksahWinKey _ : _) -> Nothing
             (k:_)                -> Just (FlipTab k)
             []                   -> Nothing)
          (current recentTabs) focusTabE
        -- Opening a file to navigate to it floats that editor to the MRU front.
        openEditorFlipE = fmapMaybe (fmap FlipTab . listToMaybe . M.keys) openFileE'
        -- Opening Preferences (⌘, / menu) needs an explicit bump (it takes no focus).
        openPrefsFlipE = FlipTab PreferencesKey <$ showPrefsE
        -- The Shortcuts pane (⌘/ / menu) likewise takes no focus — bump it too.
        openShortcutsFlipE = FlipTab ShortcutsKey <$ showShortcutsE
        openTeamFlipE = FlipTab TeamKey <$ showTeamE
        -- …and a freshly opened browser pane (its address bar takes focus, but
        -- focusin floats only via the generic tab float, which can miss).
        openBrowserFlipE = FlipTab <$> newBrowserKeyE
        -- Every leksah-originated promotion from THIS window (all but the
        -- OS-window-became-key bump, which reads the log held below).
        localFlipBumpE = leftmost [ snd <$> flipSelE
                                  , snd <$> newTermPolledE
                                  , paneFocusFlipE
                                  , lwTabFlipE
                                  , connErrFlipE
                                  , treeSelFlipE
                                  , tabFlipE
                                  , focusFlipE
                                  , openEditorFlipE
                                  , openPrefsFlipE
                                  , openShortcutsFlipE
                                  , openTeamFlipE
                                  , openBrowserFlipE ]
    -- The MRU: THE shared flip order — one '_flipMru' list in the IDE record used
    -- by every OS window (single source of truth, no per-window copies).  This
    -- window WRITES its promotions via modifyIDE_ (flipBumpE, in the ideAction
    -- chain below) and READS the order back through its polled ideD, so all
    -- windows always show the same list.
    let becameKeyE = void (ffilter id (updated isActiveD))
        -- Became key (window brought forward by mouse OR by a cross-window flip
        -- raise): promote what the user is actually focused on HERE — never a
        -- stale remembered item, which would shove a just-flipped-to pane down to
        -- #2 (the raise re-promoting the window's previous active pane).
        --
        -- Editors (and other non-terminal wide0 tabs): the shown wide0 tab, at
        -- once.  Terminals: NOT here — a terminal's focused pane is read from the
        -- DOM after a 0.5 s settle (becameKeyPaneFlipE below), so a cross-window
        -- flip's now-focused target wins and an external control-mode switch (no
        -- input focus here) never promotes.
        becameKeyEditorE = fmapMaybe (\wa -> case wa of
                Just (TerminalKey _)  -> Nothing
                Just (LeksahWinKey _) -> Nothing
                Just k                -> Just (FlipTab k)
                Nothing               -> Nothing)
              (tag (current wide0ActiveD) becameKeyE)
    -- Terminal side of became-key: 0.5 s after the window is brought forward,
    -- read the pane that STILL holds input focus and promote it.  This is what
    -- floats the active pane of a raised terminal window to the top (mouse
    -- activation), and re-affirms a cross-window flip's target pane.
    becameKeyDelayedE <- delay 0.5 becameKeyE
    becameKeyPaneIdE <- performEvent $ ffor becameKeyDelayedE $ \_ -> do
        wlog wid "ENTER becameKeyPaneId (liftJSM leksahFocusedTermPane)"
        r <- liftJSM $
            valToText =<< jsg ("window" :: Text) ^. js0 ("leksahFocusedTermPane" :: Text)
        wlog wid "EXIT becameKeyPaneId"
        return r
    let becameKeyPaneFlipE = fmapMaybe id $ attachWith
          (\tree ref -> let (s, pid) = splitPaneRef ref
                        in if T.null pid then Nothing else flipForPaneId s pid tree)
          (current allTreeD) becameKeyPaneIdE
        -- (a pane of a window a terminal VIEW leaf shows is credited to
        -- that view, the entry the flipper lists for it)
        flipBumpE = attachWith (\(lws, tree) -> canonFlipItem lws tree)
          ((,) <$> current leksahWindowsD' <*> current allTreeD)
          (leftmost [ localFlipBumpE, becameKeyEditorE, becameKeyPaneFlipE ])
    flipMruD <- holdUniqDyn (_flipMru <$> ide)
    performEvent_ $ ffor flipBumpE $ \fi -> wlog wid ("flipBump " <> show fi)
    performEvent_ $ ffor (updated flipMruD) $ \mru -> wlog wid ("flipMru<-shared front=" <> show (take 3 mru))
    -- A terminal's Retry reconnected: if that terminal is STILL this window's
    -- active tab (the user didn't navigate away while it reconnected), bring
    -- this window forward so the reconnected terminal is visible again.  The
    -- event fires in the window that owns the tab, so raising 'widN' is right.
    performEvent_ $ ffor
        (attachWithMaybe (\act s -> if act == Just (TerminalKey s) then Just s else Nothing)
                         (current wide0ActiveD) reconnectedE) $ \s -> do
        wlog wid ("reconnected while active -> raise window " <> T.unpack s)
        liftIO (requestRaiseWindow widN)
    -- The flip list, kept populated and updated ONLY while the flipper is hidden
    -- (frozen during a flip) and only on genuine changes (holdUniqDyn).  This
    -- mirrors the old tab MRU, which never changed the list under the flipper —
    -- changing it on the open event, or churning it every tmux poll, crashes the
    -- flipper's selectViewListWithKey ("Same key fired multiple times for Merge").
    -- Other OS windows' wide0 tabs (editors) — added to the flip list so the
    -- flipper spans all windows; terminals are excluded (already global via the
    -- pane tree).  Selecting one raises its owning window (the ownership split
    -- below), rather than stealing it into this window.
    -- (Not their Welcome panes: a Welcome only fills an empty window, and a
    -- phone's is for the phone.)
    let notWelcome k = case k of WelcomeKey _ -> False; _ -> True
    otherTabsD <- holdUniqDyn
      ((\wins -> [ k | (w, ww) <- M.toList wins, w /= wid, k <- _wwWide0 ww, notWelcome k ]) <$> webWindowsD)
    hiddenWinsD   <- holdUniqDyn ((^. hiddenWindows) <$> ide)
    flipLiveD <- holdUniqDyn (buildFlipItems <$> leksahWindowsD' <*> flipMruD <*> recentTabs <*> otherTabsD <*> allTreeD <*> hiddenWinsD)
    -- The list the flipper shows.  It updates freely while hidden (labels, tabs),
    -- but the authoritative refresh is a *snapshot taken on open* (openListE),
    -- built from the current shared MRU and the freshly-read tree.  We trust our
    -- own MRU order as-is: no float of "tmux's active pane" (that recency call is
    -- the ambiguous read this design removes).  Relying on @updated flipLiveD@
    -- alone left it stale — after a flip, holdUniqDyn suppresses the (already-
    -- front) re-bump, so the flipper reopened with the pre-flip order.  The
    -- snapshot fires one frame before the flipper actually opens.
    let openListE = attachWith
          (\(lws, mru, rt, rtree, other, hidden) (_, tree) ->
             buildFlipItems lws mru rt other (M.union tree rtree) hidden)
          ((,,,,,) <$> current leksahWindowsD' <*> current flipMruD
                   <*> current recentTabs <*> current remoteFlipD
                   <*> current otherTabsD <*> current hiddenWinsD)
          openPollE
    flipItemsD <- holdDyn [] (leftmost
          [ openListE
          , gate (current (not <$> flipperVisibleD)) (updated flipLiveD) ])
    -- The shared leksah-window map, for pane→owning-tab resolution here.
    leksahWindowsD' <- holdUniqDyn ((^. leksahWindows) <$> ide)
    -- What 'leafDragJs' needs to pick a pane up by its window's TAB, for
    -- every leksah window — not just the ones whose body is built (tab bodies
    -- are lazy, and only a built window publishes its '__leksahLwGeom').
    -- Source identification only: drop targets still come from the live
    -- geometry of what is on screen.
    lwSrcPb <- getPostBuild
    performEvent_ $ ffor (leftmost [ updated leksahWindowsD'
                                   , tag (current leksahWindowsD') lwSrcPb ]) $ \lws ->
      liftJSM . void . eval $ "window.__leksahLwSrc = {" <> T.intercalate ","
        [ jsQuote i <> ":{leaves:[" <> T.intercalate "," [ T.pack (show l) | LeafId l <- treeLeafIds (lwTree lw) ]
          <> "],tmux:[" <> T.intercalate "," (map (T.pack . show) tmuxLeaves)
          <> "],srv:" <> maybe "null" jsQuote srv <> "}"
        | (i, lw) <- M.toList lws
        , let (_, _, srv, tmuxLeaves) = lwGeom lw ] <> "};"
    -- Where each named agent's pane is, so dragging its card in the Agents
    -- pane picks that pane up (see 'leafDragJs').  A Claude pane that shares
    -- its tmux window with others moves on its own (the tmux pane id); a
    -- canned agent shown as a terminal VIEW leaf (the browser demo) is that
    -- leaf.
    agentPanesD <- holdUniqDyn $ (\lws tree ->
        M.fromListWith (\_ old -> old) $
          [ (a, (lwi, l, if length (twPanes w) > 1 then Just (tpId pn) else Nothing))
          | (s, (_, wins)) <- M.toList tree, w <- wins, pn <- twPanes w
          , Just a <- [tpAgentName pn]
          , Just (lwi, LeafId l) <- [flipPaneLeaf lws tree s (twIndex w)] ]
          <>
          [ (a, (lwi, l, Nothing))
          | (lwi, lw) <- M.toList lws
          , (LeafId l, PaneContent (PaneView (TerminalKey s)) _) <- M.toList (lwPanes lw)
          , Just (_, wins) <- [M.lookup s tree], w <- wins, pn <- twPanes w
          , Just a <- [tpAgentName pn] ])
        <$> leksahWindowsD' <*> allTreeD
    -- The Tmux tree's rows, keyed exactly as the rows are ("host|%id" for a
    -- pane, "host|session|index" for a window; host empty = leksah's own
    -- tmux), for 'leafDragJs': a pane row picks its pane up (its leaf, or the
    -- tmux pane when it shares its window), and hovering a row during a drag
    -- brings up the leksah window showing it.
    tmuxRowsD <- holdUniqDyn $ (\lws tree ->
        let split k = case T.stripPrefix "ssh://" k of
              Just rest -> (T.takeWhile (/= '#') rest, T.drop 1 (T.dropWhile (/= '#') rest))
              Nothing   -> ("", k)
            rows = [ (host <> "|" <> sid, key, w)
                   | (key, (_, wins)) <- M.toList tree, let (host, sid) = split key
                   , w <- wins ]
        in ( M.fromList
               [ (fst (split key) <> "|" <> tpId pn, (lwi, l, length (twPanes w) > 1))
               | (_, key, w) <- rows, pn <- twPanes w
               , Just (lwi, LeafId l) <- [flipPaneLeaf lws tree key (twIndex w)] ]
           , M.fromList
               [ (hs <> "|" <> T.pack (show (twIndex w)), lwi)
               | (hs, key, w) <- rows
               , Just lwi <- [paneOwnerLw lws tree key (twIndex w)] ] ))
        <$> leksahWindowsD' <*> allTreeD
    tmuxRowsPb <- getPostBuild
    performEvent_ $ ffor (leftmost [ updated tmuxRowsD, tag (current tmuxRowsD) tmuxRowsPb ]) $
      \(panes, wins) -> liftJSM . void . eval $
        "window.__leksahTmuxRows = {panes:{" <> T.intercalate ","
          [ jsQuote k <> ":{lw:" <> jsQuote lwi <> ",leaf:" <> T.pack (show l)
            <> ",multi:" <> (if multi then "true" else "false") <> "}"
          | (k, (lwi, l, multi)) <- M.toList panes ]
        <> "},wins:{" <> T.intercalate "," [ jsQuote k <> ":" <> jsQuote v | (k, v) <- M.toList wins ]
        <> "}};"
    agentPanesPb <- getPostBuild
    performEvent_ $ ffor (leftmost [ updated agentPanesD
                                   , tag (current agentPanesD) agentPanesPb ]) $ \m ->
      liftJSM . void . eval $ "window.__leksahAgentPanes = {" <> T.intercalate ","
        [ jsQuote a <> ":{lw:" <> jsQuote lwi <> ",leaf:" <> T.pack (show l)
          <> ",pane:" <> maybe "null" jsQuote mp <> "}"
        | (a, (lwi, l, mp)) <- M.toList m ] <> "};"
    -- The pane→owning-leksah-window resolver over the live maps, threaded to
    -- everything that maps flip items to buttons/tabs ('paneOwnerLw').
    let ownerOfD = paneOwnerLw <$> leksahWindowsD' <*> allTreeD
    -- The active wide0 tab KEY (not just its session): 'hintTarget' /
    -- 'flipSelHighlight' need to know WHICH leksah window is front to decide
    -- whether a pane is on screen.
    activeWide0KeyD <- holdUniqDyn (M.lookup "wide0" <$> visibleTabsD)
    let flipItemLabel lws names tree fi = case fi of
          FlipTab k      -> tabLabelText k names
          FlipPane n w p -> flipPaneLabel n w p tree
          FlipView n l   -> flipViewLabel lws names tree n l
        -- A small square before each entry, coloured by the OS window that owns
        -- the pane — a visual cue of where selecting it will take you.  Only when
        -- there is more than one window (a single window needs no disambiguation).
        -- A phone's window is drawn as a little phone (taller than wide);
        -- while the phone is away it is an outline only.
        flipIconAttr :: Int -> (Map Text LeksahWindow, Map Text (Text, [TmuxWindow]), Map WindowId WebWindow) -> FlipItem -> Map Text Text
        flipIconAttr cnt (lws, tree, wins) fi
          | cnt <= 1 = "style" =: "display:none"
          | otherwise = case flipOwnerWindow lws tree wins fi of
              Just w  -> case flipWindowKind wins w of
                0 -> "class" =: "flip-win-icon"
                      <> "style" =: ("background-color:" <> windowColorCss w)
                1 -> "class" =: "flip-win-icon phone"
                      <> "style" =: ("background-color:" <> windowColorCss w)
                _ -> "class" =: "flip-win-icon phone offline"
                      <> "style" =: ("border-color:" <> windowColorCss w)
              Nothing -> "class" =: "flip-win-icon shared"
        -- The type icon (file icon for editors, tmux-window icon for terminals /
        -- their panes) between the owner-window square and the label.  A terminal
        -- window icon is colour-meaningful (its alert state), so it carries
        -- 'term-alert-icon' to stay exempt from the mono/colour icon swap; a file
        -- icon is a plain B&W glyph and swaps like the editor-tab icons.  Hidden
        -- when the entry has no icon.
        flipTypeClass :: FlipItem -> Text
        flipTypeClass fi = case fi of
              FlipPane {}             -> "flip-type-icon term-alert-icon"
              FlipTab (TerminalKey _) -> "flip-type-icon term-alert-icon"
              _                       -> "flip-type-icon"
        flipTypeIconAttr :: Map Text LeksahWindow -> Map Text (Text, [TmuxWindow]) -> FlipItem -> Map Text Text
        flipTypeIconAttr lws tree fi = case flipIconSrc lws tree fi of
          Just src -> "class" =: flipTypeClass fi <> "src" =: src
          Nothing  -> "style" =: "display:none"
        flipLabel fiD = do
          elDynAttr "span" (flipIconAttr <$> winCountD
                              <*> ((,,) <$> leksahWindowsD' <*> allTreeD <*> webWindowsD) <*> fiD) (pure ())
          elDynAttr "img" (flipTypeIconAttr <$> leksahWindowsD' <*> allTreeD <*> fiD) (pure ())
          -- (unchanged labels are not re-sent: the inputs change on every
          -- poll, and every window — a phone's too — would get each one)
          dynText =<< holdUniqDyn
            (flipItemLabel <$> leksahWindowsD' <*> terminalNamesD <*> allTreeD <*> fiD)
    winCountD <- holdUniqDyn (M.size <$> webWindowsD)
    -- The flipper commits on the ⌘ keyup — which never arrives when the user
    -- leaves the app mid-flip (⌘` then, still holding ⌘, Tab to another app):
    -- the release goes to the other app and the flipper would stay up.  So
    -- when this window loses focus, dismiss it WITHOUT committing (the active
    -- pane stays as it was).  "Lost focus" = the page no longer has focus
    -- after the blur settles: focus moving into one of the page's own iframes
    -- (a browser pane) also fires blur, but document.hasFocus() stays true.
    (flipBlurE, fireFlipBlur) <- newTriggerEvent
    flipBlurPb <- getPostBuild
    performEvent_ $ ffor flipBlurPb $ \_ -> liftJSM $ do
        _ <- jsg ("window" :: Text) ^. jss ("leksahFlipBlurred" :: Text)
                (fun $ \_ _ _ -> liftIO (fireFlipBlur ()))
        void $ eval ("(function(){ if (window.__leksahFlipBlurHooked) return;"
                     <> " window.__leksahFlipBlurHooked = true;"
                     <> " window.addEventListener('blur', function(){ setTimeout(function(){"
                     <> "   if (!document.hasFocus() && window.leksahFlipBlurred) window.leksahFlipBlurred();"
                     <> " }, 0); }); })()" :: Text)
        -- …and when the window GAINS focus: back from the app switcher,
        -- including ⌘-Tab landing on leksah itself, where no blur reaches the
        -- page (the switcher keeps the ⌘ keyup too).  Focus coming back out
        -- of one of the page's own iframes (a browser pane) also fires
        -- 'focus' — and the flip-step code does exactly that when a flip
        -- starts inside a browser pane — so this separate listener notes when
        -- a blur only moved focus INTO an iframe, and ignores the focus that
        -- returns from it.
        void $ eval ("(function(){ if (window.__leksahFlipFocusHooked) return;"
                     <> " window.__leksahFlipFocusHooked = true;"
                     <> " var intoFrame = false;"
                     <> " window.addEventListener('blur', function(){ setTimeout(function(){"
                     <> "   var ae = document.activeElement;"
                     <> "   intoFrame = document.hasFocus() && !!ae && ae.tagName === 'IFRAME';"
                     <> " }, 0); });"
                     <> " window.addEventListener('focus', function(){"
                     <> "   if (intoFrame) { intoFrame = false; return; }"
                     <> "   if (window.leksahFlipBlurred) window.leksahFlipBlurred();"
                     <> " }); })()" :: Text)
    -- Narrow mode (phones and other small displays; see 'narrowCss' in
    -- "IDE.Web.Layout"): a matchMedia hook keeps the html.leksah-narrow class
    -- in step with the window width and tells us here ('narrowD').  In narrow
    -- mode a tap outside the open flipper or ☰ menu closes it.
    (narrowE, fireNarrow) <- newTriggerEvent
    narrowPb <- getPostBuild
    performEvent_ $ ffor narrowPb $ \_ -> liftJSM $ do
        _ <- jsg ("window" :: Text) ^. jss ("leksahNarrowChanged" :: Text)
                (fun $ \_ _ args -> case args of
                    (v : _) -> valToBool v >>= liftIO . fireNarrow
                    _       -> return ())
        void $ eval narrowModeJs
    narrowD <- holdUniqDyn =<< holdDyn False narrowE
    -- Which area the narrow layout shows: the one whose tab was activated last.
    let activeAreaD = (\vis mk -> listToMaybe [ a | (a, k) <- M.toList vis, Just k == mk ])
                        <$> visibleTabsD <*> activePaneD
    narrowAreaD <- holdUniqDyn =<< holdDyn "wide0" (fmapMaybe id (updated activeAreaD))
    narrowAreaPb <- getPostBuild
    performEvent_ $ ffor (leftmost [updated narrowAreaD, tag (current narrowAreaD) narrowAreaPb]) $ \a ->
      liftJSM . void . eval $
        "(function(c){ ['tall','wide0','wide1'].forEach(function(x){ c.remove('narrow-show-' + x); });"
        <> " c.add('narrow-show-' + " <> jsQuote a <> "); })(document.documentElement.classList)"
    -- ☰ toggles the in-page menus; choosing a command closes them.
    performEvent_ $ ffor (fmapMaybe (^? _ToolbarMenuClick) toolbarE) $ \_ -> liftJSM . void . eval $
      ("document.documentElement.classList.toggle('narrow-menu-open')" :: Text)
    performEvent_ $ ffor menubarE $ \_ -> liftJSM . void . eval $
      ("document.documentElement.classList.remove('narrow-menu-open')" :: Text)
    -- Clicking the title (the active pane's details) opens the flipper on the
    -- current entry, in any window; pick with a click, dismiss with a click
    -- outside it.
    -- A phone's Welcome pane: "Switch pane…" opens the flipper as the title
    -- does; a pane button selects that pane here, as the flipper would.
    -- (A trigger of their own, fired by the Welcome tab: read back out of
    -- 'tabE' they would feed 'selectTabE', which builds the tabs that make
    -- 'tabE' — a causality loop, and the window never built.)
    (welcomeReqE, fireWelcomeReq) <- newTriggerEvent
    let welcomePaneE = attachWith
          (\rt k -> M.singleton (maybe "tall" fst (find ((== k) . snd) rt)) k)
          (current recentTabs) (fmapMaybe (^? _WelcomeShowPane) welcomeReqE)
    let titleFlipE = leftmost [ fmapMaybe (^? _ToolbarTitleClick) toolbarE
                              , () <$ fmapMaybe (^? _WelcomeSwitch) welcomeReqE ]
    -- …dropping down from where the title was clicked ('flipAtTitleJs'),
    -- placed before it shows.
    performEvent_ $ ffor (gate (not <$> current narrowD) titleFlipE) $ \_ ->
      liftJSM (void (eval flipAtTitleJs))
    -- The open flipper's keys ('flipperKeysJs'): ↑/↓ step, Enter picks as a
    -- click does, Escape dismisses — with or without ⌘ held.
    (flipKeyE, fireFlipKey) <- newTriggerEvent
    flipKeysPb <- getPostBuild
    performEvent_ $ ffor flipKeysPb $ \_ -> liftJSM $ do
        void $ eval flipperKeysJs
        void $ jsg ("window" :: Text) ^. jss ("leksahFlipperKey" :: Text)
               (fun $ \_ _ args -> case args of
                  (v : _) -> valToText v >>= liftIO . fireFlipKey
                  _       -> return ())
    -- Only while it IS open: the JS arming runs a round trip behind (and is
    -- armed early by a title click), so a stray key from either edge must not
    -- reopen it — an arrow is a step, and a step opens a closed flipper.
    let openKeyE   = gate (current flipperVisibleD) flipKeyE
        flipArrowE = leftmost [ True  <$ ffilter (== ("down" :: Text)) openKeyE
                              , False <$ ffilter (== "up") openKeyE ]
        flipEnterE = () <$ ffilter (== ("enter" :: Text)) openKeyE
        flipEscE   = () <$ ffilter (== ("cancel" :: Text)) openKeyE
    -- The tab flipper: always opens already-advanced (⌘` = the previous tab);
    -- in narrow mode the title tap opens it at entry 0 instead.  It is
    -- dismissed without a commit when the window loses or regains focus
    -- (flipBlurE, above) and, in narrow mode, on a tap outside it.
    -- Opened by the title (rather than ⌘\`): no ⌘ is held, and it drops down
    -- from the title instead of sitting in the middle.
    titleOpenD <- holdDyn False (leftmost [True <$ titleFlipE, False <$ flipStepE])
    -- (The arrows step it like ⌘\` does, but aren't a ⌘\` — they don't move
    -- a title-opened flipper back to the middle: see 'titleOpenD'.)
    (flipperVisibleD, flipperSelD, flipSelIndexD, flipRawE, flipClickE) <-
        flipperWidget flipItemsD (leftmost [flipStepE, flipArrowE]) rawFlipDoneE selfSelectedD
                      titleFlipE
                      -- A click on an item commits it and closes the flipper,
                      -- so a ⌘ release after it finds it closed and commits
                      -- nothing more.  Enter (⌘Enter) is a click.
                      (leftmost [flipBlurE, () <$ flipClickE, flipEscE])
                      flipEnterE ((&&) <$> titleOpenD <*> (not <$> narrowD))
                      flipLabel
    -- Arm the keys only while it is up.
    performEvent_ $ ffor (updated flipperVisibleD) $ \vis -> liftJSM . void . eval $
      ("window.leksahFlipperKeys && window.leksahFlipperKeys(" <> (if vis then "true" else "false") <> ")" :: Text)
    -- …and when ⌘-Tab takes the ⌘ keyup but leaves leksah in front (the
    -- app switcher, Escaped or landing back on leksah): no blur, no focus,
    -- no keyup reaches the page.  So while the flipper is up — and only then
    -- — poll whether ⌘ is still physically held ('cmdHeldNow'; macOS only,
    -- 'Nothing' elsewhere stops the poll at once).  Two consecutive "not
    -- held" readings dismiss it without committing: one would race a normal
    -- release, whose keyup commits through 'rawFlipDoneE' a moment later.
    -- A generation number retires the previous poll thread whenever the
    -- flipper opens again, so there is never more than one.
    flipPollGen <- liftIO (newIORef (0 :: Int))
    -- (Not when the title click opened it: no ⌘ is held at all then —
    -- 'titleOpenD', above.)
    -- (zipDyn: the title click sets both in the SAME frame; a sampled
    -- 'current titleOpenD' would still read the old False there.)
    performEvent_ $ ffor (updated (zipDyn titleOpenD flipperVisibleD)) $ \(byTitle, vis) -> liftIO $ do
        gen <- atomicModifyIORef' flipPollGen (\g -> (g + 1, g + 1))
        when (vis && not byTitle) . void . forkIO $
          let poll ups = do
                threadDelay 100000
                current' <- readIORef flipPollGen
                when (current' == gen) $ cmdHeldNow >>= \case
                  Nothing    -> return ()
                  Just True  -> poll (0 :: Int)
                  Just False | ups >= 1  -> fireFlipBlur ()
                             | otherwise -> poll (ups + 1)
          in poll 0
    -- The AI-session picker, in the same overlay slot (only one is ever up).  It
    -- opens ON entry 0 — the active pane's default session — so a bare chord tap
    -- commits the default, and Escape dismisses it.
    -- Wrapped so the two overlays are told apart in the DOM (both are
    -- '.flipper'); the wrapper is static, so it doesn't disturb the absolute
    -- positioning inside.
    (aiPickerVisibleD, _aiPickerSelD, _aiPickerIdxD, aiCommitE, _) <-
        divClass "ai-picker-host" $
            flipperWidget aiItemsD aiStepE aiDoneE (pure False)
                          aiOpenE aiCancelE never (pure False) aiChoiceLabel
    -- Thicken THIS window's flipper border when the highlighted item lives here.
    selfSelectedD <- holdUniqDyn $
      (\lws tree wins msel -> case msel of
          Just (_, fi) -> flipOwnerWindow lws tree wins fi == Just wid
          Nothing      -> False)
      <$> leksahWindowsD' <*> allTreeD <*> webWindowsD <*> flipperSelD
    -- Live preview of the flip destination: as the highlight moves, walk the OS
    -- window that OWNS the highlighted entry to the top, so you can see what you
    -- are about to select rather than only finding out on release.  Raised
    -- WITHOUT taking the keyboard ('requestOrderWindowFront', @orderFront:@):
    -- the flipper commits on the modifier keyup, and that reaches only the KEY
    -- window, so a preview that stole focus would leave the flipper stuck open
    -- (the same failure the browser-pane keyboard release above fixes).
    -- Only the acting window runs this — everyone else's 'flipperVisibleD' is
    -- False (their flipper is the JS mirror, not this widget).  Our own window
    -- is included: after stepping through another window's entries, coming back
    -- to a local one must bring us out from under it.  Entries with no owner
    -- (shared side/bottom tabs) leave the z-order alone.
    flipPreviewWinD <- holdUniqDyn $
      -- (Not for a flipper opened from the title: you pick from it with a
      -- click, in this window, so nothing should come over it.)
      (\byTitle vis lws tree wins msel ->
          if vis && not byTitle then flipOwnerWindow lws tree wins . snd =<< msel else Nothing)
      <$> titleOpenD <*> flipperVisibleD <*> leksahWindowsD' <*> allTreeD <*> webWindowsD <*> flipperSelD
    performEvent_ $ ffor (fmapMaybe id (updated flipPreviewWinD)) $ \(WindowId n) -> do
        wlog wid ("flipper preview -> order window " <> show n <> " front")
        liftIO (requestOrderWindowFront n)
    -- Global flipper mirror: show this window's open flipper on every OTHER OS
    -- window too.  We drive it with a DIRECT JS broadcast (ideJSM_ →
    -- leksahFlipMirror in every context, see flipMirrorJs) on open / step / close,
    -- NOT shared reflex state: a per-keystroke burst of modifyIDE_ fan-out drops
    -- and reorders the cross-window trigger fires to background webviews (which
    -- left the mirror stuck open), whereas ordered evaluateJavaScript always lands
    -- the final hide.  Only the active window's flipper is ever up, so only it
    -- broadcasts; leksahFlipMirror skips the owning window by id.
    -- Each mirror entry carries its owner window id (-1 = shared) so the mirror
    -- can draw the owner-coloured icon and thicken the border on the owning window.
    flipMirrorItemsD <- holdUniqDyn $
      (\items lws wins names tree ->
         [ ( flipItemLabel lws names tree fi
           , maybe (-1) (\(WindowId n) -> n) (flipOwnerWindow lws tree wins fi)
           , fromMaybe "" (flipIconSrc lws tree fi)
           , maybe 0 (flipWindowKind wins) (flipOwnerWindow lws tree wins fi) )
         | (_, fi) <- items ])
      <$> flipItemsD <*> leksahWindowsD' <*> webWindowsD <*> terminalNamesD <*> allTreeD
    flipMirrorStateD <- holdUniqDyn $
      (,,) <$> flipperVisibleD <*> flipMirrorItemsD <*> flipSelIndexD
    let flipMirrorShowE = fmapMaybe (\(v, is, i) -> if v then Just (is, i) else Nothing)
                                    (updated flipMirrorStateD)
        flipMirrorHideE = fmapMaybe (\(v, _, _) -> if v then Nothing else Just ())
                                    (updated flipMirrorStateD)
    performEvent_ $ ffor (updated flipperVisibleD) $ \v -> wlog wid ("flipper visible=" <> show v)
    -- The flipper is keyboard-only, and a native browser pane may be holding
    -- the keyboard (its WKWebView is a first responder of its own).  ⌘\` itself
    -- arrives as a menu key equivalent and opens this, but the ⌘ KEYUP that
    -- commits the flip goes to the first responder — so hand the keyboard back
    -- to the page the instant the flipper opens, rather than waiting for the
    -- reporter's next tick to notice the overlay (a lost keyup left the flipper
    -- stuck open).
    performEvent_ $ ffor (ffilter id (updated flipperVisibleD)) $ \_ ->
        liftJSM . void $ eval
            ("window.leksahBrowserRelease && window.leksahBrowserRelease();" :: Text)
    performEvent_ $ ffor (updated flipSelIndexD) $ \i -> wlog wid ("flipper selIndex=" <> show i)
    performEvent_ $ ffor flipMirrorShowE $ \(is, i) -> wlog wid ("flipMirror write show idx=" <> show i <> " nItems=" <> show (length is) <> " (shared state)")
    performEvent_ $ ffor flipMirrorHideE $ \() -> wlog wid "flipMirror write hide (shared state)"
    -- Draw the flipper mirror in THIS window from the SHARED '_flipMirror' state
    -- (which fans out to every window via the MVar poll), evaluating ONLY in our
    -- OWN jsaddle context.  Never broadcast JS across windows: 'ideJSM_' into every
    -- WKWebView deadlocks jsaddle-wkwebview's synchronous main-thread bridge once a
    -- second window exists.  'leksahFlipMirror' skips the owning window (owner == our
    -- id), so the acting window keeps showing its real reflex flipper; the poll
    -- gives background windows their mirror within one tick (≤0.5s), and because we
    -- render the LATEST shared state (not replayed steps) the hide always lands — no
    -- stuck mirror even under a rapid ⌘` burst.
    flipMirrorSharedD <- holdUniqDyn (_flipMirror <$> ide)
    performEvent_ $ ffor (updated flipMirrorSharedD) $ \m -> do
        wlog wid ("ENTER flipMirrorRead " <> maybe "hide" (const "show") m)
        case m of
          Just (owner, is, i) ->
            liftJSM . void $ jsg ("window" :: Text)
              ^. js3 ("leksahFlipMirror" :: Text)
                   owner (decodeUtf8 (BS.toStrict (encode is))) i
          Nothing ->
            liftJSM . void $ jsg ("window" :: Text)
              ^. js1 ("leksahFlipMirrorHide" :: Text) widN
        wlog wid "EXIT flipMirrorRead"
    -- A ⌘-drag pane move that some OTHER window owns: hand this window the
    -- pointer so it can offer its own drop target (see @leksahDragPreview@).
    -- Same rule as the flipper mirror above — evaluated ONLY in our own
    -- jsaddle context, never broadcast; 'leksahDragPreview' ignores the
    -- payload when the owner is us, since our own shadow is the real one.
    dragPreviewD <- holdUniqDyn (_dragPreview <$> ide)
    performEvent_ $ ffor (updated dragPreviewD) $ \case
        Just msg ->
          liftJSM . void $ jsg ("window" :: Text)
            ^. js1 ("leksahDragPreview" :: Text) msg
        Nothing ->
          liftJSM . void $ jsg ("window" :: Text)
            ^. js0 ("leksahDragPreviewEnd" :: Text)
    -- Split the flipper selection: a tab selects as before; a pane brings its
    -- terminal up in wide0 (below) and makes that tmux pane active.
    -- A ⌘-number on a non-active wide0 button feeds a synthetic flip selection
    -- (always wide0), so it navigates through the same path as the flipper.
    (numFlipE, fireNumFlip) <- newTriggerEvent
    -- Hiding the side/bottom bar must never leave its pane ACTIVE but
    -- INVISIBLE: when the active tab lives in the newly hidden area, commit a
    -- synthetic flip to the first still-visible item in the flipper order —
    -- restricted to THIS window's items (hiding a bar must not raise another
    -- OS window).  Rides the normal flip path, so focus lands properly.
    let barHiddenE = leftmost
          [ "tall"  <$ ffilter (== TallHide) (updated tallVisD)
          , "wide1" <$ ffilter (== TallHide) (updated wide1VisD) ]
        hidePick (mact, rt, items, lws, tree, wins, tv, wv) area =
          case mact of
            Just k | maybe "wide0" fst (find ((== k) . snd) rt) == area ->
              -- tv/wv still hold the PRE-event values in this frame, so the
              -- event's own area says what just hid; the other bar's state
              -- comes from its (unchanged) Behavior.
              let hiddenNow a = a == area
                    || (a == "tall"  && tv == TallHide)
                    || (a == "wide1" && wv == TallHide)
                  mine fi = case flipOwnerWindow lws tree wins fi of
                    Just w  -> w == wid
                    Nothing -> True
              in listToMaybe
                   [ (a, fi) | (a, fi) <- items, not (hiddenNow a), mine fi ]
            _ -> Nothing
        hideFlipE = attachWithMaybe hidePick
            ((,,,,,,,) <$> current activePaneD <*> current recentTabs
                       <*> current flipLiveD <*> current leksahWindowsD'
                       <*> current allTreeD <*> current webWindowsD
                       <*> current tallVisD <*> current wide1VisD)
            barHiddenE
    let flipSelE0 = leftmost [ fmapMaybe (listToMaybe . M.toList) flipRawE
                             , (\fi -> ("wide0", fi)) <$> numFlipE
                             , hideFlipE ]
        -- Narrow mode shows one pane at a time, so a pane that shares its
        -- TMUX window with others isn't switched to: the choice is held and
        -- 'narrowPopD' asks whether to pop it out into its own window.
        narrowSelB = (,,) <$> current narrowD <*> current leksahWindowsD' <*> current allTreeD
        narrowPopE = attachWithMaybe
          (\(narrow, lws, tree) (_, fi) ->
             if narrow then (\n -> (fi, n)) <$> sharedPaneCount lws tree fi else Nothing)
          narrowSelB flipSelE0
        flipSelE  = attachWithMaybe
          (\(narrow, lws, tree) sel@(_, fi) ->
             if narrow && isJust (sharedPaneCount lws tree fi) then Nothing else Just sel)
          narrowSelB flipSelE0
        -- The global flipper: classify each selection by the OS window that owns
        -- the tab (from the shared per-window state).  A wide0 item owned by
        -- ANOTHER window is a cross-window select — released with ⌘, it
        -- raises that window and makes the item active THERE; CLICKED, its
        -- tab moves into THIS window, where the flipper was; everything else (this
        -- window's tabs, shared side/bottom tabs, panes not yet open anywhere)
        -- follows the in-place path below.
        classifyFlip (lws, tree, wins) (a, fi) =
          case flipOwnerWindow lws tree wins fi of
            Just w | w /= wid -> Left (w, fi)
            _                 -> Right (a, fi)
        classifiedFlipE = attachWith classifyFlip
            ((,,) <$> current leksahWindowsD' <*> current allTreeD <*> current webWindowsD) flipSelE
        crossFlipE0 = fmapMaybe (either Just (const Nothing)) classifiedFlipE
        -- Tag each cross-window select with whether it was a click on the
        -- item (which fires in the same frame as the commit).
        -- An item of a phone that has gone away is always brought here, as
        -- if clicked: there is no window of its to raise.
        crossFlipE = attachWith (\wins (c, x@(w, _)) -> (c || flipWindowKind wins w == 2, x))
                       (current webWindowsD) $
          fmapMaybe (\(c, mx) -> (\x -> (c, x)) <$> mx) $
          mergeWith (\(c1, x1) (c2, x2) -> (c1 || c2, x1 <|> x2))
            [ (True, Nothing) <$ flipClickE, (\x -> (False, Just x)) <$> crossFlipE0 ]
        localFlipE = fmapMaybe (either (const Nothing) Just) classifiedFlipE
        flipTabE  = fmapMaybe (\(a, fi) -> case fi of
                        -- A view leaf commits by activating its leksah
                        -- window's tab (the leaf focus rides flipViewE below).
                        FlipTab k    -> Just (M.singleton a k)
                        FlipView n _ -> Just ("wide0" =: LeksahWinKey n)
                        _            -> Nothing) localFlipE
        flipPaneE = fmapMaybe (\(_, fi) -> case fi of FlipPane s w p -> Just (s, w, p); _ -> Nothing) localFlipE
        flipViewE = fmapMaybe (\(_, fi) -> case fi of FlipView n l -> Just (n, l); _ -> Nothing) localFlipE
    -- The narrow-mode pop-out prompt (see 'narrowPopE'): "⟨pane⟩ is in a
    -- window with N panes" — [Pop out into its own window] / [Cancel].  Pop
    -- out is the pane drag's "make it a window of its own" drop, sent through
    -- the same leksahLeafDrop entry ('dropIntoNewWindow').
    rec narrowPopD <- holdDyn Nothing $ leftmost [ Just <$> narrowPopE, Nothing <$ narrowPopDoneE ]
        narrowPopDoneE <- switchHold never =<< dyn (ffor narrowPopD $ \case
          Nothing -> return never
          Just (fi, n) -> do
            lbl <- sample (current (flipItemLabel <$> leksahWindowsD' <*> terminalNamesD <*> allTreeD))
            narrowPopDialog (lbl fi) n)
    let narrowPopOutE = fmapMaybe id $ attachWith
          (\(mp, lws, tree) popOut -> if popOut then fst <$> mp >>= popOutSrcJson lws tree else Nothing)
          ((,,) <$> current narrowPopD <*> current leksahWindowsD' <*> current allTreeD) narrowPopDoneE
    performEvent_ $ ffor narrowPopOutE $ \srcJson -> liftJSM . void . eval $
      "window.leksahLeafDrop && window.leksahLeafDrop(JSON.stringify({src:" <> srcJson
        <> ", dst:{kind:'window'}}))"
    performEvent_ $ ffor (attachWith (,) ((,) <$> lwsB <*> current allTreeD) flipPaneE) $
      \((lws, tree), (s, w, p)) -> do
        wlog wid ("ENTER flipPaneE selectTmuxPane " <> show (s, w, p))
        -- Commit the flip target into the MODEL first: the leaf owning the
        -- target window becomes its lw's focused pane, so the tab-select
        -- focus reconciler lands the keyboard there directly.  Leaving this
        -- to the CC client's %session-window-changed round trip let the
        -- reconciler focus the PREVIOUSLY focused leaf first — whose async
        -- focusin then raced (and sometimes overwrote) the late model
        -- write, leaving the flipper "landed" on the old pane.
        liftIO $ forM_ (flipPaneLeaf lws tree s w) $ \(lwi, l) ->
            mapM_ (uncurry setFocusedLeaf) (focusChain lws lwi l)
        liftIO $ case remoteTabHostTarget s of
          -- remote pane: select over ssh (off the reflex thread); the tab's
          -- control client hears %session-window-changed and re-renders
          Just (host, target) -> void . forkIO $ do
              selectRemoteTmuxPane host target w p
              fireRemotePoke ()
          Nothing -> selectTmuxPane s w p
        wlog wid "EXIT flipPaneE"
    -- Cross-window flip.  Released with ⌘: raise the owning OS window and make
    -- the item active there.  Clicked: the item's tab moves into THIS OS
    -- window, the one whose flipper was clicked (the 'moveTabTo' in the overUi
    -- list below).  Either way, for a terminal pane, also switch tmux to it.
    performEvent_ $ ffor (attachWith (,) ((,) <$> lwsB <*> current allTreeD) crossFlipE) $
      \((lws, tree), (clicked, (WindowId n, fi))) -> do
        if clicked
          then do
            wlog wid ("crossFlip click -> bring tab here from window " <> show n)
            -- The live preview may have walked the item's old window over
            -- this one; the item is HERE now, so come back to the front.
            liftIO $ requestRaiseWindow (let WindowId me = wid in me)
            -- …and give it the keyboard, once its terminal has mounted here.
            let movedLw = case fi of
                  FlipPane s w _ -> fst <$> flipPaneLeaf lws tree s w
                  FlipTab (LeksahWinKey n') -> Just n'
                  FlipView n' _ -> Just n'
                  _ -> Nothing
            liftIO $ mapM_ (\lw -> let WindowId me = wid in focusTerminalPaneAfterMove lw me) movedLw
          else do
            wlog wid ("crossFlip commit -> raise window " <> show n)
            liftIO $ requestRaiseWindow n
        liftIO $ case fi of
          FlipPane s w p -> do
            -- Same up-front model commit as the local flip above.
            forM_ (flipPaneLeaf lws tree s w) $ \(lwi, l) ->
                mapM_ (uncurry setFocusedLeaf) (focusChain lws lwi l)
            case remoteTabHostTarget s of
              Just (host, target) -> void . forkIO $ selectRemoteTmuxPane host target w p >> fireRemotePoke ()
              Nothing             -> selectTmuxPane s w p
          _ -> return ()
    -- Jump-to-teammate (⌃⌥A): pick the next attention-flagged window from the
    -- current pane tree, switch tmux to it (clears the flag), and bring its
    -- session's terminal up in wide0 (via openTabsE / selectTabE below).
    let focusAlertE = fmapMaybe (\e -> case e ^? _KeymapCommand of
                                        Just CommandFocusAlert -> Just (); _ -> Nothing) keymapE
        alertTargetE = fmapMaybe firstAlertWindow (tag (current paneTreeD) focusAlertE)
    performEvent_ $ ffor alertTargetE $ \(s, w) -> liftIO (selectTmuxWindow s w)
    let openFileE'0 = mapKeys EditorKey <$> openFileE
        -- A file living as a NATIVE PANE in some leksah window must not
        -- reopen as an editor tab: activate that leksah window's tab and
        -- refocus the pane instead.  Applied to the MERGED editor-open
        -- stream, so both in-page opens (tree/goto) and native ones
        -- (File ▸ Open, `leksah-cmd editor open`) are intercepted.
        leafViewOf i k = listToMaybe
          [ lwi | (lwi, lw) <- M.toList (i ^. leksahWindows)
                , l <- treeLeafIds (lwTree lw)
                , Just (PaneContent (PaneView k') _) <- [M.lookup l (lwPanes lw)]
                , k' == k ]
        openFileSplitE = attachWith
          (\i m -> ( [ (lwi, k) | (k, _) <- M.toList m
                                , Just lwi <- [leafViewOf i k] ]
                   , M.filterWithKey (\k _ -> isNothing (leafViewOf i k)) m ))
          (current ide) (leftmost [openFileE'0, nativeOpenE0])
        openFileE' = ffilter (not . M.null) (snd <$> openFileSplitE)
        openLeafE = ffilter (not . null) (fst <$> openFileSplitE)
    performEvent_ $ ffor openLeafE $ \hits ->
      liftIO . void . forkIO $ forM_ hits $ \(lwi, k) -> do
        -- termTabKey resolves a leksah-window id directly, so this raises
        -- the owning tab (in whichever OS window holds it).
        requestLocalTerm lwi
        -- leafOpenPane's already-in-layout branch just refocuses the pane.
        fireLeafOpen (lwi, PaneContent (PaneView k) Nothing, False)
    -- Files open as native view panes anywhere in the leksah windows
    -- (restored or ⌥-opened), for the editor routing set below.
    layoutFileKeysD <- holdUniqDyn $
        (\i -> S.fromList
           [ k | lw <- M.elems (i ^. leksahWindows)
               , l <- treeLeafIds (lwTree lw)
               , Just (PaneContent (PaneView k@(EditorKey _)) _)
                   <- [M.lookup l (lwPanes lw)] ])
        <$> ide
    let layoutFileKeysE = leftmost
          [ ffilter (not . S.null) (updated layoutFileKeysD)
          , ffilter (not . S.null) (tag (current layoutFileKeysD) restorePb) ]
    openFileKeysD <- foldDyn ($) mempty $ leftmost
      [ (\new s -> s <> new) . S.fromList . M.keys <$> openFileE'
      , (\new s -> s <> new) <$> restoreFileKeysE
      -- Editors living as native view leaves in the seeded/edited layouts
      -- (they never flow through openFileE'; the editor event routing needs
      -- to know their files).  Derived from the live layouts, so it also
      -- covers ⌥-opens into leaves.
      , (\new s -> s <> new) <$> layoutFileKeysE
      , (\fp s -> s <> S.singleton (EditorKey fp)) <$> nativeOpenedFileE
      , (\ks s -> foldr S.delete s ks) . filter (\case EditorKey _ -> True; _ -> False) <$> detachCloseE ]
    -- Recently opened *files* (most recent first), for the File ▸ Open Recent
    -- menu.  Terminals aren't files, so they're excluded; the list accumulates
    -- across opens (capped) and is seeded from the saved session.
    let openedFilesE = leftmost [ M.keys <$> openFileE, (:[]) <$> nativeOpenedFileE ]
        addRecent new old = take 20 (new ++ filter (`notElem` new) old)
    recentFilesD <- foldDyn ($) [] $ leftmost
      [ addRecent <$> openedFilesE
      , const <$> restoreRecentFilesE ]
    recentFilesUniqD <- holdUniqDyn recentFilesD
    performEvent_ $ liftIO . updateRecentFiles <$> updated recentFilesUniqD
    -- The Add Project… dialog's recently-used inputs.  The dialog itself reads
    -- (and updates) the process-global mirror in "IDE.Web.ProjectRecents", so
    -- a second window's dialog is always current; this fold exists only to get
    -- them into the saved session, and to seed the mirror on restore.
    projectRecentsD <- foldDyn ($) emptyProjectRecents $ leftmost
      [ addRecentEntry <$> addProjectAddedE
      , const <$> restoreProjectRecentsE ]
    performEvent_ $ ffor restoreProjectRecentsE $ liftIO . setProjectRecents
    -- Terminals: the list pane (TerminalsKey, on the side) creates/selects
    -- terminals, which render as tabs in the editor area (wide0).  Each terminal
    -- reports its window title up through `tabE`; we fold those into the
    -- id->title map the list pane and tab buttons label themselves from.
    -- (the Workspace tree's server nodes ask for the same host actions)
    let terminalsListE = leftmost
          [ select (fan (select (fanMap tabE) (Const2 TerminalsKey))) TerminalsTab
          , select (fan (select (fanMap tabE) (Const2 WorkspaceKey))) TerminalsTab ]
        newTermClickE = fmapMaybe (^? _NewTerminal) terminalsListE
        selectTermE   = fmapMaybe (^? _SelectTerminal) terminalsListE
        -- The Terminals pane confirms before this fires, so just act on it:
        -- kill the tmux session and drop the terminal from the list/tabs.
        closeTermE    = fmapMaybe (^? _CloseTerminal) terminalsListE
        -- Drilling into the tmux tree: switch tmux to the chosen window/pane,
        -- then (below) bring its session's terminal up so the change is visible.
        selectWinE    = fmapMaybe (^? _SelectTerminalWindow) terminalsListE
        selectPaneE   = fmapMaybe (^? _SelectTerminalPane) terminalsListE
        -- The session to bring up, however the selection was made.
        selectAnyTermE = leftmost
          [ selectTermE
          , (\(s, _)    -> s) <$> selectWinE
          , (\(s, _, _) -> s) <$> selectPaneE ]
        -- …and the same selection keeping the tmux WINDOW index the click named
        -- (a session row names none).  The tab to bring up is the leksah window
        -- OWNING that tmux window, not the session's first — see 'ownerTabKey'.
        -- EXPLICIT un-hide: selecting a hidden window (or one of its panes) in
        -- the tree brings it back — not left to the current-window inference
        -- of 'unhideWinE', which a window that was already its session's
        -- current one (so selecting it changes nothing in tmux) never trips.
        treeWinSelE = leftmost
          [ selectWinE
          , (\(s, w, _) -> (s, w)) <$> selectPaneE
          , (\(h, sid, _, w) -> (remoteKey h sid, w)) <$> selRemoteWinE
          , (\(h, sid, _, w, _) -> (remoteKey h sid, w)) <$> selRemotePaneE ]
        unhideSelE = attachWithMaybe
          (\hidden sw -> if sw `S.member` hidden then Just sw else Nothing)
          (current hiddenWinsD) treeWinSelE
        selectAnyTermWinE = leftmost
          [ (\s         -> (s, Nothing)) <$> selectTermE
          , (\(s, w)    -> (s, Just w))  <$> selectWinE
          , (\(s, w, _) -> (s, Just w))  <$> selectPaneE ]
        -- Remote host nodes: sessions/windows/panes on another machine's tmux,
        -- rendered in control-mode tabs keyed "ssh://host#session".
        newRemoteE     = fmapMaybe (^? _NewRemoteTerminal) terminalsListE
        toggleStartupE = fmapMaybe (^? _ToggleRemoteStartup) terminalsListE
        wakeHostE      = fmapMaybe (^? _WakeRemoteHost) terminalsListE
        selRemoteE     = fmapMaybe (^? _SelectRemoteTerminal) terminalsListE
        selRemoteWinE  = fmapMaybe (^? _SelectRemoteTerminalWindow) terminalsListE
        selRemotePaneE = fmapMaybe (^? _SelectRemoteTerminalPane) terminalsListE
        -- Clicking the server row brings up that host's one per-server
        -- connection (its default "leksah" session) — keyed "ssh://host".
        selRemoteHostE = fmapMaybe (^? _SelectRemoteHost) terminalsListE
        remoteKey h sid = "ssh://" <> h <> "#" <> sid
    -- (off the frame thread: it is several tmux calls now — the session's
    -- remote viewers' sessions go with it)
    -- (and re-read the tree once it is done: the refresh this event also
    -- triggers can run before the kill has)
    performEvent_ $ ffor closeTermE $ \n -> liftIO . void . forkIO $
        killTerminalSession n >> requestTerminalRefresh
    performEvent_ $ ffor selectWinE  $ \(s, w)    -> do
        wlog wid ("ENTER selectWinE selectTmuxWindow " <> show (s, w))
        liftIO (selectTmuxWindow s w)
        wlog wid "EXIT selectWinE"
    performEvent_ $ ffor selectPaneE $ \(s, w, p) -> do
        wlog wid ("ENTER selectPaneE selectTmuxPane " <> show (s, w, p))
        liftIO (selectTmuxPane s w p)
        wlog wid "EXIT selectPaneE"
    -- A selection made in an auto-hidden side/bottom pane that brings a file or
    -- terminal up in the editor area snaps that pane shut again — even with the
    -- cursor still over it (leksahCollapseAutoHide overrides the hover reveal).
    -- Fires on file opens (workspace tree, Changes, Errors/Grep/Metadata jumps —
    -- everything 'openFileE' carries) and on any terminal-activating selection
    -- (local or remote); management actions
    -- (rename/kill/zoom) deliberately don't, so you stay in the pane.
    let collapseAutoHideE = leftmost
          [ () <$ openFileE
          , () <$ selectAnyTermE, () <$ newTermClickE
          , () <$ selRemoteE, () <$ selRemoteWinE, () <$ selRemotePaneE
          , () <$ selRemoteHostE, () <$ newRemoteE ]
    performEvent_ $ ffor collapseAutoHideE $ \_ ->
        liftJSM . void $ jsg ("window" :: Text) ^. js0 ("leksahCollapseAutoHide" :: Text)
    -- (then re-poll the host: the tree — and with it a hidden window's
    -- un-hide, which keys on the session's current window — must see it)
    performEvent_ $ ffor selRemoteWinE  $ \(h, s, _, w) ->
        liftIO . void . forkIO $ selectRemoteTmuxWindow h s w >> fireRemotePoke ()
    performEvent_ $ ffor selRemotePaneE $ \(h, s, _, w, p) ->
        liftIO . void . forkIO $ selectRemoteTmuxPane h s w p >> fireRemotePoke ()
    -- Remote management actions bubbled from the Terminals tree (the analogues
    -- of the local session/window/pane controls): run the tmux command over ssh
    -- off the reflex thread, then poke the shared host poll so the row updates at
    -- once rather than on the next 10s tick.  Killing a whole session also drops
    -- its tab (closeTabsE below).
    let selRemoteNewWinE = fmapMaybe (^? _NewRemoteTerminalWindow)    terminalsListE
        killRemoteSessE  = fmapMaybe (^? _CloseRemoteTerminal)        terminalsListE
        killRemoteWinE   = fmapMaybe (^? _KillRemoteTerminalWindow)   terminalsListE
        killRemotePaneE  = fmapMaybe (^? _KillRemoteTerminalPane)     terminalsListE
        zoomRemotePaneE  = fmapMaybe (^? _ZoomRemoteTerminalPane)     terminalsListE
        breakRemotePaneE = fmapMaybe (^? _BreakRemoteTerminalPane)    terminalsListE
        renRemoteSessE   = fmapMaybe (^? _RenameRemoteTerminalSession) terminalsListE
        renRemoteWinE    = fmapMaybe (^? _RenameRemoteTerminalWindow) terminalsListE
        remoteAct io     = liftIO . void . forkIO $ io >> fireRemotePoke ()
    -- "Wake on LAN" on a server's menu: wake it (then re-poll its tree, so it
    -- stops reading "(unreachable)"); not set up yet → the Add Server dialog,
    -- whose Wake-on-LAN section does that.
    performEvent_ $ ffor wakeHostE $ \h -> liftIO . void . forkIO $
        wakeFor h >>= \case
          Nothing -> requestAddServer
          Just w  -> wakeAndWait w >> fireRemotePoke ()
    -- "Open at Startup" on a server's menu: toggle it in the remote settings
    -- (persisted at once, like every settings change).
    performEvent_ $ ffor toggleStartupE $ \h -> liftIO . void . forkIO . withApp $ \app -> do
        cfg <- currentConfig (appConfig app)
        let rc = cfgRemote cfg
            st = rcStartup rc
        saveConfig (appConfig app) cfg
          { cfgRemote = rc { rcStartup = if h `elem` st then filter (/= h) st else st <> [h] } }
    performEvent_ $ ffor selRemoteNewWinE $ \(h, s)        -> remoteAct (newRemoteTmuxWindow h s)
    performEvent_ $ ffor killRemoteSessE  $ \(h, s, _)     -> remoteAct (killRemoteTmuxSession h s)
    performEvent_ $ ffor killRemoteWinE   $ \(h, s, w)     -> remoteAct (killRemoteTmuxWindow h s w)
    performEvent_ $ ffor killRemotePaneE  $ \(h, s, w, p)  -> remoteAct (killRemoteTmuxPane h s w p)
    performEvent_ $ ffor zoomRemotePaneE  $ \(h, s, w, p)  -> remoteAct (zoomRemoteTmuxPane h s w p)
    performEvent_ $ ffor breakRemotePaneE $ \(h, s, w, p)  -> remoteAct (breakRemoteTmuxPane h s w p)
    performEvent_ $ ffor renRemoteSessE   $ \(h, s, nm)    -> remoteAct (renameRemoteTmuxSession h s nm)
    performEvent_ $ ffor renRemoteWinE    $ \(h, s, w, nm) -> remoteAct (renameRemoteTmuxWindow h s w nm)
    -- "+" on a remote host: create a session there, then open its tab.
    remoteNewSidE <- performEvent $ ffor newRemoteE $ \h ->
        liftIO $ fmap (remoteKey h) <$> createRemoteSession h
    -- The tab to bring up for a tree selection: an already-open tab for the
    -- same session under EITHER identity — its id ($3) or its current name
    -- (a cc-connect HOST#NAME tab) — else a fresh id-keyed tab.  Without
    -- the match, clicking the tree opened a second tab for a session that
    -- was already open under its name.
    let resolveRemoteKey rt h sid nm =
          case [ n | (_, TerminalKey n) <- rt
                   , Just (h', t) <- [remoteTabHostTarget n]
                   , h' == h, t == sid || t == nm ] of
            (n : _) -> n
            []      -> remoteKey h sid
        -- The server row's tab: the host's default "leksah" session, which a
        -- bare "ssh://host" tab attaches (see remoteTabHostTarget) and the
        -- tree also lists as an ordinary session ("ssh://host#$0").  Resolve
        -- it like a session select — any tab already open for it, under its
        -- id, its name or the bare key — so a server-row click never opens a
        -- second tab (and flipper entry) for the same panes.  Only when
        -- nothing is open does it make the bare per-server tab.
        resolveHostKey rt trees h =
          case [ sid | Just (_, ss) <- [M.lookup h trees]
                     , (sid, (nm, _)) <- M.toList ss, nm == "leksah" ] of
            (sid : _) -> resolveRemoteKey rt h sid "leksah"
            [] -> case [ n | (_, TerminalKey n) <- rt
                           , Just (h', "leksah") <- [remoteTabHostTarget n]
                           , h' == h ] of
                    (n : _) -> n
                    []      -> "ssh://" <> h
        remoteOpenKeyE = leftmost
          [ fmapMaybe id remoteNewSidE
            -- Server row → the per-server tab (its default "leksah" session).
          , attachWith (\(rt, trees) h -> resolveHostKey rt trees h)
                       ((,) <$> current recentTabs <*> current hostTreesD) selRemoteHostE
          , attachWith (\rt (h, sid, nm) -> resolveRemoteKey rt h sid nm)
                       (current recentTabs) selRemoteE
          -- A WINDOW (or pane) select brings up the leksah window that shows
          -- that window — a session can back several (one per tmux window,
          -- or a restored hidden window adopted into its own) — falling back
          -- to the session's.
          , attachWith (\(rt, lws, tree) (h, sid, nm, w) ->
                          let key = resolveRemoteKey rt h sid nm
                          in fromMaybe key (paneOwnerLw lws tree key w))
                       ((,,) <$> current recentTabs <*> current leksahWindowsD' <*> current allTreeD)
                       selRemoteWinE
          , attachWith (\(rt, lws, tree) (h, sid, nm, w, _) ->
                          let key = resolveRemoteKey rt h sid nm
                          in fromMaybe key (paneOwnerLw lws tree key w))
                       ((,,) <$> current recentTabs <*> current leksahWindowsD' <*> current allTreeD)
                       selRemotePaneE ]
        -- Selecting a terminal in the Terminals tree (session / window / pane,
        -- local or remote) is a precise, leksah-issued choice, so float that
        -- terminal to the flipper MRU front — the tree-select path otherwise
        -- brings the tab up without touching recency (see 'treeSelFlipE' in
        -- 'localFlipBumpE').  Resolve each selection to its FlipPane via the tree
        -- (exact pane when given, else the window's / session's active-or-first
        -- pane); remote selects resolve the open tab key with resolveRemoteKey.
        treeRtB = (,) <$> current allTreeD <*> current recentTabs
        treeSelFlipE = fmapMaybe id $ leftmost
          [ attachWith (\tr s       -> flipForSel s Nothing  Nothing  tr) (current allTreeD) selectTermE
          , attachWith (\tr (s,w)   -> flipForSel s (Just w) Nothing  tr) (current allTreeD) selectWinE
          , attachWith (\tr (s,w,p) -> flipForSel s (Just w) (Just p) tr) (current allTreeD) selectPaneE
          , attachWith (\((tr,rt),trees) h     -> flipForSel (resolveHostKey rt trees h) Nothing  Nothing  tr)
                       ((,) <$> treeRtB <*> current hostTreesD) selRemoteHostE
          , attachWith (\(tr,rt) (h,sid,nm)     -> flipForSel (resolveRemoteKey rt h sid nm) Nothing  Nothing  tr) treeRtB selRemoteE
          , attachWith (\(tr,rt) (h,sid,nm,w)   -> flipForSel (resolveRemoteKey rt h sid nm) (Just w) Nothing  tr) treeRtB selRemoteWinE
          , attachWith (\(tr,rt) (h,sid,nm,w,p) -> flipForSel (resolveRemoteKey rt h sid nm) (Just w) (Just p) tr) treeRtB selRemotePaneE ]
    -- Restore the saved web session (open files, open terminals, visible tabs)
    -- together with the tmux sessions left over from a previous run, in one read
    -- so the two can't race.
    restorePb <- getPostBuild
    -- Only the original window (WindowId 0) restores the saved session; a New
    -- Window (WindowId 1+) starts empty.  Otherwise every new network's
    -- PostBuild would re-run the restore and 'moveTabTo' every saved editor into
    -- the just-created window.  (Step 8 generalises this to per-window restore.)
    -- v4 multi-window restore: this window's wide0 tabs + its side/bottom
    -- visibility are SEEDED into the shared per-window state ('_webWindows') by
    -- 'newIDE' before any network attaches, so the tab grid renders them
    -- directly (editors instantiate via 'makeEditor' on render) — there is no
    -- reopen event for wide0.  Reading the session here only supplies the bits
    -- that aren't per-window shared state: openFileKeysD seeding, the shared
    -- side/bottom visible tab, the recent-files menu, and the tmux id list.
    restoreE <- performEvent $ ffor restorePb $ \_ -> do
                  wlog wid "ENTER restore (readWebSession + listTerminalSessions)"
                  r <- liftIO $ (,) <$> readWebSession <*> listTerminalSessions
                  wlog wid "EXIT restore"
                  return r
    -- Session-restore normalization: one consolidation sweep once the
    -- restored windows and the first reconcile have settled, so layouts
    -- from before the invariant (adjacent same-font tmux windows) converge
    -- to it.  Idempotent + globally locked: several OS windows firing this
    -- is harmless.
    consolidateRestoreE <- delay 5 restorePb
    performEvent_ $ ffor consolidateRestoreE $ \_ ->
        liftIO . void . forkIO $ consolidateAll
    let existingIdsE = snd <$> restoreE
        -- Editor keys of THIS window's seeded wide0 seed openFileKeysD so the
        -- editor event routing knows about the restored files (they don't flow
        -- through openFileE').
        restoreFileKeysE = fmapMaybe
          (\ww -> case [ EditorKey f | EditorKey f <- _wwWide0 ww ] of
                    [] -> Nothing
                    ks -> Just (S.fromList ks))
          (tag (current myWinD) restorePb)
        -- Which shared side/bottom tab is visible (the wide0 shown tab is the
        -- per-window '_wwActive', seeded separately).
        -- A saved selection of a tab that is no longer there would leave its area
        -- blank, so Metadata is dropped from it while the pref is off (a session
        -- saved with it selected is the normal case for anyone who had it open
        -- before the pref existed).
        restoreVisibleE = attachWithMaybe
          (\metaOn (ms, _) -> case ms of
             Just s | vis <- [ av | av@(_, k) <- wsVisible s
                                  , metaOn || k /= MetadataKey ]
                    , not (null vis) -> Just (M.fromList vis)
             _ -> Nothing)
          (current metaOnD) restoreE
        -- The saved recent-files list (for the Open Recent menu).
        restoreRecentFilesE = fmapMaybe (\(ms, _) -> ms >>= wsRecentFiles) restoreE
        restoreProjectRecentsE =
            fmapMaybe (\(ms, _) -> ms >>= wsProjectRecents) restoreE
        -- The flipper MRU seeds from this window's wide0 order (Step 6 makes the
        -- flipper global); no separate saved-order event any more.
        setRecentE = never
    -- "New Terminal": name the session @leksah-<k>@ (k past the highest existing
    -- leksah-N), create it up front, and key the new tab by the session id tmux
    -- assigns.  Falls back to the name as the key if tmux is unavailable.
    nameCounterD <- foldDyn ($) (0 :: Int) $ leftmost
      [ const . maxLeksahNum <$> existingIdsE
      , (\() k -> k + 1) <$> newTermClickE ]
    let newNameE = attachWith (\k () -> "leksah-" <> T.pack (show (k + 1))) (current nameCounterD) newTermClickE
    newTermE <- performEvent $ ffor newNameE $ \nm -> liftIO $ do
      mids <- createTerminalSession nm
      -- Mint the leksah window EAGERLY so the tab (via termTabKey) opens at
      -- once rather than waiting for the reconcile's stray adoption.  KEEP its
      -- id: the tab has to be opened and activated by THAT key, because
      -- resolving the session id through 'leksahWindowsD'' (what 'openInWide0'
      -- does) still answers Nothing here — this very mint has not reached that
      -- Dynamic yet, since it travels via the shared MVar and a resync.  That
      -- is why a new terminal used to appear (put there later by the
      -- reconcile's tab sync) without ever becoming the active pane.
      mlw <- case mids of
        Just (sid, wid') ->
          mintLeksahWindow (Just sid) (PaneContent (PaneTmux wid') Nothing)
        Nothing -> return Nothing
      return (maybe nm fst mids, mlw)
    let newTermIdE = fst <$> newTermE
        -- The freshly minted leksah window, when there is one: opened (and so
        -- activated) by its own key in 'openTabsE', and handed the keyboard
        -- below.
        newTermLwE = fmapMaybe snd newTermE
    -- External-editor opens (when the "External editor command" pref is set):
    -- run e.g. `vim +<line> <file>` as a window in the shared @leksah-editor@
    -- session (file per window-tab); returns that session's id.  Routed exactly
    -- like a new terminal below.
    editTermSidE <- fmapMaybe id <$> performEvent
      (ffor (attach (current prefsD) (leftmost [openExternalE, nativeOpenExtE])) $ \(p, (file, line)) ->
         liftIO $ openFileInEditor file (takeFileName file)
           (words (T.unpack (externalEditorCmd p)) ++ ["+" <> show line, file]))
    let newOrEditTermE = leftmost [newTermIdE, editTermSidE]
    -- Once the new session/window exists, poll the tree and float its active pane
    -- to the MRU front (see newTermPolledE above) so Ctrl-` lists it on top.
    performEvent_ $ ffor newOrEditTermE $ \sid -> liftIO $ do
      tree <- listTerminalTree
      fireNewTermPolled
        (tree, maybe (FlipTab (TerminalKey sid))
                     (\(w, p) -> FlipPane sid w p) (activePaneOfSession sid tree))
    -- …and hand it the keyboard, so it is the ACTIVE pane and not merely the
    -- shown tab.  Keyed by the leksah window (as the tree-launched repl below
    -- explains: with several windows on one session the lw key reaches THIS
    -- one), and sticky — the widget is still mounting, and picks the request up
    -- when it registers its focus callback.
    performEvent_ $ ffor newTermLwE $ liftIO . focusTerminalPane
    -- A repl launched from the workspace tree (termRequestE) has already selected
    -- its window in tmux; treat it exactly like a freshly-created terminal so its
    -- (now-current) active pane floats to the MRU front and the pane takes keyboard
    -- focus — i.e. it becomes THE active pane, not wherever the tree poll lands it.
    -- The payload is either a tmux session id (Terminals-tree paths) or a
    -- LEKSAH-WINDOW id (the session-per-open / leaf-open paths): the MRU bump
    -- and the focus registry are keyed by session, so an lw id must resolve to
    -- its backing session — and its OWN focused window, not whichever window
    -- tmux says is active on the session (another lw's, when they share one).
    -- (Remote "ssh://" requests use their own remote-tree machinery.)
    let localTermRequestE = ffilter (not . ("ssh://" `T.isPrefixOf`)) termRequestE
        lwSessionOf lws n = fromMaybe n (M.lookup n lws >>= lwSession)
    performEvent_ $ ffor (attach (current leksahWindowsD') localTermRequestE) $
      \(lws, n) -> liftIO $ do
        tree <- listTerminalTree
        let sid = lwSessionOf lws n
            bump = case M.lookup n lws of
              Just lw
                | Just win <- lwFocusedWindow tree lw
                , (p:_)    <- filter tpActive (twPanes win) ++ twPanes win
                            -> FlipPane sid (twIndex win) (tpIndex p)
                | otherwise -> FlipTab (LeksahWinKey n)
              Nothing -> maybe (FlipTab (fromMaybe (TerminalKey n) (termTabKey lws n)))
                               (\(w, p) -> FlipPane sid w p)
                               (activePaneOfSession sid tree)
        fireNewTermPolled (tree, bump)
        -- Focus by the LEKSAH-WINDOW id when we have one: with several
        -- windows sharing a session, the session key reaches whichever
        -- widget registered last — the lw key reaches THIS window's.
        focusTerminalPane (if n `M.member` lws then n else sid)
    -- Clicking a row in the Terminals tree (a session/window/pane, local or
    -- remote) must hand the keyboard to the terminal too, not just bring its tab
    -- up.  The tab-selected path focuses only when the *shown* tab actually
    -- changes, so clicking the already-shown session — or another window/pane
    -- within it — switches tmux but leaves the keyboard on the tree.  Fire the
    -- terminal's explicit focus request (past the "did we already own the
    -- keyboard" gate, exactly like a workspace repl launch).  One call is
    -- enough: requests are STICKY — a widget that hasn't registered its focus
    -- callback yet (a fresh ssh tab whose control client is still coming up)
    -- receives the request the moment it registers (see
    -- 'IDE.Web.TerminalInput.focusTerminalPane'), and the remote widget's own
    -- 'forcedFocusE' retry then waits for the panes to actually appear.
    -- A remote tree click goes through the request bridge, like cc-connect, so
    -- it reaches the window bound to that session or mints one
    -- ('openRemoteSession' above).
    -- (only when no window shows it yet — 'openInWide0' in openTabsE brings
    -- an existing one up directly, without the request round trip)
    performEvent_ $ ffor (attachWithMaybe
            (\lws k -> if isNothing (termTabKey lws k) then Just k else Nothing)
            (current leksahWindowsD') remoteOpenKeyE) $ liftIO . requestLocalTerm
    let treeSelectKeyE = leftmost [ selectAnyTermE, remoteOpenKeyE ]
    performEvent_ $ ffor treeSelectKeyE $ liftIO . focusTerminalPane
    -- Bells rung in a terminal's *viewed* (current) window: tmux's alert-bell
    -- hook skips those, so terminalWidget catches them (xterm onBell) and bubbles
    -- TerminalBell up through tabE.  Collect the session id(s) that just belled.
    let termSessionsBy f = ffilter (not . null) $ attachWith
          (\lws m -> [ s | (k, dm) <- M.toList m
                         , Just s <- [tabSessionOf lws k]
                         , Just (Identity e) <- [DM.lookup TerminalTab dm]
                         , f e ])
          (current leksahWindowsD') tabE
        -- Bells by TAB (and the pane that rang, when known), not by session:
        -- every agent's tab is on the one Agents session, so a session says
        -- neither whose bell it was nor which tab to badge.
        bellTabsE = ffilter (not . null) $ ffor tabE $ \m ->
          [ (k, mp) | (k, dm) <- M.toList m
                    , Just (Identity (TerminalBell mp)) <- [DM.lookup TerminalTab dm] ]
        -- A control-mode tab saw a window created/closed: refresh the trees
        -- now instead of on the next 2s (local) / 10s (ssh) poll.
        treeChangedTabsE = termSessionsBy
          (\case TerminalTreeChanged -> True; _ -> False)
        treeChangedKeysE = ffilter (not . null) $ ffor tabE $ \m ->
          [ k | (k, dm) <- M.toList m
              , Just (Identity TerminalTreeChanged) <- [DM.lookup TerminalTab dm] ]
        -- A terminal whose attached tmux client exited (the session ended, e.g.
        -- `exit` in its last window): close its tab so it doesn't linger showing
        -- "[exited]".  Event-driven off tabE — the same safe feedback path as
        -- closeTermE (NOT derived from recentTabs/paneTreeD, which cycles).
        -- EXCEPT a leksah-window tab that still holds native VIEW panes (an
        -- editor whose ⌘D terminal was exited): closing it would yank the
        -- user to another tab, only for the reconcile to resurrect this one a
        -- beat later.  The window heals in place instead — the reconcile
        -- unbinds the dead session, the tab swaps back to the sessionless
        -- renderer, and the focus reconciler puts the keyboard in the
        -- surviving view leaf.
        exitedRawE = ffilter (not . null) $ ffor tabE $ \m ->
          [ k | (k, dm) <- M.toList m
              , Just (Identity TerminalExited) <- [DM.lookup TerminalTab dm] ]
        exitedTermE = ffilter (not . null) $ attachWith
          (\lws ks ->
            [ k | k <- ks
                , case k of
                    LeksahWinKey n -> case M.lookup n lws of
                      Just lw -> null [ () | pc <- M.elems (lwPanes lw)
                                           , PaneView _ <- [pcKind pc] ]
                      Nothing -> True
                    _ -> True ])
          (current leksahWindowsD') exitedRawE
        -- A session whose *displayed* window just closed: rather than follow
        -- tmux's default replacement, activate the ⌘1 button (see handler by the
        -- ⌘-number navigation).  Only meaningful for the session shown in wide0.
        activeWinClosedSessE = termSessionsBy
          (\case TerminalActiveWinClosed -> True; _ -> False)
    -- Only raise attention for a bell you weren't already looking at.  You ARE
    -- looking at it only when it's the active tab AND this OS window currently
    -- has focus — so a bell while leksah is unfocused / in the background (the
    -- usual Claude Code "needs input" case: you've switched to another app, the
    -- terminal is still the active tab) DOES ping.  Reads document.hasFocus() per
    -- bell, hence performEvent rather than a pure gate.
    -- Each away bell: (tab, the pane that rang if known, the tab's session).
    bellAwayRawE <- performEvent $ ffor
        (attach ((,) <$> current activePaneD <*> current leksahWindowsD')
                bellTabsE) $ \((active, lws), bs) -> do
        foc <- liftJSM $ valToBool =<< eval ("document.hasFocus()" :: Text)
        let away = [ (k, mp, tabSessionOf lws k)
                   | (k, mp) <- bs, not (foc && active == Just k) ]
        wlog wid ("bell caught=" <> show bs <> " active=" <> show active
                  <> " focus=" <> show foc <> " ping=" <> show away)
        return away
    let bellAwayE = ffilter (not . null) bellAwayRawE
    -- Which TABS want attention (a viewed-window bell): set on bellAwayE,
    -- cleared when the tab becomes the active pane (you focused it), and
    -- pruned to still-live tabs.  Drives the 🔔 badge on the tab.  By tab, not
    -- by session: the agents share the Agents session, and one agent's bell
    -- must neither badge nor be cleared by another agent's tab.
    attentionTabsD <- foldDyn ($) S.empty $ leftmost
      [ (\bs s -> foldr (\(k, _, _) -> S.insert k) s bs) <$> bellAwayE
      , (\mk s -> maybe s (`S.delete` s) mk) <$> updated activePaneD
      , (\(lws, tree) s -> S.filter (liveBellTab lws tree) s)
          <$> attach (current leksahWindowsD') (updated paneTreeD) ]
    -- …and the sessions holding such a tab: the Terminals tree's session
    -- rows and the session-keyed (remote) tabs badge from this.
    let attentionD = (\lws att -> S.fromList (mapMaybe (tabSessionOf lws) (S.toList att)))
                       <$> leksahWindowsD' <*> attentionTabsD
        liveBellTab lws tree k = case k of
          LeksahWinKey n -> M.member n lws
          _              -> maybe False (`M.member` tree) (tabSessionOf lws k)
    -- Desktop notification for those bells (tmux's hook won't fire for a viewed
    -- window), via the same osascript notify script — aimed at the pane that
    -- rang when it is a local one (its window is named after its agent), else
    -- at the session's current window.
    performEvent_ $ ffor bellAwayE $ \bs -> liftIO $
      forM_ bs $ \(_, mp, ms) -> case (mp, ms) of
        (Just p, Just s) | not ("ssh://" `T.isPrefixOf` s) -> notifyTerminalBell p
        (_, Just s)                                        -> notifyTerminalBell s
        _                                                  -> return ()
    -- ...and, after the ping, SPEAK the belling terminal's location so you know
    -- which window/pane wants you without looking.  Location comes from the same
    -- pane-tree poll; multiple simultaneous bells are joined into one utterance.
    let bellAnnounceE = ffilter (not . null) $ attachWith
          (\tree bs -> [ p | (_, mp, Just n) <- bs, Just p <- [bellLocation n mp tree] ])
          (current allTreeD) bellAwayE
    performEvent_ $ ffor bellAnnounceE $ \phrases ->
        liftJSM . void $ jsg ("window" :: Text)
          ^. js1 ("leksahTermBell" :: Text) (T.intercalate ". " phrases)
    -- Session id -> current name, from the flipper's pane-tree poll; labels
    -- terminal tabs (a rename shows up on the next poll).
    let terminalNamesD = fmap fst <$> paneTreeD
        -- Same, but with the session's alert badge appended (🔔/●/○), so the
        -- editor-area tab heading surfaces attention just like the Terminals-tree
        -- row does.  A leksah-tracked attention (viewed-window bell) forces 🔔;
        -- otherwise the badge comes from tmux's window flags (background windows).
        -- Only the tab labels use this; the raw names feed everything else.
        terminalTabLabelsD = (\tree att ->
             M.mapWithKey (\sid (nm, ws) ->
                 nm <> (if sid `S.member` att then " \128276" else sessionAlert ws)) tree)
             <$> paneTreeD <*> attentionD
    -- The terminal SESSION currently shown in the editor area (for
    -- highlighting in the Terminals list and C-b routing): a leksah window's
    -- backing session, or a remote tab's ssh:// key.
    activeTermD <- holdUniqDyn $ (\vis i -> case M.lookup "wide0" vis of
                                              Just (TerminalKey n)   -> Just n
                                              Just (LeksahWinKey n)  ->
                                                M.lookup (focusedLwOf (i ^. leksahWindows) n)
                                                         (i ^. leksahWindows) >>= lwSession
                                              _                      -> Nothing)
                     <$> visibleTabsD <*> ide
    -- Publish the active terminal so the Tmux menu can send C-b sequences to it.
    -- ALL of these native-gate publications (active terminal, convertible,
    -- ⌘D view-split override) must also push their INITIAL value: `updated`
    -- alone misses a value already in place when the network builds (a tab
    -- restored active at boot never changes, so no event ever fires).  A
    -- plain postBuild push suffices — a notifier registered later syncs
    -- itself from the refs ('setActiveTerminalNotifier' /
    -- 'setSplitActiveNotifier' replay the current state at registration).
    gatePb <- getPostBuild
    -- The process-wide gates follow the KEY window only ('windowKeyD'): the
    -- one the native menus, C-b chords and ⌘D act on.  Every window used to
    -- publish, so the last to change tab won — a phone dropping a tab it had
    -- just given away left the Mac's Tmux menu greyed out (or aimed at the
    -- wrong terminal) though the Mac showed one.  A window publishes while it
    -- is key, and republishes its current state the moment it BECOMES key
    -- (promptly: in that same frame its own state may change too).
    let keyPub :: forall a . Dynamic t a -> Event t a
        keyPub d = leftmost
          [ tagPromptlyDyn d (ffilter id (updated windowKeyD))
          , gate (current windowKeyD) (updated d)
          , gate (current windowKeyD) (tag (current d) gatePb) ]
    performEvent_ $ liftIO . setActiveTerminal <$> keyPub activeTermD
    -- …and every window, per OS window, for focus decisions
    -- ('isActiveTerminal'): a terminal arriving in a window that is not key
    -- (yet) must still be able to take that window's keyboard.
    performEvent_ $ ffor (leftmost [updated activeTermD, tag (current activeTermD) gatePb]) $
      \mb -> liftIO $ let WindowId me = wid in setWindowActiveTerminal me mb
    -- …and whether the active tab, though not a terminal, can CONVERT to a
    -- tmux pane (⌘D): any editor/git-log tab qualifies — the conversion
    -- pipeline ensures the backing pane on demand, so no registry race here.
    activeConvD <- holdUniqDyn $ (\vis i -> case M.lookup "wide0" vis of
            Just k@(EditorKey _) -> Just k
            Just k@GitLogKey{}   -> Just k
            Just k@ReviewKey{}   -> Just k
            Just k@BrowserKey{}  -> Just k
            -- A leksah window whose FOCUSED pane is a native view: ⌘D splits a
            -- terminal in beside it (the activeViewSplitRef override below runs
            -- before the tab-conversion fallback ever consults this key), but
            -- the native Split items' enablement gate needs to know — a
            -- sessionless views-only window has no active terminal either, so
            -- without this the ⌘D key equivalent is simply disabled.
            Just (LeksahWinKey n) -> do
                lw <- M.lookup (focusedLwOf (i ^. leksahWindows) n) (i ^. leksahWindows)
                l  <- lwFocused lw
                pc <- M.lookup l (lwPanes lw)
                case pcKind pc of
                  PaneView vk -> Just vk
                  _           -> Nothing
            _ -> Nothing) <$> visibleTabsD <*> ide
    performEvent_ $ liftIO . setActiveConvertible <$> keyPub activeConvD
    -- ⌘D override: while the active leksah window's FOCUSED pane is a native
    -- VIEW, ⌘D opens a terminal in the view's directory as a new native
    -- sibling pane (creating + binding a session when the window has none —
    -- the tab widget rebuilds then, so a dirty editor view is saved first)
    -- instead of splitting a tmux pane.
    viewSplitD <- holdUniqDyn $
        (\i mk -> do
            k  <- mk
            n  <- case k of LeksahWinKey n' -> Just (focusedLwOf (i ^. leksahWindows) n')
                            _               -> Nothing
            lw <- M.lookup n (i ^. leksahWindows)
            l  <- lwFocused lw
            pc <- M.lookup l (lwPanes lw)
            case pcKind pc of
              PaneTmux w  -> Just (Right w)
              -- (only past 'focusedLwOf''s depth limit)
              PaneNested _ -> Nothing
              PaneView vk -> do
                dir <- case vk of
                  EditorKey f   -> Just (takeDirectory f)
                  GitLogKey d _ -> Just d
                  ReviewKey d   -> Just d
                  BrowserKey _  -> Just "."   -- no directory of its own: leksah's cwd
                  _             -> Nothing
                return (Left (n, lwSession lw, dir)))
        <$> ide <*> activePaneD
    performEvent_ $ ffor (keyPub viewSplitD)
        $ \mb -> liftIO $ do
      -- ⌘D / C-b % on a tmux pane target the FOCUSED pane's window.
      setActiveSplitWindow (mb >>= either (const Nothing) Just)
#if defined(ghcjs_HOST_OS)
      -- Browser demo: there is no shell to open beside the view, so ⌘D splits
      -- with the next demo source file that isn't already showing in this
      -- window — the pane splitting the demo exists to show, with the only
      -- content the demo has.  When they are all up it does nothing (rather
      -- than stack duplicates).
      setActiveViewSplit $ (mb >>= either Just (const Nothing))
        <&> \(lwi, _, _) horiz -> void . forkIO $ do
          files <- demoSplitCandidates
          modifyLeksahWindow lwi $ \lw ->
            let shown = [ k | PaneContent (PaneView k) _ <- M.elems (lwPanes lw) ]
                fresh = [ EditorKey f | f <- files, EditorKey f `notElem` shown ]
            in case (fresh, lwFocused lw) of
                 (k:_, Just l) ->
                   snd (splitLeaf l (if horiz then SplitH else SplitV) True
                          (PaneContent (PaneView k) Nothing) lw)
                 _ -> lw
#else
      setActiveViewSplit $ (mb >>= either Just (const Nothing))
        <&> \(lwi, msess, dir0) horiz ->
          void . forkIO $ do
            let dir = dropTrailingPathSeparator dir0
            -- Blocks until the (possibly dirty) editor's write settled —
            -- acked by the editor itself, no guessed sleep.
            requestSaveActiveFileWait
            cmd <- shellCommandForDir dir
            let mkey = Just (T.pack dir <> "#shell")
            case msess of
              Just sid -> newWindowInSession sid dir mkey cmd True
                >>= mapM_ (\w ->
                  fireLeafOpen (lwi, PaneContent (PaneTmux w) Nothing, not horiz))
              Nothing -> do
                name <- freshSessionName (sessionBase dir)
                newSessionWindow name dir mkey cmd True
                  >>= mapM_ (\(sid, w, _) -> do
                    bindLwSession lwi sid
                    fireLeafOpen (lwi, PaneContent (PaneTmux w) Nothing, not horiz))
#endif
    -- The ⌘` flipper hint's target: the one-press destination is the second
    -- entry of the MRU flip list (index 0 is the current pane).  Resolve it to
    -- an on-screen pane %id or a tab button and publish to hintsJs.
    hintTargetD <- holdUniqDyn $
        (\owner front tree items -> (snd <$> listToMaybe (drop 1 items)) >>= hintTarget owner front tree)
          <$> ownerOfD <*> activeWide0KeyD <*> allTreeD <*> flipLiveD
    hintTargetPb <- getPostBuild
    performEvent_ $ ffor (leftmost [updated hintTargetD, tag (current hintTargetD) hintTargetPb]) $ \mt ->
        liftJSM . void $ do
            let (kind, val) = case mt of
                  Just (Left pid)   -> ("pane" :: Text, pid)
                  Just (Right bkey) -> ("button", bkey)
                  Nothing           -> ("", "" :: Text)
            jsg ("window" :: Text) ^. js2 ("leksahSetFlipTarget" :: Text) kind val
    -- While the flipper is open, highlight its LIVE selection (updates as ⌘` is
    -- tapped): the active-pane shadow on the selected pane (if on-screen) and the
    -- hover colour on its tab button.  An empty tab key means the flipper closed
    -- (revert the shadow to following focus, drop the tint).
    flipSelPubD <- holdUniqDyn $
        (\vis owner front tree msel -> case (vis, msel) of
            (True, Just (_, fi)) -> flipSelHighlight owner front tree fi
            _                    -> (Nothing, ""))
          <$> flipperVisibleD <*> ownerOfD <*> activeWide0KeyD <*> allTreeD <*> flipperSelD
    performEvent_ $ ffor (updated flipSelPubD) $ \(mpane, tabKey) ->
        liftJSM . void $ jsg ("window" :: Text)
            ^. js2 ("leksahSetFlipSel" :: Text) (fromMaybe "" mpane) tabKey
    -- The wide0 tab buttons in bar order (MRU-first, deduped by identity so a
    -- multi-pane terminal window is one button); the head is the active (shown)
    -- wide0 tab.  ⌘-navigation and the ⌘-held badges both index this.  flipLiveD
    -- also carries panes of tmux sessions that AREN'T open as tabs (so the
    -- flipper can reach them) and windows that just closed but linger in the
    -- MRU — neither renders a button, so filter to identities that do: an open
    -- tab, and for a terminal window one still present in the tree.  Otherwise a
    -- phantom would consume a ⌘-number (the badges would start at ⌘2, etc.).
    orderedButtonsD <- holdUniqDyn $ (\rt tree lws flip' ->
            let openKeys = S.fromList [ k | (_, k) <- rt ]
                winsOf s = maybe [] (map twIndex . snd) (M.lookup s tree)
                -- A session's button is "open" when any of its leksah
                -- windows is an open tab (or its remote TerminalKey tab is).
                sessionOpen s = TerminalKey s `S.member` openKeys
                  || any (\(i, lw) -> lwSession lw == Just s
                                      && LeksahWinKey i `S.member` openKeys)
                         (M.toAscList lws)
                keep (Left (s, w))            = sessionOpen s && w `elem` winsOf s
                keep (Right (TerminalKey s))  = sessionOpen s
                keep (Right k)                = k `S.member` openKeys
            in filter (keep . fst)
                 (dedupButtons (paneOwnerLw lws tree) (filter ((== "wide0") . fst) flip')))
        <$> recentTabs <*> allTreeD <*> leksahWindowsD' <*> flipLiveD
    -- Panes of the active wide0 window (0 unless it's a terminal): when ≥2, they
    -- take ⌘1…⌘P and the other-window shortcuts start at ⌘(P+1).
    activeWinPaneCountD <- holdUniqDyn $ (\buttons lws tree -> case buttons of
            -- A leksah-window tab: the ⌘-numbered panes are those of ITS
            -- focused tmux window (the leaf the keyboard is in).
            (Right (LeksahWinKey i) : _) -> fromMaybe 0 $ do
                lw  <- M.lookup i lws
                win <- lwFocusedWindow tree lw
                pure (length (twPanes win))
            -- A remote session tile: its tmux-ACTIVE window's panes.
            (Right (TerminalKey s) : _) -> case M.lookup s tree of
                Just (_, wins) -> maybe 0 (length . twPanes) (find twActive wins)
                Nothing        -> 0
            _                 -> 0)
        <$> (map fst <$> orderedButtonsD) <*> leksahWindowsD' <*> allTreeD
    -- ⌘-held navigation badge per non-active wide0 button: the j-th non-active
    -- button (1-based, left→right) shows ⌘(offset+j), where offset = P panes of
    -- the active window (0 when <2).  Capped at 9.
    let badgeNumsD = (\pc buttons ->
            let offset = if pc >= 2 then pc else 0
            in M.fromList [ (i, offset + j)
                          | ((i, _), j) <- zip (drop 1 buttons) [1 :: Int ..]
                          , offset + j <= 9 ])
          <$> activeWinPaneCountD <*> orderedButtonsD
    -- ⌘1…9.  When the active wide0 window is a terminal split into P≥2 panes,
    -- ⌘1…⌘P select those panes (control-mode selector, else tmux pane indexes);
    -- the rest — ⌘(P+1)… (or ⌘1… when the active window isn't split) — switch to
    -- the other wide0 tabs left→right, skipping the active one.
    let numKeyE p = fmapMaybe (\e -> e ^? _KeymapCommand . p) keymapE
    performEvent_ $ ffor (attach ((,,) <$> current activeTermD
                                        <*> current activeWinPaneCountD
                                        <*> current orderedButtonsD)
                                 (numKeyE _CommandSelectSplit)) $
        \((mbT, pc, buttons), n) -> liftIO $
            let offset = if pc >= 2 then pc else 0
            in if pc >= 2 && n <= pc
                 then do
                   ok <- selectSplitActiveTerminal mbT n
                   unless ok $ mapM_ (\tid ->
                       tmuxCmd ["select-pane", "-t", T.unpack tid <> ":." <> show (n - 1)]) mbT
                 else case drop (n - offset) buttons of
                        ((_, fi) : _) -> fireNumFlip fi
                        _             -> return ()
    -- The displayed window closing used to override tmux's replacement pick
    -- with the ⌘1 (MRU) window button.  With one tile per session there is no
    -- per-window button to redirect to: tmux picks its replacement window and
    -- the CC widget's follow-tmux handler activates it in its stack leaf.
    let _unusedActiveWinClosed = activeWinClosedSessE
    -- Tmux pane transparency (macOS): the menu drops a toggle token; drain it to
    -- a reflex event, then toggle the active terminal's active tmux pane in/out
    -- of the holed set.  A timer re-queries each holed pane's tmux cell geometry
    -- and hands it to window.leksahSetHoles, which clips it out of the window as a
    -- see-through, click-through hole (see transparencyJs + leksah-mac-menu.m).
    (toggleTransE, fireToggleTrans) <- newTriggerEvent
    -- Snapping another app's window onto a pane (macOS): the pane is also made
    -- transparent (so the window shows through); the native side captures the
    -- window and tracks it to the pane (see leksah-mac-menu.m).  Two sources: the
    -- menu (toggle the active pane, click-to-pick) and `leksah-cmd open-browser`
    -- (snap a specific pane by pane_id, bind the frontmost window).
    (snapReqE, fireSnapReq) <- newTriggerEvent
    let snapActiveE  = fmapMaybe (\case SnapActive -> Just (); _ -> Nothing) snapReqE
        snapPaneCmdE = fmapMaybe (\case SnapPane p -> Just p;  _ -> Nothing) snapReqE
        unsnapKeyE   = fmapMaybe (\case SnapUnsnap k -> parsePaneKey k; _ -> Nothing) snapReqE
        -- Accessibility-granted flag (published by the native side): the snap only
        -- makes a pane transparent when granted.
        readTrusted = liftJSM $ valToBool =<< jsg ("window" :: Text) ^. js ("__leksahAxTrusted" :: Text)
    let activePaneOf e = performEvent $ ffor (tag (current activeTermD) e) $ \case
            Just tid -> liftIO $ fmap (\pid -> (tid, pid)) <$> activePaneId tid
            Nothing  -> return Nothing
    toggleHoleE <- activePaneOf toggleTransE
    -- Menu snap → active terminal's active pane, with the trusted flag.
    menuSnapE <- fmap (fmapMaybe id) . performEvent $ ffor (tag (current activeTermD) snapActiveE) $ \case
        Just tid -> do
            trusted <- readTrusted
            mpid <- liftIO $ activePaneId tid
            return $ fmap (\pid -> (trusted, (tid, pid))) mpid
        Nothing  -> return Nothing
    -- Command snap → resolve which terminal the pane_id belongs to, with trusted.
    cmdSnapE <- fmap (fmapMaybe id) . performEvent $ ffor snapPaneCmdE $ \paneId -> do
        trusted <- readTrusted
        msession <- liftIO $ sessionOfPane paneId
        return $ fmap (\n -> (trusted, (n, paneId))) msession
    holedTermsD <- foldDyn (\k m -> if M.member k m then M.delete k m else M.insert k () m)
        (mempty :: M.Map (Text, Text) ()) (fmapMaybe id toggleHoleE)
    -- The set of snapped panes (one bound window each).  Menu snap toggles a pane;
    -- command snap adds one; the native Unsnap menu removes one.  Adds only take
    -- effect (make the pane transparent) when Accessibility is granted.
    snappedPanesD <- foldDyn ($) (mempty :: M.Map (Text, Text) ()) $ leftmost
        [ ffor menuSnapE  $ \(trusted, k) m -> if M.member k m then M.delete k m
                                               else if trusted then M.insert k () m else m
        , ffor cmdSnapE   $ \(trusted, k) m -> if trusted then M.insert k () m else m
        , ffor unsnapKeyE $ \k m -> M.delete k m ]
    -- Arm the native window-pick: menu → click-to-pick (only when newly snapping),
    -- command → frontmost.  Each carries the pane key the bound window belongs to.
    -- We arm even when not trusted, which just triggers the Accessibility prompt.
    performEvent_ $ ffor (fmapMaybe id (attachWith (\m (_, k) -> if M.member k m then Nothing else Just (paneKey k)) (current snappedPanesD) menuSnapE)) $ \key ->
        liftJSM . void $ jsg ("window" :: Text) ^. js2 ("leksahArmSnap" :: Text) ("click" :: Text) key
    performEvent_ $ ffor cmdSnapE $ \(_, k) ->
        liftJSM . void $ jsg ("window" :: Text) ^. js2 ("leksahArmSnap" :: Text) ("frontmost" :: Text) (paneKey k)
    -- Publish the full snapped set (regardless of visibility) so the native side
    -- keeps a window bound while its terminal is hidden, unbinding only on unsnap.
    performEvent_ $ ffor (updated snappedPanesD) $ \m ->
        liftJSM . void $ jsg ("window" :: Text) ^. js1 ("leksahSetSnapKeys" :: Text)
            ("[" <> T.intercalate "," [ "\"" <> paneKey k <> "\"" | k <- M.keys m ] <> "]")
    -- The 0.5s geometry poll catches the terminal panes drifting under a native
    -- window move/resize; only run it while some pane is actually holed or
    -- snapped, so an idle window with no transparent panes never wakes.
    holesActiveD <- holdUniqDyn $ (\h s -> not (M.null h) || not (M.null s))
                        <$> holedTermsD <*> snappedPanesD
    holeTick <- switchHold never =<< dyn (ffor holesActiveD $ \active ->
        if active then (() <$) <$> tickLossyFromPostBuildTime 0.5
                  else return never)
    -- Refresh the holes on the tick, when the holed/snapped sets change, and when
    -- the flipper overlay shows/hides (so transparency clears while it's up).
    -- A change to the holed/snapped sets or the visible terminal must refresh
    -- with the NEW value: `tag (current …) (updated …)` samples the value from
    -- BEFORE the update, which re-cut a just-removed hole — and with nothing
    -- holed any more the tick stops, so the stale hole stayed forever.
    let holeStateD = (,,) <$> holedTermsD <*> snappedPanesD <*> activeTermD
        refreshHolesE = leftmost [ updated holeStateD
                                 , tag (current holeStateD)
                                       (leftmost [() <$ holeTick, () <$ updated flipperVisibleD]) ]
    holeGeomE <- performEvent $ ffor refreshHolesE $ \(holed, snapped, mVis) ->
        -- Only cut holes for panes of the *visible* terminal; a hidden terminal's
        -- panes are still laid out (over the visible tab) and would otherwise punch
        -- through it.  Snapped windows of hidden terminals keep their binding (see
        -- leksahSetSnapKeys below) but stay hidden until their terminal is visible.
        liftIO . fmap catMaybes . forM (filter (\(tid, _) -> Just tid == mVis) (nub (M.keys holed ++ M.keys snapped))) $ \(tid, pid) ->
            fmap (\(l, t, w, h) -> (tid, pid, l, t, w, h, M.member (tid, pid) snapped)) <$> paneGeometry tid pid
    -- While the flipper overlay is visible, clear the transparent holes so the
    -- overlay isn't punched see-through where a pane is transparent.
    performEvent_ $ ffor (attach (current flipperVisibleD) holeGeomE) $ \(flipVis, holes) ->
      if flipVis
        then liftJSM . void $ jsg ("window" :: Text) ^. js0 ("leksahClearHoles" :: Text)
        else let holeJson = "[" <> T.intercalate ","
                   [ "{\"term\":" <> T.pack (show tid)
                     <> ",\"pane\":" <> T.pack (show pid)
                     <> ",\"left\":" <> T.pack (show l) <> ",\"top\":" <> T.pack (show t)
                     <> ",\"w\":" <> T.pack (show w) <> ",\"h\":" <> T.pack (show h)
                     <> (if isSnap then ",\"snap\":true,\"key\":\"" <> paneKey (tid, pid) <> "\"" else "") <> "}"
                   | (tid, pid, l, t, w, h, isSnap) <- holes ] <> "]"
             in liftJSM . void $ jsg ("window" :: Text) ^. js1 ("leksahSetHoles" :: Text) holeJson
    -- The source file currently shown in the editor area, highlighted in the
    -- workspace and metadata trees (the "reveal the focused file" cue).
    activeFileD <- holdUniqDyn $ (\vis -> case M.lookup "wide0" vis of
                                            Just (EditorKey f) -> Just f
                                            _                  -> Nothing) <$> visibleTabsD
    -- The file to *reveal* in a tree: the focused file, unless an occurrence of
    -- it is already on-screen in that tree (it can appear more than once).
    -- Checked against the live DOM (per pane) before any expansion happens.
    let mkRevealE sel = performEvent (ffor (updated activeFileD) $ \case
            Nothing -> return Nothing
            Just f -> do
                vis <- liftJSM $ valToBool =<< jsg ("window" :: Text)
                         ^. js2 ("leksahOccurrenceVisible" :: Text) (T.pack f) (sel :: Text)
                return $ if vis then Nothing else Just f)
    revealFileE <- mkRevealE ".workspace"
    -- Workspace-tree find (in Haskell): enumerate all workspace files; on find
    -- next/prev select+reveal the matching file in the tree by feeding it as the
    -- tree's highlight + reveal target (so we reuse the tree's own select/scroll
    -- rather than DOM-searching a virtualized list).
    wsFindPb <- getPostBuild
    pkgDirsD <- holdUniqDyn $
        nub . map pkgDir . (>>= prPackages) . wsProjects <$> cWs ctx
    -- Match what the tree shows: respect the show-hidden / show-ignored toggles
    -- (revealing a file the tree filters out would silently no-op).
    wsShowHiddenD  <- holdUniqDyn $ uiShowHiddenFiles  . cfgUi <$> prefsD
    wsShowIgnoredD <- holdUniqDyn $ uiShowIgnoredFiles . cfgUi <$> prefsD
    enumInputsD <- holdUniqDyn $ (,,) <$> pkgDirsD <*> wsShowHiddenD <*> wsShowIgnoredD
    -- Enumerate OFF the frame thread (remote dirs = ssh round trips), and
    -- re-enumerate remote-project files on RemoteRefresh events (save/build/⟳
    -- — they have no watchers or polling).
    -- The listing is shared by every window ('requestWorkspaceFiles'): this
    -- one is handed each new listing, and asks for one when it is built, when
    -- the inputs change, and on a remote refresh (which lists afresh).
    (wsFilesAnyE, fireWsFiles0) <- newTriggerEvent
    wsSeqRef <- liftIO (newIORef 0)
    let fireWsFiles wf = do
          newer <- atomicModifyIORef' wsSeqRef $ \n -> if wfSeq wf > n then (wfSeq wf, True) else (n, False)
          when newer (fireWsFiles0 wf)
    liftIO $ onCurrentScopeClose =<< subscribeWorkspaceFiles fireWsFiles
    let wsFilesE = attachWithMaybe (\k wf -> if wfKey wf == k then Just wf else Nothing)
                                   (current enumInputsD) wsFilesAnyE
    -- Stamped as the refresh FIRES, before any window's frame runs: every
    -- window then asks for a listing begun after that moment, and the first
    -- one started serves them all.
    (remoteEnumRefreshE, fireRemoteEnumRefresh) <- newTriggerEvent
    _ <- liftIO $ registerRemoteRefresh (\_ -> getCurrentTime >>= fireRemoteEnumRefresh)
    let hasRemoteB = any isRemotePath . (\(dirs, _, _) -> dirs) <$> current enumInputsD
        epoch = posixSecondsToUTCTime 0
    performEvent_ $ ffor (leftmost
            [ (\k -> (("inputs" :: String, Just epoch), k)) <$> updated enumInputsD
            , (\k -> (("build", Nothing), k)) <$> tag (current enumInputsD) wsFindPb
            , attachWith (\k t -> (("remote refresh", Just t), k)) (current enumInputsD)
                         (gate hasRemoteB remoteEnumRefreshE) ]) $
        \((why, mbNotBefore), key) -> liftIO . void . forkIO $ do
            notBefore <- maybe (addUTCTime (negate wsFilesMaxAge) <$> getCurrentTime) return mbNotBefore
            requestWorkspaceFiles ("[" <> show wid <> "] (" <> why <> ")") notBefore key fireWsFiles
    workspaceFilesD <- holdUniqDyn =<< holdDyn [] (wfFiles <$> wsFilesE)
    -- The terminal link provider ('termLinksJs') gets an OUTLINE of the
    -- project files (each root, two levels down, the extensions in use:
    -- 'linkOutline'), and asks here about the paths it cannot settle from it
    -- ('resolveLinkToken', against the full list).  The full list was ~14,000
    -- paths (a jsaddle command each, until it went as one string), and a
    -- phone was sent it on every connection; the outline is ~1,300 lines.
    -- Sent when the file set changes.
    linkIndexRef <- liftIO (newIORef M.empty)
    performEvent_ $ ffor wsFilesE $ liftIO . writeIORef linkIndexRef . wfIndex
    performEvent_ $ ffor (attach (current pkgDirsD) (updated workspaceFilesD)) $ \(roots, files) -> do
        liftJSM . void $ jsg ("LeksahTermLinks" :: Text) ^. js1 ("setProjectFiles" :: Text)
          (linkOutline roots files)
    linkAskPb <- getPostBuild
    performEvent_ $ ffor linkAskPb $ \_ -> liftJSM $ do
        w <- jsg ("window" :: Text)
        void $ w ^. jss ("leksahResolvePaths" :: Text) (asyncFunction $ \_ _ args -> case args of
            (idV : toksV : _) -> do
                toksT <- valToText toksV
                idx <- liftIO (readIORef linkIndexRef)
                let ans = map (maybe "" T.pack . resolveLinkToken idx . T.unpack) (T.splitOn "\n" toksT)
                void $ jsg ("LeksahTermLinks" :: Text) ^. js3 ("resolved" :: Text) idV toksT
                         (T.intercalate "\n" ans)
            _ -> return ())
    performEvent_ $ ffor (updated workspaceFilesD) $ \fs -> liftIO $
        IO.hPutStrLn IO.stderr $ "LEK [" <> show wid <> "] project file outline sent: " <> show (length fs) <> " files"
    -- Drive the provider on/off from the "Clickable file paths…" preference: when
    -- off it claims no links, leaving OSC 8 hyperlinks in the output unobstructed.
    termLinksEnabledD <- holdUniqDyn (tcFileLinks . cfgTerminal <$> prefsD)
    termLinksEnabledPb <- getPostBuild
    performEvent_ $ ffor (leftmost [ updated termLinksEnabledD
                                   , tag (current termLinksEnabledD) termLinksEnabledPb ]) $ \en ->
        liftJSM . void $ jsg ("LeksahTermLinks" :: Text) ^. js1 ("setEnabled" :: Text) en
    -- Consume find commands only while the workspace tree is the active pane, so
    -- returning focus to it doesn't re-trigger an old search.
    let wsFindE = gate (current ((Just WorkspaceKey ==) <$> activePaneD)) findbarE
    findQueryD <- holdDyn ("", 0 :: Int) $
        fmapMaybe (\case FindUpdate q fl -> Just (q, fl); _ -> Nothing) wsFindE
    -- Parent-most matches: a directory match stands in for its children (so we
    -- don't also list every file inside a matching directory).
    let wsMatchesD = (\(q, fl) items ->
            if T.null q then []
            else let match    = findMatcher q fl
                     matching = filter (match . T.pack) items
                     -- Ancestor lookup, not a scan of every other match against
                     -- every match: a broad query over a big index (show-ignored
                     -- on) makes `matching` five figures, and the pairwise form
                     -- froze the frame thread on a keystroke.
                     matchSet  = S.fromList matching
                     covered p = any (`S.member` matchSet) (ancestorDirs p)
                 in sort (filter (not . covered) matching))
            <$> findQueryD <*> workspaceFilesD
    findIdxD <- foldDyn ($) (0 :: Int) $ leftmost
        [ const 0 <$ updated findQueryD
        , (\d i -> i + d) <$> fmapMaybe (\case FindStep nxt -> Just (if nxt then 1 else -1); _ -> Nothing) wsFindE ]
    let findSelectedD = (\ms i -> if null ms then Nothing else Just (ms !! (i `mod` length ms)))
            <$> wsMatchesD <*> findIdxD
        -- Reveal + highlight are event-driven: they fire on an actual find action
        -- or when the active editor file changes, never merely on focus.
        findRevealE = fmapMaybe id $ tagPromptlyDyn findSelectedD wsFindE
        -- Find commands routed to whichever list pane is active.
        paneFind k = gate (current ((Just k ==) <$> activePaneD)) findbarE
    treeRevealD    <- holdDyn Nothing $ leftmost [revealFileE, Just <$> findRevealE]
    treeHighlightD <- holdDyn Nothing $ leftmost [updated activeFileD, Just <$> findRevealE]
    -- Grep: the find bar's Grep button searches the workspace (active package
    -- first, then the rest) for the current query and lists the matches in the
    -- Grep pane.  Done by shelling out to `grep -rEn` (like the GTK pane).
    let grepReqE = fmapMaybe (\case FindGrep q fl -> Just (q, fl); _ -> Nothing) findbarE
    -- The grep runs OFF the frame thread: remote project dirs make it one
    -- ssh round trip per host, and even locally a big workspace grep can
    -- take a while.
    (grepResultsE, fireGrepResults) <- newTriggerEvent
    performEvent_ $ ffor (attach (current (cWs ctx)) grepReqE) $ \(ws, (q, fl)) -> liftIO $ do
        let pkgs    = wsProjects ws >>= prPackages
            allDirs = nub (map pkgDir pkgs)
            activeD = pkgDir <$> activePackage ws
            dirs    = case activeD of
                        Just a  -> a : filter (/= a) allDirs
                        Nothing -> allDirs
        void . forkIO $ runGrep q fl dirs >>= fireGrepResults
    -- The Grep pane doubles as the LSP find-references list (Shift-F12): both a
    -- workspace grep and a references result replace its contents.
    grepResultsD <- holdDyn [] (leftmost [grepResultsE, lspRefsE])
    -- Opening a terminal tab (in the editor area) both creates it if needed and
    -- selects it.  Selecting a restored terminal therefore goes through the open
    -- path too: re-opening an already-open key is a no-op for `listViewWithKey`
    -- (no widget rebuild, so tmux isn't re-attached), it just becomes visible.
    -- File ▸ Close: a background thread turns close requests (from the menu
    -- command's IDEAction, via the close bridge) into a reflex event.
    (closeReqE, fireCloseReq) <- newTriggerEvent
    -- Close via the menu (⌘W) acts on the active pane.  Non-terminal targets
    -- (editors, and the transient center tabs Preferences / git-log / Shortcuts
    -- — none carry a × so ⌘W is their only close) decide-then-close: a dirty
    -- editor prompts to save, everything else closes at once.  A TERMINAL
    -- instead opens the pane close MENU (Kill Pane / Hide Window / Move Pane to
    -- Hidden Window / Cancel) — see 'termMenuOpenE' / 'menuChoiceE' below.
    let closeTargetE = fmapMaybe id $ attachWith
          (\mk () -> case mk of
              Just k@(EditorKey _)    -> Just k
              Just k@(TerminalKey _)  -> Just k
              Just k@(LeksahWinKey _) -> Just k
              Just k@GitLogKey{}      -> Just k
              Just k@ReviewKey{}      -> Just k
              Just k@TasksKey         -> Just k
              Just k@PlanKey{}        -> Just k
              Just k@CompareKey{}     -> Just k
              Just k@PreferencesKey   -> Just k
              Just k@ShortcutsKey     -> Just k
              Just k@TeamKey          -> Just k
              -- Closing the Welcome pane is how you empty a window on purpose,
              -- and the never-empty rule then closes the window itself — so it
              -- has to be reachable here, not just openable.
              Just k@WelcomeKey{}     -> Just k
              Just k@BrowserKey{}     -> Just k
              _ -> Nothing)
          (current activePaneD) closeReqE
        -- ⌘W with a leksah window active whose FOCUSED pane is a native VIEW
        -- (an editor / git log in the split layout): close that pane instead
        -- of opening the tmux pane menu.  A dirty editor pane is SAVED first
        -- (v1 — the tab world's three-way prompt can come later); the layout
        -- edit itself rides the IDEAction stream below.
        leafOfTerm i n = do
            lw <- M.lookup n (i ^. leksahWindows)
            l  <- lwFocused lw
            case M.lookup l (lwPanes lw) of
              Just (PaneContent (PaneView vk) _) -> Just (n, l, vk)
              _                                  -> Nothing
        leafCloseReqE = fmapMaybe id $ attachWith
          (\i k -> case k of LeksahWinKey n -> leafOfTerm i n; _ -> Nothing)
          (current ide) closeTargetE
        -- A dirty editor leaf saves before it closes (leafCloseSaveE joins
        -- saveFileE; the close is delayed past the save).
        leafCloseSaveE = fmapMaybe id $ attachWith
          (\dirty (_, _, vk) -> case vk of
              EditorKey f | f `S.member` dirty -> Just f
              _                                -> Nothing)
          (current dirtyFilesD) leafCloseReqE
        -- Terminals branch off to the close menu, keyed by the BACKING
        -- session (unless the focused pane is a view — that closes above);
        -- everything else keeps decide-then-close.
        -- (the session of the pane that really has the focus: a nested pane's
        -- own, so its menu acts on it, not on the parent's panes)
        -- …with its focused tmux WINDOW where there is one: a session can
        -- back several leksah windows (a nested child shares its session with
        -- the window it came from), so the session's own active pane may be
        -- in another of them.
        termCloseReqE = fmapMaybe id $ attachWith
          (\i k -> case k of
              TerminalKey n -> Just (n, Nothing)
              LeksahWinKey n | Nothing <- leafOfTerm i n -> do
                  lw <- M.lookup (focusedLwOf (i ^. leksahWindows) n) (i ^. leksahWindows)
                  sess <- lwSession lw
                  let mw = case lwFocused lw >>= (`M.lookup` lwPanes lw) of
                        Just (PaneContent (PaneTmux w) _) -> Just w
                        _                                 -> Nothing
                  return (sess, mw)
              _ -> Nothing)
          (current ide) closeTargetE
        nonTermCloseE = fmapMaybe
          (\case TerminalKey _ -> Nothing; LeksahWinKey _ -> Nothing
                 k -> Just k) closeTargetE
        -- A dirty editor is held for a save prompt (below); everything else
        -- closes straight away.
        decidedCloseE = attachWith
          (\dirty k -> case k of
              EditorKey f | f `S.member` dirty -> Left k
              _                                -> Right k)
          (current dirtyFilesD) nonTermCloseE
        promptCloseE = fmapMaybe (either Just (const Nothing)) decidedCloseE
        directCloseE = fmapMaybe (either (const Nothing) Just) decidedCloseE
        -- A tab × still closes immediately; so does ⌘W / File ▸ Close of a clean
        -- non-terminal tab.  A terminal's no-tmux fallback also detaches the whole
        -- session here.  ("Hide Window" does NOT detach — it hides the pane's tmux
        -- window via 'hiddenWindows'; see the close-menu wiring below.)
        detachCloseE = leftmost [ tabCloseBtnE, (:[]) <$> directCloseE
                                , termFallbackDetachE ]
    -- Close the view leaf: clean leaves at once; a dirty editor leaf the
    -- moment its save SETTLES (savedFileE, editor-acked) — sequenced, not
    -- a guessed delay.
    let leafCloseNowE = attachWithMaybe
          (\dirty (n, l, vk) -> case vk of
              EditorKey f | f `S.member` dirty -> Nothing
              _                                -> Just (n, l))
          (current dirtyFilesD) leafCloseReqE
        leafCloseArmE = attachWithMaybe
          (\dirty (n, l, vk) -> case vk of
              EditorKey f | f `S.member` dirty -> Just (f, (n, l))
              _                                -> Nothing)
          (current dirtyFilesD) leafCloseReqE
    pendingLeafCloseD <- foldDyn ($) M.empty $ leftmost
          [ uncurry M.insert <$> leafCloseArmE
          , M.delete <$> savedFileE ]
    let leafCloseSavedE = attachWithMaybe (flip M.lookup)
          (current pendingLeafCloseD) savedFileE
        delayedLeafCloseE = leftmost [ leafCloseNowE, leafCloseSavedE ]
    -- Editors whose CodeMirror buffer differs from disk: a CM edit surfaces as an
    -- EditorTab event keyed by file; Save (saveFileE) and closing the tab
    -- (closeTabsE) clear the flag.
    let editorChangedFilesE = ffor tabE $ \m ->
          [ f | (EditorKey f, dm) <- M.toList m, Just _ <- [DM.lookup EditorTab dm] ]
    dirtyFilesD <- foldDyn ($) S.empty $ leftmost
          [ (\fs s -> foldr S.insert s fs)                        <$> editorChangedFilesE
          -- …and native view-leaf editors (see leafViewW).
          , S.insert                                              <$> layoutEditorChangedE
          , S.delete                                              <$> saveFileE
          , (\ks s -> foldr S.delete s [ f | EditorKey f <- ks ]) <$> closeTabsE ]
    -- ⌘D on a plain editor / git-log TAB (splitActiveTerminal → the
    -- ConvertRequest bridge) MATERIALIZES it: the tab becomes a new leksah
    -- window holding the view beside a fresh terminal in the view's
    -- directory (its own new tmux session; ⌘⇧D stacks them).  A dirty
    -- editor is saved first (convertSaveE joins saveFileE), the old tab
    -- closes (leafConvertDoneE joins closeTabsE).  Views no pane may hold
    -- (Shortcuts) no-op.
    (convertReqE, fireConvertReq) <- newTriggerEvent
    let convertSaveE = attachWithMaybe
          (\dirty (k, _) -> case k of
              EditorKey f | f `S.member` dirty -> Just f
              _                                -> Nothing)
          (current dirtyFilesD) convertReqE
        -- Convert at once when clean; a dirty editor converts the moment its
        -- save SETTLES (savedFileE) — sequenced, not a guessed delay.
        convertNowE = attachWithMaybe
          (\dirty (k, h) -> case k of
              EditorKey f | f `S.member` dirty -> Nothing
              _                                -> Just (k, h))
          (current dirtyFilesD) convertReqE
        convertArmE = attachWithMaybe
          (\dirty (k, h) -> case k of
              EditorKey f | f `S.member` dirty -> Just (f, (k, h))
              _                                -> Nothing)
          (current dirtyFilesD) convertReqE
    pendingConvertD <- foldDyn ($) M.empty $ leftmost
          [ uncurry M.insert <$> convertArmE
          , M.delete <$> savedFileE ]
    let convertReadyE = leftmost
          [ convertNowE
          , attachWithMaybe (flip M.lookup) (current pendingConvertD) savedFileE ]
    (leafConvertDoneE, fireLeafConvertDone) <- newTriggerEvent
    performEvent_ $ ffor convertReadyE $ \(k, horiz) ->
        liftIO . void . forkIO $ when (viewLeafAllowed k) $ do
          let dir = dropTrailingPathSeparator $ case k of
                EditorKey f   -> takeDirectory f
                GitLogKey d _ -> d
                ReviewKey d   -> d
                _             -> "."
          name <- freshSessionName (sessionBase dir)
          cmd  <- shellCommandForDir dir
          newSessionWindow name dir (Just (T.pack dir <> "#shell")) cmd True
            >>= mapM_ (\(sid, wid', _) -> do
              mlwi <- mintLeksahWindow (Just sid) (PaneContent (PaneView k) Nothing)
              forM_ mlwi $ \lwi -> do
                fireLeafOpen (lwi, PaneContent (PaneTmux wid') Nothing, not horiz)
                fireLeafConvertDone [k]
                requestLocalTerm lwi)
    -- ⌥-open-into-split: holding Option while opening from the workspace splits
    -- the ACTIVE pane and puts the item there (⌥⇧ = the other direction, like
    -- ⌘⇧D) instead of opening a new tab.  Reuses the convert machinery:
    --   * resolve the active pane — a terminal's active pane, else convert a
    --     convertible active tab first (its backing pane), else give up;
    --   * place the item into a fresh split half: a file/git-log by joining its
    --     backing pane in beside the active one (pane-scoped run keys make the
    --     overlay follow — cf. the drag-survival feature); a terminal/claude by
    --     a plain split (Stage B).
    -- When the active tab is neither a terminal nor convertible (or is remote,
    -- which can't cross tmux servers) it falls back to a normal open.
    (splitOpenReqE, fireSplitOpen) <- newTriggerEvent
    -- ⌥-open into a leksah window: split its focused pane with the new
    -- content (⌥⇧ = below) — or just refocus the pane when the same content
    -- is already in the layout.  Rides the IDEAction mutation stream.
    (leafOpenE, fireLeafOpen) <- newTriggerEvent
    -- Terminal ▸ New Terminal (⌘T): a new terminal TAB in this window, in the
    -- directory of whatever the active pane shows (else the active project's,
    -- else home).  Splitting is ⌘D's job.
    let newTerminalE = fmapMaybe (\e -> case e ^? _KeymapCommand of
                          Just CommandNewTerminal -> Just (); _ -> Nothing) keymapE
    performEvent_ $ ffor (tag ((,,) <$> current ide <*> current activePaneD <*> current allTreeD) newTerminalE)
      $ \(ui, mk, tree) -> liftIO . void . forkIO $ do
        let fromPane = mk >>= panePathOfKey ui tree
        isDir <- maybe (return False) doesDirectoryExist fromPane
        dir <- case fromPane of
          Just p | not (isRemotePath p) ->
            return . dropTrailingPathSeparator $ if isDir then p else takeDirectory p
          _ -> do
            mws <- getGlobalApp >>= traverse (readCell . wsCell . appWorkspace)
            maybe getHomeDirectory (return . prDir) (mws >>= activeProject)
        openTerminalInDir dir
    let leafOpenPane pc vert lw
          | Just l <- listToMaybe
              [ l | l <- treeLeafIds (lwTree lw)
                  , Just pc' <- [M.lookup l (lwPanes lw)]
                  , samePane (pcKind pc') (pcKind pc) ]
          = lw { lwFocused = Just l }
          | otherwise =
              let tgt = case lwFocused lw of
                          Just l | l `M.member` lwPanes lw -> Just l
                          _ -> listToMaybe (treeLeafIds (lwTree lw))
              in case tgt of
                   Nothing -> lw
                   Just l  -> snd (splitLeaf l (if vert then SplitV else SplitH)
                                     True pc lw)
        samePane (PaneView a) (PaneView b) = a == b
        samePane (PaneTmux a) (PaneTmux b) = a == b
        samePane _            _            = False
    performEvent_ $ ffor (attachWith (\((ww, i), mTerm) req -> (ww, i, mTerm, req))
                            ((,) <$> current (zipDyn myWinD ide) <*> current activeTermD)
                            splitOpenReqE) $
      \(ww, i, mTerm, (target, vertical)) ->
      liftIO . void . forkIO $ do
        let horiz     = not vertical
            -- Plain opens: terminal/Claude items mint a NEW tmux session per
            -- open (inside openTerminalInDir / runClaudeCmd, via the
            -- requestNewLw seam); files/git logs stay ordinary tabs.
            normalOpen = case target of
              STFile f            -> deliverOpenedFile f
              STGitLog d b        -> requestGitLog d b
              STBrowser n         -> fireBrowserKeyOpen (BrowserKey n)
              STTermDir d         -> openTerminalInDir d
              STClaudeNew d       -> runClaudeCmd (ClaudeNew d)
              STClaudeContinue d  -> runClaudeCmd (ClaudeContinue d)
              STClaudeResume d i' -> runClaudeCmd (ClaudeResume d i')
              STClaudeFork d i'   -> runClaudeCmd (ClaudeResumeFork d i')
              STClaudeAsk f       -> runClaudeCmd (ClaudeAsk f)
              STCliNew c d        -> runClaudeCmd (CliNew c d)
              STCliResume c d i' -> runClaudeCmd (CliResume c d i')
              STRunCmd keep d ks nm c -> runInTerminal keep d ks nm c
            -- A terminal-family item (a plain shell, or a claude command): a
            -- real split of the active pane running the command.
            placeShell activePid cwd mcmd mkey = splitPane horiz activePid cwd mcmd >>= \case
              Nothing  -> return ()
              Just pid -> do
                forM_ mkey $ \k ->
                  tmuxCmd ["set-option", "-p", "-t", T.unpack pid, "@leksah_run", T.unpack k]
                tmuxCmd ["select-pane", "-t", T.unpack pid]
                raiseTabOfPane pid
            placeClaude activePid ccmd = do
              (d, key, line') <- claudeCommandLine ccmd
              placeShell activePid d (Just line') (Just key)
        -- ⌥-split dispatch, against the active LEKSAH WINDOW's focused pane:
        --   * a file / git log becomes a native VIEW pane beside it;
        --   * a terminal/claude beside a tmux pane is a tmux split-window of
        --     THAT window's active pane (tmux-first);
        --   * a terminal/claude beside a VIEW pane gets a fresh detached
        --     tmux window in the backing session, joined as a native sibling.
        -- With no leksah window active everything falls back to the session
        -- path / a plain open.
        let activeLw = case _wwActive ww of
              Just (LeksahWinKey n) | n `M.member` (i ^. leksahWindows) -> Just n
              _                                                         -> Nothing
            focusedPane = do
              lwi <- activeLw
              lw  <- M.lookup lwi (i ^. leksahWindows)
              l   <- lwFocused lw
              pc  <- M.lookup l (lwPanes lw)
              return (lwi, lw, pc)
            -- (dir, run key, command, keep-shell) for a terminal-family item.
            claudeSpec c = do
              (d', key, line') <- claudeCommandLine c
              return (d', Just key, line', False)
            termSpec = case target of
              STTermDir d | not ("ssh://" `T.isPrefixOf` T.pack d) -> Just $ do
                  let dir = dropTrailingPathSeparator d
                  cmd <- shellCommandForDir dir
                  return (dir, Just (T.pack dir <> "#shell"), cmd, True)
              STClaudeNew d       -> Just (claudeSpec (ClaudeNew d))
              STClaudeContinue d  -> Just (claudeSpec (ClaudeContinue d))
              STClaudeResume d i' -> Just (claudeSpec (ClaudeResume d i'))
              STClaudeFork d i'   -> Just (claudeSpec (ClaudeResumeFork d i'))
              STClaudeAsk f       -> Just (claudeSpec (ClaudeAsk f))
              STCliNew c d        -> Just (claudeSpec (CliNew c d))
              STCliResume c d i' -> Just (claudeSpec (CliResume c d i'))
              STRunCmd keep d ks _ c | not ("ssh://" `T.isPrefixOf` T.pack d) -> Just $ do
                  let dir = dropTrailingPathSeparator d
                  full <- prefixedCmdLine dir c
                  return (dir, Just (T.pack dir <> "#" <> ks), full, keep)
              _ -> Nothing
        -- ⌥-open while a PLAIN convertible tab (editor / git log) is active:
        -- MATERIALIZE it into a leksah window first (a dirty editor saves via
        -- the active-file save bridge), then split with the new item.
        let activePlainView = case _wwActive ww of
              Just k0 | viewLeafAllowed k0, isNothing activeLw -> Just k0
              _ -> Nothing
            materialize k0 msess pc = do
              -- Blocks until the dirty editor's write settled (editor-acked).
              requestSaveActiveFileWait
              mlwi <- mintLeksahWindow msess (PaneContent (PaneView k0) Nothing)
              forM_ mlwi $ \lwi -> do
                fireLeafOpen (lwi, pc, vertical)
                fireLeafConvertDone [k0]
                requestLocalTerm lwi
        -- A native view splitting a MULTI-pane tmux window must land beside
        -- the ACTIVE tmux pane, which tmux can't host — minimal-path
        -- conversion isolates that pane into its own leaf first (the
        -- conversion leaves it focused, so the view splits it).
        let isolateFocusedThen act = do
              case focusedPane of
                Just (lwi', _, PaneContent (PaneTmux fw) _) -> do
                    cnt <- paneCountOfWindow fw
                    when (cnt > 1) . void $ convertWindowMinimal lwi' fw
                _ -> return ()
              act
        case (target, activeLw) of
          (STFile f, Just lwi) -> isolateFocusedThen $
              fireLeafOpen (lwi, PaneContent (PaneView (EditorKey f)) Nothing, vertical)
          (STGitLog d b, Just lwi) -> isolateFocusedThen $
              fireLeafOpen (lwi, PaneContent (PaneView (GitLogKey d b)) Nothing, vertical)
          (STBrowser n, Just lwi) -> isolateFocusedThen $
              fireLeafOpen (lwi, PaneContent (PaneView (BrowserKey n)) Nothing, vertical)
          (STFile f, Nothing) | Just k0 <- activePlainView ->
              materialize k0 Nothing (PaneContent (PaneView (EditorKey f)) Nothing)
          (STGitLog d b, Nothing) | Just k0 <- activePlainView ->
              materialize k0 Nothing (PaneContent (PaneView (GitLogKey d b)) Nothing)
          (STBrowser n, Nothing) | Just k0 <- activePlainView ->
              materialize k0 Nothing (PaneContent (PaneView (BrowserKey n)) Nothing)
          _ | Just k0 <- activePlainView, Just spec <- termSpec -> do
              (dir, mkey, cmd, keep) <- spec
              name <- freshSessionName (sessionBase dir)
              newSessionWindow name dir mkey cmd keep >>= \case
                Just (sid, w, _) ->
                    materialize k0 (Just sid) (PaneContent (PaneTmux w) Nothing)
                Nothing -> normalOpen
          _ -> case (focusedPane, termSpec) of
            -- Terminal beside a VIEW pane: new detached window in the
            -- backing session → native sibling.
            (Just (lwi, lw, PaneContent (PaneView _) _), Just spec)
              | Just sid <- lwSession lw, not ("ssh://" `T.isPrefixOf` sid) -> do
                  (dir, mkey, cmd, keep) <- spec
                  newWindowInSession sid dir mkey cmd keep >>= \case
                    Just w  -> fireLeafOpen (lwi, PaneContent (PaneTmux w) Nothing, vertical)
                    Nothing -> normalOpen
            _ -> do
              -- tmux-first: split the focused tmux pane's WINDOW (else the
              -- active session's pane, else fall back to a plain open).
              mActivePid <- case focusedPane of
                Just (_, _, PaneContent (PaneTmux w) _) -> activePaneIdOfWindow w
                _ -> case mTerm of
                  Just sid | "ssh://" `T.isPrefixOf` sid -> return Nothing
                           | otherwise                   -> activePaneIdOfSession sid
                  Nothing -> return Nothing
              case mActivePid of
                Nothing        -> normalOpen
                Just activePid -> case target of
                  -- (Files/git logs with a leksah window active were handled
                  -- above; with none they fall to normalOpen via mActivePid.)
                  STFile f            -> deliverOpenedFile f
                  STGitLog d b        -> requestGitLog d b
                  STBrowser n         -> fireBrowserKeyOpen (BrowserKey n)
                  STTermDir d         -> placeShell activePid d Nothing Nothing
                  STClaudeNew d       -> placeClaude activePid (ClaudeNew d)
                  STClaudeContinue d  -> placeClaude activePid (ClaudeContinue d)
                  STClaudeResume d i' -> placeClaude activePid (ClaudeResume d i')
                  STClaudeFork d i'   -> placeClaude activePid (ClaudeResumeFork d i')
                  STClaudeAsk f       -> placeClaude activePid (ClaudeAsk f)
                  STCliNew c d        -> placeClaude activePid (CliNew c d)
                  STCliResume c d i' -> placeClaude activePid (CliResume c d i')
                  -- A command split mirrors 'runInTerminal''s window: prefix
                  -- applied, and a shell kept always (keep) or only after a
                  -- FAILING command, so errors stay visible but a clean run
                  -- closes the split.
                  STRunCmd keep d ks _ c -> do
                      let dir = dropTrailingPathSeparator d
                      full <- prefixedCmdLine dir c
                      placeShell activePid dir
                        (Just (full <> (if keep then " ; " else " || ")
                                    <> "exec \"${SHELL:-bash}\" -l"))
                        (Just (T.pack dir <> "#" <> ks))
    -- ⌘D moved the tab into a session layout as a native view leaf: close it.
    let convertCloseE = leafConvertDoneE
    -- ══ ⌘-DRAG PANE MOVE (leafDragJs is the gesture; see its comment) ═════
    -- Three per-window callbacks land here: leaf-peek (show a hovered tab
    -- without activating it — tabsWidget's peekTabE input), and the ONE
    -- drop/cancel call, dispatched in a forked thread with every model edit
    -- a single atomic modifyIDE_ (the modifyLeksahWindow pattern — the
    -- reconcile recomputes from the live IDE, so an atomic edit can't be
    -- clobbered; cross-session tmux surgery additionally holds the
    -- conversion guard so no reconcile runs between move-window and the
    -- model edit).
    (leafPeekReqE, fireLeafPeekReq) <- newTriggerEvent
    (leafSelectReqE, fireLeafSelectReq) <- newTriggerEvent
    (leafDropRawE, fireLeafDrop) <- newTriggerEvent
    let resolveWide0Key order str = listToMaybe
          [ k | (k, _) <- order, T.pack (show k) == str ]
        leafPeekE = attachWithMaybe
          (\order str -> ("wide0" =:) <$> resolveWide0Key order str)
          (current wide0OrderD) leafPeekReqE
        -- Cancel with a plain-tab source: a REAL select of that tab (flips
        -- any peek back and refocuses the tab body).
        leafSelectTabE = attachWithMaybe
          (\order str -> ("wide0" =:) <$> resolveWide0Key order str)
          (current wide0OrderD) leafSelectReqE
    -- The draggable plain wide0 tabs (viewLeafAllowed — what materialize can
    -- host), published for leafDragJs's source/destination checks.
    dragTabsPb <- getPostBuild
    performEvent_ $ ffor (leftmost [ updated wide0OrderD
                                   , tag (current wide0OrderD) dragTabsPb ]) $
      \order -> liftJSM . void . eval $
        let esc = T.replace "'" "\\'" . T.replace "\\" "\\\\"
        in "window.__leksahLeafDragTabs = {"
           <> T.intercalate ","
                [ "'" <> esc (T.pack (show k)) <> "':1"
                | (k, _) <- order, viewLeafAllowed k ]
           <> "};"
    performEvent_ $ ffor leafDropRawE $ \json ->
      liftIO . void . forkIO $ withApp (\app -> do
        let parsed = parseLeafDrop =<< decodeStrict' (encodeUtf8 json)
            -- "Nothing happened": activate the dragged pane — its window
            -- flips back visible (the drag can only start in the visible
            -- tab) and the pane takes the focus, exactly as if clicked.
            activateSrc src = case src of
              LDPane slwId slInt -> do
                modifyCell (appUi app) $ leksahWindows %~
                  M.adjust (\lw -> if LeafId slInt `M.member` lwPanes lw
                                     then lw { lwFocused = Just (LeafId slInt) }
                                     else lw) slwId
                requestLocalTerm slwId
              LDTmuxPane slwId slInt p -> do
                activateSrc (LDPane slwId slInt)
                selectTmuxPaneId p
              LDTab kStr -> fireLeafSelectReq kStr
            -- Dropped on THIS window's editor area but not on any leksah
            -- window: the pane becomes a leksah window of its own, with its
            -- tab in this OS window.  The one route into a window that has no
            -- tabs — every other destination is expressed relative to a tab
            -- that is already there.
            --
            -- Mint + detach + place is ONE cell write: for the moment between
            -- them the same pane would otherwise be in two leksah windows, and
            -- the reconcile is free to run in that moment.
            dropIntoNewWindow src = case src of
              LDPane slwId slInt -> intoOwnWindow src slwId (LeafId slInt)
              LDTmuxPane slwId slInt p -> do
                lws0 <- view leksahWindows <$> readCell (appUi app)
                let sl = LeafId slInt
                case M.lookup slwId lws0 >>= (M.lookup sl . lwPanes) of
                  Just (PaneContent (PaneTmux ws) sfont) -> do
                    sps <- panesOfWindow ws
                    if p `notElem` sps then activateSrc src
                      -- The pane IS its window: move the whole leaf.
                      else if length sps <= 1 then intoOwnWindow src slwId sl
                      else case lwSession =<< M.lookup slwId lws0 of
                        Nothing -> activateSrc src
                        Just ds -> do
                          -- Same atomicity rule as moveLeafAcross's
                          -- cross-session arm: the new tmux window is
                          -- strayable until the model names it.
                          beginConversion
                          mW <- breakTmuxPaneTo p ds
                          case mW of
                            Nothing -> endConversion >> activateSrc src
                            Just newW -> do
                              -- an agent's pane goes home to its own session
                              home <- rehomeAgentWindow newW ds
                              newWindowWith (Just home)
                                (PaneContent (PaneTmux newW) sfont)
                              endConversion
                  _ -> activateSrc src
              -- A plain tab just moves house; it is already a whole tab.
              LDTab kStr -> do
                wws <- view webWindows <$> readCell (appUi app)
                case [ k | ww <- M.elems wws, k <- _wwWide0 ww
                         , T.pack (show k) == kStr ] of
                  (k:_) -> modifyCell (appUi app) $ webWindows %~
                             (activateWide0 wid k . moveTabTo wid k)
                  _     -> activateSrc src
            -- "Make this pane a window of its own" — but a pane that is ALREADY
            -- the only leaf of its leksah window IS that window, so there is
            -- nothing to detach: re-minting it would destroy and rebuild the tab
            -- (a remounted terminal, a lost flip-MRU entry) to arrive back where
            -- it started.  Just make sure its existing tab is in this OS window
            -- and in front, which is a no-op when it already was — the "dropped a
            -- solo pane on its own window's centre" case.
            intoOwnWindow src slwId sl = do
              lws0 <- view leksahWindows <$> readCell (appUi app)
              if maybe False ((<= 1) . length . treeLeafIds . lwTree)
                     (M.lookup slwId lws0)
                then do
                  modifyCell (appUi app) $ webWindows %~
                    (activateWide0 wid (LeksahWinKey slwId)
                     . moveTabTo wid (LeksahWinKey slwId))
                  activateSrc src
                else newWindowFrom slwId sl
            -- Detach leaf @sl@ from @slwId@ into a leksah window of its own
            -- here (dissolving the source window if that was its last leaf).
            newWindowFrom slwId sl = do
              lws0 <- view leksahWindows <$> readCell (appUi app)
              case (M.lookup slwId lws0, M.lookup slwId lws0 >>= (M.lookup sl . lwPanes)) of
                (Just slw0, Just pc) -> do
                  -- A tmux leaf holding an agent goes home to that agent's
                  -- session as it becomes a tab of its own (the move and
                  -- the model write under one conversion guard: the moved
                  -- window is a stray until the new leksah window names it).
                  beginConversion
                  msess <- case (pcKind pc, lwSession slw0) of
                    (PaneTmux w, Just ss) -> Just <$> rehomeAgentWindow w ss
                    (_, ms)               -> return ms
                  newId <- stateCell (appUi app) $ \i ->
                    let n     = i ^. nextLeksahWin
                        lwi   = lwIdText n
                        drop' = \lws -> case M.lookup slwId lws >>= withoutLeaf sl of
                                  Just slw' -> M.insert slwId slw' lws
                                  Nothing   -> M.delete slwId lws
                    in ( syncLwTabs
                           (i & nextLeksahWin .~ (n + 1)
                              & leksahWindows %~
                                  (M.insert lwi (singlePaneWindow msess pc)
                                   . drop'))
                           & webWindows %~ (activateWide0 wid (LeksahWinKey lwi)
                                            . moveTabTo wid (LeksahWinKey lwi))
                       , lwi )
                  endConversion
                  case pcKind pc of
                    PaneTmux w -> selectTmuxWindowId w
                    _          -> return ()
                  requestLocalTerm newId
                _ -> return ()
            -- …and the same placement for a pane that has just been broken out
            -- into a tmux window of its own (no source leaf to detach).
            newWindowWith msess pc = do
              newId <- stateCell (appUi app) $ \i ->
                let n   = i ^. nextLeksahWin
                    lwi = lwIdText n
                in ( (i & nextLeksahWin .~ (n + 1)
                        & leksahWindows %~ M.insert lwi (singlePaneWindow msess pc))
                       & webWindows %~ (activateWide0 wid (LeksahWinKey lwi)
                                        . moveTabTo wid (LeksahWinKey lwi))
                   , lwi )
              case pcKind pc of
                PaneTmux w -> selectTmuxWindowId w
                _          -> return ()
              requestLocalTerm newId
            -- Land the source beside/at `spec` in leksah window dlwId.
            dropInto src dlwId spec = case src of
              LDPane slwId slInt -> do
                let sl = LeafId slInt
                if slwId == dlwId
                  then do   -- same window: pure move, LeafId preserved
                    lws0 <- view leksahWindows <$> readCell (appUi app)
                    modifyCell (appUi app) $ leksahWindows %~
                      M.adjust (moveLeafInWindow sl spec) slwId
                    -- Focus-follow: a moved tmux pane's window becomes the
                    -- session's current window (see the cross-window case).
                    case M.lookup slwId lws0 >>= (M.lookup sl . lwPanes) of
                      Just (PaneContent (PaneTmux w) _) -> selectTmuxWindowId w
                      _ -> return ()
                    requestLocalTerm dlwId
                  else do
                    lws0 <- view leksahWindows <$> readCell (appUi app)
                    case (M.lookup slwId lws0, M.lookup dlwId lws0
                         ,M.lookup slwId lws0 >>= (M.lookup sl . lwPanes)) of
                      (Just slw0, Just dlw0, Just pc) -> do
                        -- A tmux pane crossing to a DIFFERENT session must
                        -- reparent its window first (keepPane prunes
                        -- wrong-session panes), under the conversion guard.
                        case (pcKind pc, lwSession slw0, lwSession dlw0) of
                          (PaneTmux w, Just ss, Just ds) | ss /= ds -> do
                            beginConversion
                            moveTmuxWindow w ds
                            modifyCell (appUi app) $
                              syncLwTabs . moveLeafAcross slwId sl dlwId spec
                            endConversion
                          _ ->
                            modifyCell (appUi app) $
                              syncLwTabs . moveLeafAcross slwId sl dlwId spec
                        -- Land the focus ON the moved pane: make its window
                        -- current in the (possibly new) session, or the CC
                        -- widget's focus-follow snaps back to the
                        -- destination's current window.
                        case pcKind pc of
                          PaneTmux w -> selectTmuxWindowId w
                          _          -> return ()
                        requestLocalTerm dlwId
                      _ -> activateSrc src
              -- ONE tmux pane of a multi-pane window: landing on a leaf whose
              -- tmux window has the SAME font joins it there as a real tmux
              -- split (full-size, on the dropped edge — including rearranging
              -- within its own window); any other target (node/root split,
              -- view leaf, font mismatch) breaks it out into a fresh tmux
              -- window + leaf inheriting the source leaf's font.
              LDTmuxPane slwId slInt p -> do
                lws0 <- view leksahWindows <$> readCell (appUi app)
                defFont <- fcMonoSize . cfgFont
                             <$> currentConfig (appConfig app)
                case ( M.lookup dlwId lws0
                     , M.lookup slwId lws0 >>= (M.lookup (LeafId slInt) . lwPanes)
                     , M.lookup slwId lws0 >>= lwSession ) of
                  (Just dlw0, Just (PaneContent (PaneTmux ws) sfont), mss) -> do
                    srcPanes <- panesOfWindow ws
                    let joinTarget = do
                          l <- listToMaybe [ l' | (pth, Just l', _)
                                                    <- subtreeRects (lwTree dlw0)
                                                , pth == dsPath spec ]
                          PaneContent (PaneTmux wd) dfont <- M.lookup l (lwPanes dlw0)
                          -- effective sizes: Nothing = the global pref
                          guard (fromMaybe defFont dfont == fromMaybe defFont sfont)
                          pure (l, wd)
                    if p `notElem` srcPanes
                      then activateSrc src
                      else if length srcPanes <= 1
                        -- the pane IS its window: the whole-leaf move
                        then dropInto (LDPane slwId slInt) dlwId spec
                        else case joinTarget of
                          Just (l, wd) -> do
                            -- -t must not resolve to the moved pane itself
                            -- (own-window rearrange): aim at another pane.
                            tgt <- fromMaybe wd . listToMaybe . filter (/= p)
                                     <$> panesOfWindow wd
                            joinTmuxPaneFull p tgt (dsOrient spec == SplitH)
                                                   (not (dsAfter spec))
                            setFocusedLeaf dlwId l
                            selectTmuxPaneId p
                            requestLocalTerm dlwId
                          Nothing -> case lwSession dlw0 <|> mss of
                            Nothing -> activateSrc src
                            Just ds -> do
                              -- The new window (strayable) + the leaf insert
                              -- must be atomic wrt the reconcile, exactly
                              -- like moveLeafAcross's cross-session arm.
                              beginConversion
                              mW <- breakTmuxPaneTo p ds
                              case mW of
                                Nothing -> do
                                  endConversion
                                  activateSrc src
                                Just newW -> do
                                  modifyCell (appUi app) $ \i ->
                                    case M.lookup dlwId (i ^. leksahWindows) of
                                      Nothing -> i
                                      Just dlw ->
                                        let newId = LeafId (lwNext dlw)
                                            t'    = insertLeafAt spec newId (lwTree dlw)
                                        in if newId `elem` treeLeafIds t'
                                             then i & leksahWindows %~ M.insert dlwId dlw
                                               { lwTree    = t'
                                               , lwPanes   = M.insert newId
                                                   (PaneContent (PaneTmux newW) sfont)
                                                   (lwPanes dlw)
                                               , lwFocused = Just newId
                                               , lwZoomed  = Nothing
                                               , lwNext    = lwNext dlw + 1
                                               , lwSession = lwSession dlw <|> Just ds }
                                             else i
                                  endConversion
                                  selectTmuxWindowId newW
                                  requestLocalTerm dlwId
                  _ -> activateSrc src
              LDTab kStr -> do
                wws <- view webWindows <$> readCell (appUi app)
                case [ k | ww <- M.elems wws, k <- _wwWide0 ww
                         , T.pack (show k) == kStr ] of
                  (k:_) | viewLeafAllowed k -> do
                    -- The dragged plain tab is the active one (the drag
                    -- started on its visible body): settle a dirty editor
                    -- exactly like the ⌘D pipeline, then it becomes a fresh
                    -- view leaf and its tab closes.
                    requestSaveActiveFileWait
                    modifyCell (appUi app) $ \i ->
                      case M.lookup dlwId (i ^. leksahWindows) of
                        Nothing -> i
                        Just dlw ->
                          let newId = LeafId (lwNext dlw)
                              t'    = insertLeafAt spec newId (lwTree dlw)
                          in if newId `elem` treeLeafIds t'
                               then i & leksahWindows %~ M.insert dlwId dlw
                                 { lwTree    = t'
                                 , lwPanes   = M.insert newId
                                     (PaneContent (PaneView k) Nothing)
                                     (lwPanes dlw)
                                 , lwFocused = Just newId
                                 , lwZoomed  = Nothing
                                 , lwNext    = lwNext dlw + 1 }
                               else i
                    fireLeafConvertDone [k]
                    requestLocalTerm dlwId
                  _ -> activateSrc src
            -- The target is ONE tmux pane of a multi-pane window: leaf @l@ of
            -- @dlwId@ holds its window @wd@ (the caller has checked both, and
            -- that @ttPane@ is still one of that window's panes).  A dragged
            -- tmux pane of the same effective font joins that pane's own cell
            -- with tmux — no leksah split at all, and no @-f@, so the window's
            -- other panes keep their sizes.  Anything else CANNOT live inside a
            -- tmux window (a view, a plain tab, a whole multi-pane window, a
            -- differently-sized terminal), so the aimed-at pane is first
            -- isolated into a leaf of its own ('convertWindowPane') and the
            -- ordinary leaf-level drop finishes the job — landing where the
            -- shadow promised, because the conversion mirrors tmux's own cell
            -- proportions.
            dropOntoTmuxPane src dlwId l wd tt = do
              lws0 <- view leksahWindows <$> readCell (appUi app)
              defFont <- fcMonoSize . cfgFont
                           <$> currentConfig (appConfig app)
              let fontOf lwId lf = fromMaybe Nothing $
                    fmap pcFontSize (M.lookup lwId lws0
                                       >>= M.lookup lf . lwPanes)
                  sameFont slwId sl =
                    fromMaybe defFont (fontOf slwId sl)
                      == fromMaybe defFont (fontOf dlwId l)
                  srcLeaf = case src of
                    LDTmuxPane slwId slInt p -> Just (slwId, LeafId slInt, Just p)
                    LDPane slwId slInt       -> Just (slwId, LeafId slInt, Nothing)
                    LDTab _                  -> Nothing
              -- The pane a tmux-level join would move: the dragged pane itself,
              -- or the lone pane of a dragged terminal leaf (that pane IS its
              -- window, so it can join like any other).  Nothing = the drag has
              -- to become a leksah split instead.
              joinable <- case srcLeaf of
                Just (slwId, sl, mp)
                  | sameFont slwId sl
                  , Just (PaneTmux ws) <- fmap pcKind (M.lookup slwId lws0
                                            >>= M.lookup sl . lwPanes) -> do
                      sps <- panesOfWindow ws
                      return $ case mp of
                        Nothing -> case sps of
                          [only] -> Just (slwId, sl, only, True)
                          _      -> Nothing
                        Just p
                          | p `elem` sps -> Just (slwId, sl, p, length sps <= 1)
                          | otherwise    -> Nothing
                _ -> return Nothing
              case joinable of
                Just (slwId, sl, ps, lastPane)
                  | ps /= ttPane tt -> do
                      -- The source window dying (its last pane left) and the
                      -- leaf going with it must be one step, like
                      -- moveLeafAcross: no emptied window is ever observed.
                      beginConversion
                      joinTmuxPane ps (ttPane tt) (ttOrient tt == SplitH)
                                                  (not (ttAfter tt)) False
                      when lastPane $ modifyCell (appUi app) $
                        syncLwTabs . (leksahWindows %~ \lws ->
                          case M.lookup slwId lws >>= withoutLeaf sl of
                            Just slw' -> M.insert slwId slw' lws
                            Nothing   -> M.delete slwId lws)
                      endConversion
                      setFocusedLeaf dlwId l
                      selectTmuxPaneId ps
                      requestLocalTerm dlwId
                  | otherwise -> activateSrc src   -- onto itself: nothing to do
                Nothing -> do
                  -- Isolate the target pane, then re-find its leaf: the tree
                  -- has changed under us but the pane KEPT its leaf id.
                  _ <- convertWindowPane dlwId wd (ttPane tt)
                  lws1 <- view leksahWindows <$> readCell (appUi app)
                  case [ pth | Just dlw <- [M.lookup dlwId lws1]
                             , (pth, Just l', _) <- subtreeRects (lwTree dlw)
                             , l' == l ] of
                    (pth:_) -> dropInto src dlwId
                                 (DropSpec pth (ttOrient tt) (ttAfter tt))
                    []      -> activateSrc src
        -- The JS reports tmux pane ids RAW (as its DOM knows them); in the
        -- model a remote window's ids are server-qualified, so qualify each by
        -- the server of the leksah window it was reported for.
        lwsQ <- view leksahWindows <$> readCell (appUi app)
        let serverOfLw i = windowServer <$> M.lookup i lwsQ
            qualIn i p = maybe p (`qualifyTmuxId` p) (serverOfLw i)
            qualSrc = \case
              LDTmuxPane i l p -> LDTmuxPane i l (qualIn i p)
              x                -> x
            qualDst = \case
              LDDstPane i ptr box mtt ->
                LDDstPane i ptr box ((\tt -> tt { ttPane = qualIn i (ttPane tt) }) <$> mtt)
              x -> x
            -- A tmux pane can't move between machines: tmux content dropped
            -- on a window whose session is on ANOTHER server goes nowhere.
            -- (A sessionless window takes anything — it adopts the session.)
            -- (from the tmux id itself — server-qualified — not from the
            -- window holding it, which an unwrapped leaf briefly differs from)
            srcTmuxServer = \case
              LDTmuxPane _ _ p -> Just (serverOfTabKey p)
              LDPane i l -> case M.lookup i lwsQ of
                Just lw | Just (PaneContent (PaneTmux w) _) <- M.lookup (LeafId l) (lwPanes lw)
                        -> Just (serverOfTabKey w)
                _ -> Nothing
              LDTab _ -> Nothing
            crossServer sv d = case d of
              LDDstPane i _ _ _ | Just srvS <- sv
                                , Just dlw <- M.lookup i lwsQ
                                , isJust (lwSession dlw) ->
                                    windowServer dlw /= srvS
              _ -> False
            -- Re-deliver this drop with a different source (the nested leaf
            -- 'nestThen' just made): the dst half is the JS's own, unchanged.
            refire slw (LeafId l) = case decodeStrict' (encodeUtf8 json) of
              Just (A.Object o) -> fireLeafDrop . decodeUtf8 . BS.toStrict . encode . A.Object $
                KM.insert "src" (A.object ["lw" A..= slw, "leaf" A..= l]) o
              _ -> return ()
            -- A tmux pane can't cross servers, but a NESTED child window can:
            -- wrap the source into one (its pane stays on its own server, in
            -- its own session) and drop THAT, which is a pure model move.
            nestThen src = case src of
              LDPane slw l -> do
                done <- stateCell (appUi app) $ \i -> nestLeaf slw (LeafId l) i
                if done then refire slw (LeafId l) else activateSrc src
              LDTmuxPane slw l p -> case lwSession =<< M.lookup slw lwsQ of
                Nothing -> activateSrc src
                Just sess -> do
                  -- one pane of a multi-pane window: give it its own tmux
                  -- window first (on its own server), then nest that
                  beginConversion
                  mW <- breakTmuxPaneTo p sess
                  r <- case mW of
                    Nothing -> return Nothing
                    Just w' -> stateCell (appUi app) $ \i -> nestNewWindow slw (LeafId l) w' i
                  endConversion
                  maybe (activateSrc src) (refire slw) r
              LDTab _ -> activateSrc src
            -- A NESTED leaf going somewhere it no longer needs nesting:
            --  * out on its own (a window of its own): its child IS that
            --    window — drop the leaf and the child surfaces with its tab;
            --  * onto a window whose session is on the child's server: unwrap
            --    it back into an ordinary tmux leaf, then the normal move.
            -- True when handled here.
            unnestFirst src dst = case src of
              LDPane slw l
                | Just slw0 <- M.lookup slw lwsQ
                , Just (PaneContent (PaneNested c) _) <- M.lookup (LeafId l) (lwPanes slw0)
                , Just clw <- M.lookup c lwsQ ->
                  case dst of
                    LDDstWindow -> do
                      modifyCell (appUi app) $ syncLwTabs . (leksahWindows %~ \lws ->
                        case M.lookup slw lws >>= withoutLeaf (LeafId l) of
                          Just slw' -> M.insert slw slw' lws
                          Nothing   -> M.delete slw lws)
                      requestLocalTerm c
                      return True
                    LDDstPane dlw _ _ _
                      | Just dlw0 <- M.lookup dlw lwsQ, isJust (lwSession dlw0)
                      , windowServer dlw0 == windowServer clw
                      , [cl] <- treeLeafIds (lwTree clw)
                      , Just cpc@(PaneContent (PaneTmux _) _) <- M.lookup cl (lwPanes clw) -> do
                        modifyCell (appUi app) $ leksahWindows %~
                          ( M.delete c
                          . M.adjust (\lw -> lw { lwPanes = M.insert (LeafId l) cpc (lwPanes lw) }) slw )
                        refire slw (LeafId l)
                        return True
                    _ -> return False
              _ -> return False
        -- A drop onto a window lands the keyboard in the moved pane: float it
        -- in the flipper MRU (which also orders the tab's pane icons), as
        -- clicking that window's tab would — a moment later, once the move
        -- (and a nested child's connection) has settled.
        forM_ parsed $ \(_, dst) -> case dst of
          LDDstPane dlw _ _ _ -> void . forkIO $ threadDelay 700000 >> fireLwTabClick dlw
          _                   -> return ()
        forM_ ((\(a, b) -> (qualSrc a, qualDst b)) <$> parsed) $ \(src, dst) -> do
         handled <- unnestFirst src dst
         unless handled $ if crossServer (srcTmuxServer src) dst then nestThen src else case dst of
          -- The window the pointer was over commits a foreign release itself
          -- (see @leksahDragPreview@); reaching here means nothing was under it.
          LDDstForeign -> activateSrc src
          LDDstWindow -> dropIntoNewWindow src
          -- Cancelled (Escape, or released over nothing): back to the tab that
          -- was showing when the drag began — a drag can start from a handle
          -- for a window that isn't on screen (its tab, an agent card, a Tmux
          -- tree row), and switching to THAT window would be a surprise.
          -- Peeks during the drag are undone by this real activation too.
          LDDstNone (Just prev) -> fireLeafSelectReq prev
          LDDstNone Nothing -> activateSrc src
          LDDstPane dlwId ptr box mtt -> do
            lws0 <- view leksahWindows <$> readCell (appUi app)
            case M.lookup dlwId lws0 of
              Nothing -> activateSrc src
              Just dlw0 -> do
                -- A tmux pane the JS aimed at counts only while the model still
                -- agrees it exists: leaf still there, still a tmux window, pane
                -- still one of its own.  Otherwise the pointer decides, exactly
                -- as before.
                tmuxTgt <- case mtt of
                  Nothing -> return Nothing
                  Just tt -> case M.lookup (LeafId (ttLeaf tt)) (lwPanes dlw0) of
                    Just (PaneContent (PaneTmux wd) _) -> do
                      ps <- panesOfWindow wd
                      return $ if ttPane tt `elem` ps
                                 then Just (LeafId (ttLeaf tt), wd, tt)
                                 else Nothing
                    _ -> return Nothing
                case tmuxTgt of
                  Just (l, wd, tt) -> dropOntoTmuxPane src dlwId l wd tt
                  Nothing -> do
                    let excl = case src of
                          LDPane slwId slInt | slwId == dlwId -> Just (LeafId slInt)
                          _ -> Nothing
                    case pickDropTarget ptr box excl (lwZoomed dlw0)
                                        (lwTree dlw0) of
                      Nothing   -> activateSrc src
                      Just spec -> dropInto src dlwId spec
          LDDstTab tstr
            -- dropping a plain tab onto its own button: nothing to do
            | LDTab s <- src, s == tstr -> activateSrc src
            | otherwise -> do
                lws0 <- view leksahWindows <$> readCell (appUi app)
                case [ n | n <- M.keys lws0
                         , T.pack (show (LeksahWinKey n)) == tstr ] of
                  -- An LW tab button: land at the right edge of its tree.
                  (n:_) -> dropInto src n (DropSpec [] SplitH True)
                  []    -> do
                    -- A draggable plain tab's button: MATERIALIZE it, then
                    -- land beside the fresh view leaf.
                    wws <- view webWindows <$> readCell (appUi app)
                    case [ k | ww <- M.elems wws, k <- _wwWide0 ww
                             , T.pack (show k) == tstr ] of
                      (k':_) | viewLeafAllowed k' ->
                        mintLeksahWindow Nothing
                            (PaneContent (PaneView k') Nothing) >>= \case
                          Nothing  -> activateSrc src
                          Just lwi -> do
                            fireLeafConvertDone [k']
                            dropInto src lwi (DropSpec [] SplitH True)
                      _ -> activateSrc src
        -- A drop can create same-font adjacency anywhere (the destination,
        -- the source's survivors, a freshly minted window): normalize —
        -- adjacent same-font tmux windows merge into one ('consolidateLw';
        -- idempotent and free where nothing matches).
        forM_ parsed $ \_ -> consolidateAll)
    -- Prompt to save a dirty editor before closing it (⌘W / File ▸ Close).  Same
    -- look and interaction as the terminal pane close menu (renderCloseMenu): a
    -- centred keyboard-navigable menu.  Save (default) writes then closes one
    -- frame later, Discard closes, Cancel dismisses; ↑/↓ move, Enter/Space commit,
    -- Esc cancels.  Rendered in a fixed full-screen overlay (an editor tab is not
    -- a tmux pane, so it can't nest inside one like the terminal menu does).
    promptTargetD <- holdDyn Nothing $ leftmost [ Just <$> promptCloseE, Nothing <$ promptDoneE ]
    promptDoneE <- switchHold never =<< dyn (ffor promptTargetD $ \case
        Nothing -> return never
        Just k  -> do
          let lbl  = case k of EditorKey f -> T.pack (takeFileName f); _ -> ""
              opts = [ ("Save",    Just (k, True))
                     , ("Discard", Just (k, False))
                     , ("Cancel",  Nothing) ]
              nOpt = length opts
          pb <- getPostBuild
          rec
            let keyE   = domEvent Keydown menuEl
                upE    = ffilter (`elem` [38, 37]) keyE
                downE  = ffilter (`elem` [40, 39]) keyE
                enterE = ffilter (`elem` [13, 32]) keyE
                escE   = ffilter (== 27) keyE
            selD <- foldDyn ($) 0 $ leftmost
                      [ (\s -> (s - 1) `mod` nOpt) <$  upE
                      , (\s -> (s + 1) `mod` nOpt) <$  downE
                      , const                      <$> hoverE ]
            (menuEl, (clickE, hoverE)) <-
              elAttr "div" ("class" =: "save-close-overlay") $
                elAttr' "div" ("class" =: "save-close-menu" <> "tabindex" =: "-1") $ do
                  el "p" $ text ("Save changes to " <> lbl <> " before closing?")
                  rows <- forM (zip [0 :: Int ..] opts) $ \(i, (lbl', res)) -> do
                    let attrD = ffor selD $ \s ->
                          "class" =: ("pane-close-opt" <> if s == i then " selected" else "")
                    (b, _) <- elDynAttr' "button" attrD (text lbl')
                    return (res <$ domEvent Click b, i <$ domEvent Mouseenter b)
                  return (leftmost (map fst rows), leftmost (map snd rows))
          focusE <- delay 0.03 pb
          performEvent_ $ ffor focusE $ \_ -> liftJSM $
              focusElement (_element_raw menuEl)
          let keyChoiceE = ffor (tag (current selD) enterE) $ \s -> snd (opts !! s)
          return $ leftmost [ clickE, keyChoiceE, Nothing <$ escE ])
    let answeredE     = fmapMaybe id promptDoneE
        promptSaveE   = fmapMaybe (\(k, s) -> case k of EditorKey f | s -> Just f; _ -> Nothing) answeredE
        discardCloseE = fmapMaybe (\(k, s) -> if s then Nothing else Just [k]) answeredE
    savedCloseE <- delay 0 (fmapMaybe (\(k, s) -> if s then Just [k] else Nothing) answeredE)

    -- ══ ⌘W on a terminal: the pane close menu ══════════════════════════════
    -- Gather the focused tmux pane %id + the pane count of its current window
    -- (to choose the 4-option vs 2-option form).  No tmux / no pane → fall back
    -- to the old whole-terminal detach.
    termGatheredE <- performEvent $ ffor termCloseReqE $ \(sess, mw) -> liftIO $
        (\mp c -> (sess, mp, c))
          <$> maybe (activePaneId sess) activePaneIdOfWindow mw
          <*> maybe (paneCountOfSession sess) paneCountOfWindow mw
    let termMenuOpenE       = fmapMaybe (\(s,mp,c) -> (\p -> (s,p,c)) <$> mp) termGatheredE
        termFallbackDetachE = fmapMaybe (\(s,mp,_) -> if isNothing mp then Just [TerminalKey s] else Nothing) termGatheredE
    -- The menu renders INSIDE its target pane (paneWidget's slot), so CSS centres
    -- it — no JS geometry, no top-level modal.  'closeMenuD' tells every pane
    -- whether it is the target (and multi-pane?); 'renderCloseMenu' is the reflex
    -- menu, which reports its pick through 'fireCloseChoice'.  All interaction is
    -- reflex: a Dynamic selection driven by ↑/↓ keydown + mouse hover, Enter/Space
    -- commit, Esc / "Cancel Close" cancel.
    (closeChoiceE, fireCloseChoice) <- newTriggerEvent
    closeMenuTargetD <- holdDyn Nothing $ leftmost [ Just <$> termMenuOpenE, Nothing <$ closeChoiceE ]

    let closeMenuD  = ffor closeMenuTargetD (fmap (\(_, p, c) -> (p, c > 1)))
        menuChoiceE = attachWithMaybe (\mt ch -> (\(s, p, _) -> (ch, s, p)) <$> mt)
                          (current closeMenuTargetD) closeChoiceE
        renderCloseMenu paneId multi = do
          -- A REMOTE pane (a nested one: its id is server-qualified) can only
          -- be killed — hiding relies on the local reconcile's hidden list.
          -- (the same for a remote pane: its hide goes in the same hidden
          -- list, honoured by its host's reconcile)
          let opts | multi     = [ (TCHide,   "Hide Window")
                                 , (TCKill,   "Kill Pane")
                                 , (TCMove,   "Move Pane to Hidden Window")
                                 , (TCCancel, "Cancel Close") ]
                   | otherwise = [ (TCHide, "Hide"), (TCKill, "Kill"), (TCCancel, "Cancel Close") ]
              nOpt = length opts
          pb <- getPostBuild
          rec
            -- ↑/↓ (37/38 & 39/40) move the selection; Enter/Space (13/32) commit
            -- it; Esc (27) cancels.  Keydown fires on the menu div once focused.
            let keyE   = domEvent Keydown menuEl
                upE    = ffilter (`elem` [38, 37]) keyE
                downE  = ffilter (`elem` [40, 39]) keyE
                enterE = ffilter (`elem` [13, 32]) keyE
                escE   = ffilter (== 27) keyE
            selD <- foldDyn ($) 0 $ leftmost
                      [ (\s -> (s - 1) `mod` nOpt) <$  upE
                      , (\s -> (s + 1) `mod` nOpt) <$  downE
                      , const                      <$> hoverE ]
            -- The overlay covers the pane and CSS-centres the menu box (grid).
            (menuEl, (clickE, hoverE)) <-
              elAttr "div" ("class" =: "pane-close-overlay") $
                elAttr' "div" ("class" =: "pane-close-menu" <> "tabindex" =: "-1") $ do
                  rows <- forM (zip [0 :: Int ..] opts) $ \(i, (ch, lbl)) -> do
                    let attrD = ffor selD $ \s ->
                          "class" =: ("pane-close-opt" <> if s == i then " selected" else "")
                    (b, _) <- elDynAttr' "button" attrD (text lbl)
                    return (ch <$ domEvent Click b, i <$ domEvent Mouseenter b)
                  return (leftmost (map fst rows), leftmost (map snd rows))
          -- Focus the menu one tick after build (attached + laid out) so its
          -- keydown reaches reflex — Haskell-side, via jsaddle, no JS helper.
          focusE <- delay 0.03 pb
          performEvent_ $ ffor focusE $ \_ -> liftJSM $
              focusElement (_element_raw menuEl)
          -- Shadow: whole terminal while "Hide Window" is selected (multi), else
          -- the focused pane — drives the existing shadow overlay (paneHlJs).
          performEvent_ $ ffor (leftmost [tag (current selD) pb, updated selD]) $ \s ->
              liftJSM . void $ jsg ("window" :: Text) ^. js2 ("leksahMenuShadow" :: Text)
                  (rawTmuxId paneId) (multi && fst (opts !! s) == TCHide)
          let keyChoiceE = ffor (tag (current selD) enterE) $ \s -> fst (opts !! s)
              chE = leftmost [ clickE, keyChoiceE, TCCancel <$ escE ]
          performEvent_ $ ffor chE $ \ch -> do
              liftJSM . void $ jsg ("window" :: Text) ^. js0 ("leksahMenuShadowClear" :: Text)
              liftIO (fireCloseChoice ch)
    let termKillE = fmapMaybe (\(ch,_,p) -> if ch == TCKill then Just p       else Nothing) menuChoiceE
        termHideE = fmapMaybe (\(ch,s,p) -> if ch == TCHide then Just (s, p)  else Nothing) menuChoiceE

        termMoveE = fmapMaybe (\(ch,s,p) -> if ch == TCMove then Just (s, p)  else Nothing) menuChoiceE
    -- Kill: just kill the pane (it vanishes from the live tree → flipper/tabs).
    -- (A remote pane's host tree is re-polled at once, so its windows follow.)
    performEvent_ $ ffor termKillE $ \p -> liftIO . void . forkIO $ do
        killTmuxPaneId p
        when ("ssh://" `T.isPrefixOf` p) $ fireRemotePoke ()
    -- Hide: hide the focused pane's window.  Move: break the pane into a new
    -- window and hide THAT.  Both resolve to (session, windowIndex) → 'hiddenWindows'.
    hideWinE <- performEvent $ ffor termHideE $ \(s, p) ->
        liftIO $ fmap (\w -> (s, w)) <$> windowIndexOfPane p
    moveWinE <- performEvent $ ffor termMoveE $ \(s, p) -> liftIO $ fmap (\w -> (s, w)) <$> breakTmuxPaneId p
    let hideOrMoveWinE = fmapMaybe id (leftmost [hideWinE, moveWinE])
    -- A window un-hidden from the tree is adopted back into a leksah window of
    -- its own by the next reconcile (which the hidden change runs at once);
    -- then bring THAT up — the select itself could only find the session's.
    unhideOpenE <- delay 0.6 unhideSelE
    performEvent_ $ ffor (attach ((,) <$> current leksahWindowsD' <*> current allTreeD) unhideOpenE) $
        \((lws, tree), (s, w)) -> liftIO $ forM_ (paneOwnerLw lws tree s w) requestLocalTerm
    -- (a remote hide re-polls its host too: a Move made a new window there)
    performEvent_ $ ffor (ffilter (("ssh://" `T.isPrefixOf`) . fst) hideOrMoveWinE) $ \_ ->
        liftIO $ fireRemotePoke ()
    -- Un-hide: whenever a pane is focused (Terminals tree select, a Claude session
    -- reopened, an editor pane reopened — all focus the pane), drop its window from
    -- 'hiddenWindows'.  Suppress the just-hidden window for ~1s so the focus that
    -- settles right after "Hide" doesn't immediately un-hide it.
    unsuppressE  <- delay 1.0 hideOrMoveWinE
    suppressHideD <- foldDyn ($) S.empty $ leftmost
                       [ S.insert <$> hideOrMoveWinE, S.delete <$> unsuppressE ]
    -- Un-hide: a hidden window comes back the moment leksah shows it again — i.e.
    -- it's the current tmux window (twActive) of the session that is the active
    -- wide0 tab.  Every "show" path — Terminals-tree select, a Claude session
    -- reopened, an editor pane reopened — select-window's to it, so this single
    -- poll-driven rule covers them all (no per-path hooks, and no reliance on DOM
    -- focus which a programmatic reopen doesn't fire).  The ~1s suppress stops the
    -- window just hidden (still tmux-current for a beat) from instantly returning.
    let unhideWinE = fmapMaybe id $ attachWith
          (\(hidden, sup, mact, lws) tree -> case mact >>= tabSessionOf lws of
             -- (LOCAL sessions only: a remote one has none of the show paths
             -- this infers from, and its hidden window stays tmux-current, so
             -- merely visiting another of its windows would bring it back.
             -- A remote window comes back when it is selected — 'unhideSelE'.)
             Just s | not ("ssh://" `T.isPrefixOf` s) -> listToMaybe
               [ sw | (s', (_, wins)) <- M.toList tree, s' == s
                    , w <- wins, twActive w
                    , let sw = (s, twIndex w)
                    , sw `S.member` hidden, not (sw `S.member` sup) ]
             _ -> Nothing)
          ((,,,) <$> current hiddenWinsD <*> current suppressHideD
                 <*> current wide0ActiveD <*> current leksahWindowsD')
          (updated allTreeD)
    -- "Hide Window" hid the currently-shown window, so wide0 would keep rendering
    -- it (the active tab still points there).  Activate the MRU-next flip item
    -- (⌘`-style, via the same synthetic-flip path) so it's replaced — excluding
    -- the just-hidden window; a no-op if the flipper is otherwise empty.  (Move is
    -- multi-pane only, so its source window keeps its remaining panes — no flip.)
    let hiddenNowE = fmapMaybe id hideWinE
        -- Next WIDE0 item only (skip side/bottom panes like Workspace — that's why
        -- this isn't plain ⌘`, which would include them), excluding the just-hidden
        -- window.  A no-op if nothing else is in wide0.
        nextFlipE  = attachWithMaybe
          (\flips (s, w) -> listToMaybe
              [ fi | (area, fi) <- flips, area == "wide0"
                   , case fi of FlipPane s' w' _ -> not (s' == s && w' == w); _ -> True ])
          (current flipLiveD) hiddenNowE
    performEvent_ $ ffor nextFlipE $ liftIO . fireNumFlip

    -- File ▸ Add Project…: every route (native menu, web menubar, keymap) runs
    -- the command's IDEAction, which drops a token on the AddProjectRequest
    -- bridge, drained here.  Opens the modal (dyn/switchHold, like the save
    -- prompt); the dialog owns its own validate+add and fires when it should
    -- close.  Its browse panel's results arrive separately on the PickPath
    -- bridge, tagged with the asking dialog's token.
    (addProjectReqE, fireAddProjectReq) <- newTriggerEvent
    (pickedPathE, firePickedPath) <- newTriggerEvent
    -- Workspace ▸ Open Workspace…'s pick (its own token; see
    -- "IDE.Web.OpenWorkspace").  Off the frame thread: it reads the file.
    performEvent_ $ ffor (fmapMaybe (\(t, p) -> if t == openWorkspaceToken
                                                  then Just p else Nothing) pickedPathE)
        $ \p -> liftIO . void . forkIO $
            getGlobalApp >>= mapM_ (`openPickedWorkspace` p)
    -- …and Workspace ▸ New Workspace…'s folder (also its own token).
    performEvent_ $ ffor (fmapMaybe (\(t, p) -> if t == newWorkspaceToken
                                                  then Just p else Nothing) pickedPathE)
        $ \p -> liftIO . void . forkIO $
            getGlobalApp >>= mapM_ (`createPickedWorkspace` p)
    -- "local" is not an ssh host, so it is not in rcHosts; the dialog wants it
    -- first in the Server drop-down.
    let serversD = ("local" :) <$> remoteHostsD
    addProjectOpenD <- holdDyn False $
        leftmost [ True <$ addProjectReqE, False <$ addProjectCloseE ]
    -- (the Server it opens with: a server node's own host, else local)
    addProjectServerD <- holdDyn Nothing addProjectReqE
    addProjectDlgE <- dyn (ffor addProjectOpenD $ \case
        False -> return (never, never)
        True  -> do
          srv <- sample (current addProjectServerD)
          addProjectDialog serversD srv pickedPathE)
    addProjectCloseE <- switchHold never (fst <$> addProjectDlgE)
    addProjectAddedE <- switchHold never (snd <$> addProjectDlgE)
    -- "New Claude Session in Worktree…" (tree context menus drop the clicked
    -- dir on the bridge): same modal pattern; the dialog owns the whole flow
    -- (create worktree → add project → start claude).
    (newWtReqE, fireNewWtReq) <- newTriggerEvent
    newWtOpenD <- holdDyn Nothing $ leftmost
        [ Just <$> newWtReqE, Nothing <$ newWtCloseE ]
    newWtCloseE <- switchHold never =<< dyn (ffor newWtOpenD $ \case
        Nothing  -> return never
        Just dir -> newWorktreeDialog dir)
    -- File ▸ Add Server… / the Terminals-tree "Add Server…" row: same bridge
    -- pattern as Add Remote Project above ('commandAddServer' drops a token on
    -- the AddServerRequest bridge from any dispatch route).  The dialog owns
    -- its validate+add (appends to the remoteHosts pref); the debounced prefs
    -- writer below persists the change and remoteHostsD picks it up.
    (addServerReqE, fireAddServerReq) <- newTriggerEvent
    addServerOpenD <- holdDyn False $ leftmost
        [ True <$ addServerReqE, False <$ addServerCloseE ]
    addServerCloseE <- switchHold never =<< dyn (ffor addServerOpenD $ \case
        False -> return never
        True  -> addServerDialog)
    -- Workspace ▸ Pair a Phone…: the phone app's pairing QR code, behind a
    -- warning ("IDE.Web.Widget.PairPhone").  Same bridge pattern.
    (pairPhoneReqE, firePairPhoneReq) <- newTriggerEvent
    -- (holdUniqDyn: a second request while it is open must not rebuild it —
    -- the old code would be torn down without being revoked, and stay
    -- valid for its two minutes with no QR on screen.)
    pairPhoneOpenD <- holdUniqDyn =<< holdDyn False (leftmost
        [ True <$ pairPhoneReqE, False <$ pairPhoneCloseE ])
    pairPhoneCloseE <- switchHold never =<< dyn (ffor pairPhoneOpenD $ \case
        False -> return never
        True  -> pairPhoneDialog)
    -- Project ▸ Remote Settings…: the context-menu item drops the project's
    -- 'ProjectKey' on the RemoteSettingsRequest bridge (drained here); a token
    -- opens the per-project prefix editor for that project, and the dialog
    -- fires when it should close (Save or Cancel).
    (remoteSettingsReqE, fireRemoteSettingsReq) <- newTriggerEvent
    remoteSettingsPkD <- holdDyn Nothing $ leftmost
        [ Just <$> remoteSettingsReqE, Nothing <$ remoteSettingsCloseE ]
    remoteSettingsCloseE <- switchHold never =<< dyn (ffor remoteSettingsPkD $ \case
        Nothing -> return never
        Just pk -> remoteSettingsDialog pk)
    let openInWide0 lws n =
          maybe M.empty (=: ("wide0", Just ())) (termTabKey lws n)
        -- The tab that shows a selected tmux WINDOW (a tree click, a flip, a
        -- bell alert) — as opposed to a bare session id, which 'termTabKey'
        -- answers with the session's FIRST leksah window.  One session can back
        -- several leksah windows (one per tmux window), so that first-lw answer
        -- is right only for the first: selecting any other window/pane
        -- re-activated the already-active tab and looked like nothing happened.
        -- 'flipForSel' resolves "no window given" to the session's active (or
        -- first) window, so this agrees with the flipper item the same click
        -- floats to the MRU front ('treeSelFlipE').
        ownerTabKey lws tree s mw =
          maybe (termTabKey lws s) (Just . LeksahWinKey) $ do
            FlipPane _ w _ <- flipForSel s mw Nothing tree
            paneOwnerLw lws tree s w
        openOwnerWide0 lws tree s mw =
          maybe M.empty (=: ("wide0", Just ())) (ownerTabKey lws tree s mw)
        lwsB = current leksahWindowsD'
        lwsTreeB = (,) <$> lwsB <*> current allTreeD
        openTabsE = leftmost
          [ openFileE'   -- carries native opens too (see openFileSplitE)
          -- A new terminal opens by the key of the leksah window just minted
          -- for it, falling back to resolving the session id.  It must be ONE
          -- entry, not two: both fire in the same frame, and 'leftmost' would
          -- take whichever came first — the session-id one, which answers an
          -- empty map here (its snapshot predates the mint) and so silently
          -- cancelled the activation.
          , attachWith (\lws (sid, mlw) ->
                maybe (openInWide0 lws sid)
                      (\lw -> LeksahWinKey lw =: ("wide0", Just ()))
                      mlw)
              lwsB newTermE
          , attachWith openInWide0 lwsB editTermSidE
          , attachWith openInWide0 lwsB termRequestE
          , attachWith openInWide0 lwsB remoteOpenKeyE
          , (\k -> TerminalKey k =: ("wide0", Just ())) <$> remoteFailE
          , attachWith (\(lws, tree) (s, mw) -> openOwnerWide0 lws tree s mw)
              lwsTreeB selectAnyTermWinE
          , attachWith (\(lws, tree) (s, w, _) -> openOwnerWide0 lws tree s (Just w))
              lwsTreeB flipPaneE
          , attachWith (\(lws, tree) (s, w) -> openOwnerWide0 lws tree s (Just w))
              lwsTreeB alertTargetE
          , ((\(d, b) -> GitLogKey d b =: ("wide0", Just ())) <$> gitLogReqE)
          , ((\d -> ReviewKey d =: ("wide0", Just ())) <$> reviewReqE)
          , (TasksKey =: ("wide0", Just ())) <$ tasksReqE
          , ((\(d, p) -> PlanKey d p =: ("wide0", Just ())) <$> planReqE)
          , ((\(d, p) -> CompareKey d p =: ("wide0", Just ())) <$> compareReqE)
          , (PreferencesKey =: ("wide0", Just ())) <$ showPrefsE
          , (ShortcutsKey =: ("wide0", Just ())) <$ showShortcutsE
          , (TeamKey =: ("wide0", Just ())) <$ showTeamE
          -- The never-empty-window rule (see 'welcomeOpenE'): this window has
          -- no tabs left and could not be closed, so it gets a Welcome pane.
          , (\k -> k =: ("wide0", Just ())) <$> welcomeOpenE
          , (\k -> k =: ("wide0", Just ())) <$> newBrowserKeyE ]
        -- Killing a remote session server-side also drops its tab if open — under
        -- either identity it may be keyed by (its id, or its name from a
        -- cc-connect HOST#NAME tab); closeWide0 ignores whichever isn't present.
        closeRemoteSessTabE = ffor killRemoteSessE $ \(h, s, nm) ->
            [ TerminalKey (remoteKey h s), TerminalKey (remoteKey h nm) ]
        closeTabsE = leftmost [ attachWith (\lws n -> TerminalKey n
                                  : [ LeksahWinKey i
                                    | (i, lw) <- M.toAscList lws
                                    , lwSession lw == Just n ]) lwsB closeTermE
                              , detachCloseE
                              -- Dirty editor closed via the save prompt: after Save
                              -- (savedCloseE, one frame later) or Don't Save.
                              , savedCloseE, discardCloseE
                              -- ⌘D conversion replaces the tab with its pane.
                              , convertCloseE
                              , exitedTermE, closeRemoteSessTabE ]
        -- Running a grep brings the Grep pane to the front of its area; Preferences…
        -- opens and shows the Preferences pane in the editor area.  The flipper
        -- selects a tab directly, or brings up a pane's terminal in wide0.
        -- ⌥⌘N / ⌃⌘N: the Nth side- / bottom-bar pane (the strips' order —
        -- what the ⌘-held badges show).
        pickNth ks n = if n >= 1 && n <= length ks then Just (ks !! (n - 1)) else Nothing
        numSelTabE = leftmost
          -- ⌥⌘4 must not select a Metadata tab that metadataEnabled hid: its
          -- area would go blank.  (Metadata is LAST in the strip, so no other
          -- pane's number moves when it goes.)
          [ attachWithMaybe
                (\metaOn n -> do
                    k <- pickNth numberedTallTabs n
                    guard (metaOn || k /= MetadataKey)
                    pure ("tall" =: k))
                (current metaOnD) (numKeyE _CommandSelectSidePane)
          , fmapMaybe (fmap ("wide1" =:) . pickNth numberedWide1Tabs)
                      (numKeyE _CommandSelectBottomPane)
          -- C-b w (tmux prefix interceptor): show + focus the Terminals pane,
          -- exactly like the ⌥⌘N side-pane navigation it rides through here.
          , ("tall" =: TerminalsKey) <$ activateTerminalsE ]
        selectTabE = leftmost [flipTabE, welcomePaneE, restoreVisibleE, ("wide1" =: GrepKey) <$ grepReqE
                              , ("wide1" =: GrepKey) <$ lspRefsE
                              -- ⌘-drag cancel with a plain-tab source: a real
                              -- select of that tab (flips any peek back).
                              , leafSelectTabE
                              -- A flipped/alerted pane opens its OWNING leksah
                              -- window's tab (not the session's first lw).
                              , attachWith (\(lws, tree) (s, w, _) ->
                                  maybe M.empty ("wide0" =:)
                                        (ownerTabKey lws tree s (Just w)))
                                  lwsTreeB flipPaneE
                              , attachWith (\(lws, tree) (s, w) ->
                                  maybe M.empty ("wide0" =:)
                                        (ownerTabKey lws tree s (Just w)))
                                  lwsTreeB alertTargetE
                              -- (Terminals-tree selections must NOT be listed
                              -- here: they come off 'tabE', which tabsWidget
                              -- produces from this very event — a same-frame
                              -- causality loop that leaves the window blank.
                              -- They select through 'openTabsE'/'moveTabTo'
                              -- and the shared-state echo, like every other
                              -- wide0 open.)
                              , ("wide0" =: PreferencesKey) <$ showPrefsE
                              , ("wide0" =: ShortcutsKey) <$ showShortcutsE
                              , ("wide0" =: TeamKey) <$ showTeamE
                              , ("wide0" =:) <$> welcomeOpenE
                              , ("wide0" =:) <$> newBrowserKeyE
                              , (\(d, b) -> "wide0" =: GitLogKey d b) <$> gitLogReqE
                              , ("wide0" =:) . ReviewKey <$> reviewReqE
                              , ("wide0" =: TasksKey) <$ tasksReqE
                              , (\(d, p) -> "wide0" =: PlanKey d p) <$> planReqE
                              , (\(d, p) -> "wide0" =: CompareKey d p) <$> compareReqE
                              -- Escape closed the find bar: re-select the active
                              -- pane's tab (a re-select of the already-visible
                              -- tab fires each widget's selectedE), which hands
                              -- the keyboard back to it — editors focus their
                              -- view, leksah windows run the forced reconcile.
                              , attachWithMaybe (\(vis, mk) _ -> do
                                    k <- mk
                                    a <- listToMaybe [ a | (a, k') <- M.toList vis
                                                         , k' == k ]
                                    Just (a =: k))
                                  (current ((,) <$> visibleTabsD <*> activePaneD))
                                  findHideE
                              , numSelTabE
                              -- Keep the wide0 visible tab in sync with the shared
                              -- per-window active tab (restore, or a tab moved to/from
                              -- this window changing what's active here).
                              , ("wide0" =:) <$> fmapMaybe id (updated wide0ActiveD)
                              -- Apply the seeded active tab on first build too:
                              -- 'updated' skips the initial value, so a restored or
                              -- background window (never focused → no wide0ActiveD
                              -- change) would otherwise leave its wide0 tab
                              -- visibility:hidden until it happened to change.
                              , ("wide0" =:) <$> fmapMaybe id (tag (current wide0ActiveD) restorePb)]
    -- wide0 membership/order/active for THIS window come from the shared
    -- per-window state (myWinD, bound in main's outer scope) — single source of
    -- truth in the shared MVar, so wide0 tabs can be owned by / moved between
    -- windows; the side/bottom-bar content is shared and rendered identically.
    --
    -- Order, though, is overlaid with a LOCAL activation MRU: the shared _wwWide0
    -- reorder happens via a modifyIDE_ (activateWide0, below), and relying on that
    -- write to fan out back to *this* window to re-derive the order is unreliable —
    -- the trigger fan-out can lag, drop, or deliver a stale snapshot to a busy or
    -- background window, so an activated pane would fail to float to the flipper /
    -- tab MRU front (even though the MVar, hence the saved session, is correct).
    -- So float this window's own activations (wide0ShownE) to the front locally
    -- and immediately; a healthy fan-out echo then just agrees.  Membership still
    -- comes from the shared state, so tabs moved to/from this window are respected.
    localWide0MruD <- foldDyn (\k ks -> k : filter (/= k) ks) [] wide0ShownE
    wide0OrderD  <- holdUniqDyn $
        (\ww mru ->
            let base     = _wwWide0 ww
                promoted = filter (`elem` base) mru
            in map (\k -> (k, Just ())) (promoted ++ filter (`notElem` promoted) base))
        <$> myWinD <*> localWide0MruD
    -- Default the visible editor to the MRU-front of this window's wide0 list when
    -- no active tab is recorded (_wwActive == Nothing while _wwWide0 is non-empty).
    -- That state arises when a window is restored with editors but no saved active
    -- tab (session "wwsActive": null) — e.g. after a ghci :reload window-recreate —
    -- where the restorePb seed below would otherwise select nothing, leaving the
    -- whole editor tab-bar unrendered and every editor body visibility:hidden.
    -- Showing the seeded tab runs activateWide0, so _wwActive self-heals on save.
    wide0ActiveD <- holdUniqDyn
        ((\ww -> maybe (listToMaybe (_wwWide0 ww)) Just (_wwActive ww)) <$> myWinD)
    -- The Metadata tree is soft-deleted (the `metadata` cabal flag): the key
    -- stays parseable in old sessions, but the pane is always off.  The
    -- post-build close still fires once so a stale tab restored from an old
    -- session (or carried by 'initialTabs' historically) is cleaned up.
    let metaOnD = constDyn False :: Dynamic t Bool
    metaPb  <- getPostBuild
    let metaOnE    = leftmost [ updated metaOnD, tag (current metaOnD) metaPb ]
        metaOpenE  = (MetadataKey =: ("tall", Just ())) <$ ffilter id  metaOnE
        metaCloseE = [MetadataKey]                      <$ ffilter not metaOnE
    -- A phone's window builds its side and bottom-bar panes only when they
    -- are first shown (see 'tabsWidget').
    remoteWin <- sample . current $
      (\ui -> maybe False _wwRemote (M.lookup wid (ui ^. webWindows))) <$> cUi ctx
    (recentTabs, tabE, visibleTabsD, activePaneD, tabCloseBtnE) <- tabsWidget
      remoteWin
      initialTabs
      initialVisibleTabs
      wide0OrderD
      metaOpenE   -- wide0 opens go through the shared state (moveTabTo), not here
      metaCloseE  -- wide0 closes go through the shared state (closeWide0), not here
      selectTabE
      setRecentE
      focusTabE
      leafPeekE   -- ⌘-drag pane move: peek a hovered tab (visible, not active)
      mkTabButtons
      (\k selectedE _v -> do
        let toDM x = fmap (DM.singleton x . Identity)
        case k of
          WorkspaceKey   -> (\(projE, termE) -> mergeWith DM.union
                                [toDM WorkspaceTab projE, toDM TerminalsTab termE])
                              <$> workspaceWidget ctx serverStatesD treeHighlightD treeRevealD
          ErrorsKey      -> toDM ErrorsTab <$> errorsWidget ctx allE (paneFind ErrorsKey) (paneMoveE "errors") (paneActivateE "errors")
          LogKey         -> toDM LogTab <$> logWidget ctx (paneFind LogKey) (paneMoveE "log") (paneActivateE "log")
          GrepKey        -> toDM GrepTab <$> grepWidget grepResultsD (paneFind GrepKey)
          TerminalsKey   -> toDM TerminalsTab <$> terminalsWidget activeTermD attentionD remoteHostsD hostTreesD
                              ((rcStartup . cfgRemote) <$> prefsD) hiddenWinsD
                              ((map wolHost . rcWake . cfgRemote) <$> prefsD)
          LeksahWinKey n -> toDM TerminalTab <$> do
              -- A leksah window: its native split tree of panes (whole tmux
              -- windows and/or native views).  Session-backed windows render
              -- through the CC widget (a control client on the session);
              -- SESSIONLESS ones (pure views, from tab materialization) get
              -- the lightweight renderer.  A window binds a session at most
              -- once (⌘D creating its first terminal), rebuilding the widget
              -- then — the ⌘D pipeline saves a dirty editor view first.
              lwSessD <- holdUniqDyn
                  ((\i -> M.lookup n (i ^. leksahWindows) >>= lwSession) <$> ide)
              evE <- dyn $ ffor lwSessD $ \case
                  Nothing  -> never <$ sessionlessLwWidget ctx n selectedE leafViewW
                  Just sid -> terminalCCWidget ctx n sid selectedE leafViewW
                                  closeMenuD renderCloseMenu
              switchHold never evE
          TerminalKey n  -> toDM TerminalTab <$> do
              -- RETAINED for remote (ssh://) sessions and the classic PTY /
              -- browser-demo paths: local control-mode terminals are
              -- 'LeksahWinKey' tabs now.  Control mode (-CC) vs classic PTY
              -- attach is decided when the tab is created.
              cm <- tcControlMode . cfgTerminal <$> sample (current prefsD)
              -- Control mode needs tmux, which has no Windows build; there the
              -- classic ConPTY-backed widget is the only option.
              let useCC = tmuxSupported && (cm || "ssh://" `T.isPrefixOf` n)
              if useCC
                then terminalCCWidget ctx n n selectedE leafViewW
                         closeMenuD renderCloseMenu
                else terminalWidget ctx n selectedE
          -- Tombstone: MetadataKey stays parseable in old sessions (the
          -- metadata feature is deleted); renders nothing and the post-build
          -- close event prunes any restored tab.
          MetadataKey    -> toDM MetadataTab <$> (never <$ blank)
          -- The agents in flip-MRU order (the flipper's: the active pane
          -- first) — the Agents pane's top card, and its tie-break within a
          -- state group.
          AgentsKey      -> toDM AgentsTab <$> (agentsWidget ctx =<< holdUniqDyn
            ((\mru tree lws -> nubOrd
                [ a | item <- mru, a <- case item of
                    FlipPane s w p ->
                      [ a' | Just (_, wins) <- [M.lookup s tree]
                           , win <- wins, twIndex win == w
                           , pn <- twPanes win, tpIndex pn == p
                           , Just a' <- [tpAgentName pn] ]
                    -- A leksah window's tab brought to the front (a launch,
                    -- a flip): the agent in its focused window's active pane
                    -- — known as soon as the tree has that window, which for
                    -- one on another host can come a moment after the tab.
                    FlipTab (LeksahWinKey lwi) ->
                      [ a' | Just lw <- [M.lookup lwi lws]
                           , Just win <- [lwFocusedWindow tree lw]
                           , pn <- take 1 (filter tpActive (twPanes win) ++ twPanes win)
                           , Just a' <- [tpAgentName pn] ]
                    _ -> [] ])
              <$> flipMruD <*> allTreeD <*> leksahWindowsD'))
          ChangesKey     -> toDM ChangesTab <$> changesWidget ctx (paneFind ChangesKey)
          PreferencesKey -> toDM PreferencesTab <$> preferencesWidget ctx
          TeamKey        -> toDM TeamTab <$> teamWidget
          ManagerKey     -> toDM ManagerTab <$> managerWidget
          ShortcutsKey   -> toDM ShortcutsTab <$> withTabFont k (shortcutsWidget ctx)
          -- ('withTabFont' is fixed at @Event t ()@ by its other uses, so the
          -- Welcome's requests come out through a trigger.)
          WelcomeKey _   -> do
              (welcomeE, fireWelcome) <- newTriggerEvent
              _ <- withTabFont k $ do
                reqE <- welcomeWidget ctx selectedE recentFilesD
                performEvent_ ((\r -> liftIO (fireWelcome r >> fireWelcomeReq r)) <$> reqE)
                return never
              return (toDM WelcomeTab welcomeE)
          BrowserKey n   -> toDM BrowserTab <$>
              withTabFont k (browserWidget n selectedE (constDyn True))
          GitLogKey d b  -> toDM GitLogTab <$> do
              -- Same editor-backend pref as file tabs (decided at creation).
              mon <- useMonaco <$> sample (current prefsD)
              withTabFont k $ gitLogWidget mon d b
          ReviewKey d    -> toDM ReviewTab <$> do
              mon <- useMonaco <$> sample (current prefsD)
              withTabFont k $ reviewWidget mon d
          TasksKey       -> toDM TasksTab <$> do
              seed <- liftIO (readIORef tasksSeedRef)
              tasksWidget seed
          PlanKey d p    -> toDM PlanTab <$> planWidget d (T.unpack p) selectedE
          CompareKey d p -> toDM CompareTab <$> do
              mon <- useMonaco <$> sample (current prefsD)
              compareWidget mon d p selectedE
          EditorKey file -> toDM EditorTab <$>
              withTabFont k (makeEditor file selectedE (constDyn True)))
    -- The active pane became a wide0 tab THIS window owns: float it to the MRU
    -- front / mark it active in the shared state (ignored for side/bottom tabs and
    -- for tabs owned by other windows).
    --
    -- Only activations that DISAGREE with the shared active tab are written
    -- back.  Every Cell write reaches this window as its own queued snapshot,
    -- and showing a snapshot's active tab moves activePaneD too — so echoing
    -- those replays stale snapshots back into the cell, where each write
    -- queues another stale snapshot.  Two writes in flight at once (⌘D on an
    -- editor: close → fallback tab active, then the new lw tab active) then
    -- flip the window between the two tabs forever, dozens of times a second.
    -- The shared value is sampled promptly: the selection it drives lands in
    -- the same frame.  The local MRU still floats every shown tab
    -- (wide0ShownE), so cross-window flips order the tab bar as before.
    let wide0ShownE = attachWithMaybe
          (\ord mk -> case mk of
                        Just k | k `elem` map fst ord -> Just k
                        _                             -> Nothing)
          (current wide0OrderD) (updated activePaneD)
        wide0ActivateE = attachPromptlyDynWithMaybe
          (\shared k -> if shared == Just k then Nothing else Just k)
          wide0ActiveD wide0ShownE
    performEvent_ $ ffor (updated activePaneD) $ \mk -> do
        wlog wid ("activePane -> " <> show mk)
        focusLog ("[" <> show wid <> "] activePaneD -> " <> show mk)
    performEvent_ $ ffor wide0ActivateE $ \k -> do
        wlog wid ("wide0Activate " <> show k <> " (modifyIDE_ activateWide0)")
        focusLog ("[" <> show wid <> "] wide0Activate " <> show k)
    performEvent_ $ ffor (updated wide0OrderD) $ \o -> wlog wid ("wide0Order = " <> show (map fst o))
    -- Edit ▸ Find (toolbar button / menu item) toggles the find bar; showing it
    -- focuses its text input.  It starts hidden.  The native macOS menu routes
    -- here via a background thread draining the find-toggle bridge.
    (findBridgeE, fireFindReq) <- newTriggerEvent
    -- All five window-scoped bridges (close/save/find/prefs/open-file) are now
    -- defined; register this window's triggers so the process-wide drains
    -- (started in 'newIDE') can route each token to the frontmost window.
    liftIO $ registerWindowBridge wid WindowBridge
      { wbClose = fireCloseReq ()
      , wbSave  = fireSaveReq
      , wbFind  = fireFindReq ()
      , wbPrefs = firePrefsReq ()
      , wbShortcuts = fireShortcutsReq ()
      , wbBrowser = fireBrowserReq ()
      , wbKeymap = fireKeymapCmd
      -- A workspace file opens as the workspace, anything else as an editor
      -- tab — whichever way it arrived: Finder / Dock (the open-documents
      -- Apple Event), File ▸ Open…, Open Recent or `leksah-cmd editor open`.
      , wbOpenedFile = \fp -> if isWorkspaceFile fp
          then void . forkIO $ getGlobalApp >>= mapM_ (`openPickedWorkspace` fp)
          else fireOpenedFile fp
      , wbRegionGrab = fireRegionGrab
      , wbAIAction = fireAIAction
      , wbNewLw = fireNewLwReq
      , wbFontConvert = fireFontConv
      , wbConsolidate = fireConsolidateReq
      , wbGitLog = fireGitLogReq
      , wbReview = fireReviewReq
        -- The seed ref belongs to the window that will show the pane, so the
        -- write rides along with the trigger rather than living in the drain.
      , wbTasks = \d -> writeIORef tasksSeedRef d >> fireTasksReq ()
      , wbPlanReview = firePlanReq
      , wbCompare = fireCompareReq
      , wbToggleTransparency = fireToggleTrans ()
      , wbSnap = fireSnapReq
      , wbConvert = fireConvertReq
      , wbSplitOpen = fireSplitOpen
      , wbAddProject = fireAddProjectReq
      , wbPickedPath = firePickedPath
      , wbNewWorktree = fireNewWtReq
      , wbAddServer = fireAddServerReq ()
      , wbPairPhone = firePairPhoneReq ()
      , wbRemoteSettings = fireRemoteSettingsReq
      }
    -- Toolbar/menu Find toggles the bar; Cmd+F (keymap) always shows + focuses it.
    let findToggleE = leftmost
          [ fmapMaybe (\case CommandFind -> Just (); _ -> Nothing) panelCmdE
          , findBridgeE ]
        findShowE = fmapMaybe (\e -> case e ^? _KeymapCommand of
                                       Just CommandFind -> Just (); _ -> Nothing) keymapE
    findbarVisibleD <- foldDyn ($) False $ leftmost
        [ not <$ findToggleE, const True <$ findShowE
        -- Escape in the bar hides it (the keyboard handback is the re-select
        -- arm in selectTabE above).
        , const False <$ findHideE ]
    -- Focus the find input whenever the bar newly shows, and on every Cmd+F.
    performEvent_ $ ffor (leftmost
        [ () <$ findShowE
        , fmapMaybe (\v -> if v then Just () else Nothing) (updated findbarVisibleD) ]) $ \_ ->
      liftJSM . void $ jsg ("window" :: Text) ^. js0 ("leksahFocusFind" :: Text)
    findbarE   <- findbarWidget activePaneD findbarVisibleD
    let findHideE = fmapMaybe (\case FindHide -> Just (); _ -> Nothing) findbarE
    -- Remote-activity feed for the statusbar: every time a remote (ssh) op
    -- starts/finishes, RemoteExec signals on 'remoteInFlightChanged'; re-read
    -- the per-host in-flight counts and push them in.  Off the frame thread.
    (remoteActE, fireRemoteAct) <- newTriggerEvent
    -- BROADCAST (not routed): every window's statusbar shows this, so each
    -- takes its own reading copy.  A shared 'Chan' gave each poke to one
    -- window and left the others' indicators stale.
    remoteActChan <- liftIO dupRemoteInFlight
    _ <- liftIO . forkInCurrentScope . forever $
            atomically (readTChan remoteActChan)
              >> readTVarIO remoteInFlight >>= fireRemoteAct
    remoteActD <- holdDyn M.empty remoteActE
    statusbarE <- statusbarWidget ctx remoteActD

    -- The virtualized list panes (Errors/Log) can't be driven by DOM roving (off-
    -- screen rows aren't in the DOM), so the keyboard handler (listNavJs) calls
    -- back into reflex through these registered window callbacks, which move the
    -- pane's selection index / activate the selected row.
    (listMoveE, fireListMove)         <- newTriggerEvent
    (listActivateE, fireListActivate) <- newTriggerEvent
    -- focusin on any tab body reports its show-key here (see focusTabJs), moving
    -- that tab to the front of the MRU/flipper order.
    (focusTabE, fireFocusTab)         <- newTriggerEvent
    -- A mouse-down or ⌃B inside a terminal may have changed the active tmux pane
    -- (see leksahTermActivityJs); this asks the pane tree to be re-read.
    (termActivityE, fireTermActivity) <- newTriggerEvent
    -- A pane click, published by the global mousedown listener (termActivityJs)
    -- as a tmux pane id.  A leksah-owned pane-recency signal: it fires only for
    -- a real click in THIS leksah window, never for a control-mode broadcast, so
    -- it floats exactly the clicked pane to the flipper MRU.  Consumed in the MRU
    -- block above via MonadFix (defined here next to its sibling term listeners).
    (jsPaneFocusE, fireJsPaneFocus) <- newTriggerEvent
    -- C-b w in a terminal (intercepted by window.LeksahTmux, dispatched via the
    -- window.leksahTmuxKey callback below) activates THIS window's Terminals side
    -- pane.  A per-window trigger, not a global Chan, so the activation lands in
    -- the window whose terminal received the key.  Consumed by numSelTabE above.
    (activateTerminalsE, fireActivateTerminals) <- newTriggerEvent
    listNavPb <- getPostBuild
    performEvent_ $ ffor listNavPb $ \_ -> liftJSM $ do
        w <- jsg ("window" :: Text)
        _ <- w ^. jss ("leksahListMove" :: Text) (fun $ \_ _ args -> case args of
                (paneV:dirV:_) -> do
                    pane <- valToText paneV
                    dir  <- valToText dirV
                    liftIO $ fireListMove (pane, dir == ("down" :: Text))
                _ -> return ())
        _ <- w ^. jss ("leksahListActivate" :: Text) (fun $ \_ _ args -> case args of
                (paneV:_) -> do
                    pane <- valToText paneV
                    focusLog ("[" <> show wid <> "] JS leksahListActivate " <> T.unpack pane)
                    liftIO (fireListActivate pane)
                _ -> return ())
        -- These two are asynchronous: JS gets nothing back from them and
        -- doesn't need them done before it goes on, and they fire on
        -- ordinary use (a focus change, terminal output), where a
        -- synchronous callback is a blocking round trip on a phone.
        _ <- w ^. jss ("leksahFocusTab" :: Text) (asyncFunction $ \_ _ args -> case args of
                (kV:_) -> do
                    k <- valToText kV
                    focusLog ("[" <> show wid <> "] JS leksahFocusTab (focusin) " <> T.unpack k)
                    liftIO (fireFocusTab k)
                _ -> return ())
        _ <- w ^. jss ("leksahTermActivity" :: Text) (asyncFunction $ \_ _ _ -> liftIO (fireTermActivity ()))
        -- ⌘-drag pane move (leafDragJs): peek a hovered wide0 tab / the one
        -- drop-or-cancel payload.  Per-window globals — the gesture happens
        -- entirely inside one OS window.
        _ <- w ^. jss ("leksahLeafPeek" :: Text) (fun $ \_ _ args -> case args of
                (kV:_) -> valToText kV >>= liftIO . fireLeafPeekReq
                _ -> return ())
        _ <- w ^. jss ("leksahLeafDrop" :: Text) (fun $ \_ _ args -> case args of
                (jV:_) -> valToText jV >>= liftIO . fireLeafDrop
                _ -> return ())
        -- A cross-window move in flight: the owner republishes the pointer
        -- (screen coords) into the shared model, from where every OTHER window
        -- is handed it and answers with its own candidate.  An empty source
        -- string ends it.
        _ <- w ^. jss ("leksahLeafDragMove" :: Text) (fun $ \_ _ args -> case args of
                (msgV:_) -> do
                    msg <- valToText msgV
                    liftIO . withApp $ \app ->
                        modifyCell (appUi app) $ dragPreview .~
                          (if T.null msg then Nothing else Just msg)
                _ -> return ())
        _ <- w ^. jss ("leksahPaneFocus" :: Text) (fun $ \_ _ args -> case args of
                (pV:_) -> do
                    pid <- valToText pV
                    focusLog ("[" <> show wid <> "] JS leksahPaneFocus " <> T.unpack pid)
                    liftIO (fireJsPaneFocus pid)
                _ -> return ())
        -- Open a file in an editor tab from page JS, via the same bridge the
        -- native Open dialogs use (routes to the frontmost window).  The
        -- browser demo's hosting page uses this (e.g. to open the sample
        -- project's Main.hs), and it works on every front end.
        _ <- w ^. jss ("leksahOpenFile" :: Text) (fun $ \_ _ args -> case args of
                (fpV:_) -> do
                    fp <- valToText fpV
                    liftIO $ deliverOpenedFile (T.unpack fp)
                _ -> return ())
        -- The tmux C-b prefix interceptor (window.LeksahTmux) hands the key that
        -- followed C-b here: 'w' shows this window's Terminals pane, the rest run
        -- the tmux command on the active terminal (see dispatchTmuxPrefix).
        _ <- w ^. jss ("leksahTmuxKey" :: Text) (fun $ \_ _ args -> case args of
                (tokV:_) -> do
                    tok <- valToText tokV
                    liftIO $ if tok == ("w" :: Text)
                               then fireActivateTerminals ()
                               else dispatchTmuxPrefix tok
                _ -> return ())
        -- Bridge proof hooks (UI-split stage 1, see IDE.Web.Bridge).
        -- leksahBridgeTest(name, argsJson) drives the FRONTEND end from page
        -- JS (Promise + window.leksahBridgeLast for `leksah-cmd js eval`);
        -- __leksahBridgeNotify(msg) pokes the BACKEND end into calling the
        -- frontend's showNotification — both directions testable from a shell.
        bridgeCtx <- askJSM
        let bridgeTestJs = T.unlines
              [ "window.__leksahBridgeToast = function(msg){"
              , "  var d = document.createElement('div');"
              , "  d.className = 'leksah-bridge-toast'; d.textContent = msg;"
              , "  d.style.cssText = 'position:fixed;bottom:20px;right:20px;background:var(--leksah-surface);color:var(--leksah-fg);padding:10px 16px;border-radius:6px;z-index:99999;font-family:sans-serif;box-shadow:0 2px 8px var(--leksah-shadow-drop)';"
              , "  document.body.appendChild(d); setTimeout(function(){ d.remove(); }, 4000);"
              , "};"
              , "window.__lbtPend = {}; window.__lbtNext = 1; window.leksahBridgeLast = null;"
              , "window.leksahBridgeTest = function(name, argsJson){"
              , "  return new Promise(function(res, rej){"
              , "    var id = window.__lbtNext++;"
              , "    window.__lbtPend[id] = { res: res, rej: rej };"
              , "    window.__leksahBridgeTestGo(id, name, argsJson === undefined ? null : argsJson);"
              , "  });"
              , "};"
              , "window.__leksahBridgeTestDone = function(id, ok, json){"
              , "  window.leksahBridgeLast = { id: id, ok: ok, result: json };"
              , "  var p = window.__lbtPend[id]; delete window.__lbtPend[id];"
              , "  if (p) { (ok ? p.res : p.rej)(json); }"
              , "};"
              ]
        _ <- eval bridgeTestJs
        liftIO $ getFrontendBridge >>= mapM_ (\feBr ->
            expose feBr "showNotification" $ \bargs -> do
                let msg = case bargs of
                        (BText t : _)          -> t
                        (BJson (A.String t):_) -> t
                        _                      -> "leksah bridge notification"
                (`runJSM` bridgeCtx) . void $
                    jsg ("window" :: Text) ^. js1 ("__leksahBridgeToast" :: Text) msg
                return BNull)
        _ <- w ^. jss ("__leksahBridgeTestGo" :: Text) (fun $ \_ _ args -> case args of
                (idV:nameV:argsJsonV:_) -> do
                    tid <- valToNumber idV
                    name <- valToText nameV
                    argsJson <- valToText argsJsonV
                    liftIO . void . forkIO $ do
                        mfe <- getFrontendBridge
                        (ok, out) <- case mfe of
                            Nothing -> return (False, "no frontend bridge end")
                            Just feBr -> do
                                -- one JSON value → the matching scalar
                                -- BridgeValue (so both exposeJSON and
                                -- BText-shaped endpoints accept it)
                                let vargs = case decodeStrict' (encodeUtf8 argsJson) of
                                        Nothing              -> []
                                        Just A.Null          -> []
                                        Just (A.String t)    -> [BText t]
                                        Just (A.Bool b)      -> [BBool b]
                                        Just v               -> [BJson v]
                                r <- call feBr name vargs
                                return $ case r of
                                    Right v -> (True, encodeValue1 v)
                                    Left e  -> (False, T.pack (show e))
                        (`runJSM` bridgeCtx) . void $
                            jsg ("window" :: Text) ^. js3 ("__leksahBridgeTestDone" :: Text)
                                tid ok out
                _ -> return ())
        _ <- w ^. jss ("__leksahBridgeNotify" :: Text) (fun $ \_ _ args -> case args of
                (msgV:_) -> do
                    msg <- valToText msgV
                    liftIO . void . forkIO $ getBackendBridge >>= mapM_ (\beBr ->
                        void $ call beBr "showNotification" [BText msg])
                _ -> return ())
        return ()
    -- Mirror the tmuxInterceptPrefix pref into window.LeksahTmux.enabled so the
    -- JS interceptor turns on/off the instant the menu toggle flips it (and on
    -- first build, since 'updated' skips the initial value).
    tmuxInterceptD <- holdUniqDyn (tcTmuxPrefix . cfgTerminal <$> prefsD)
    tmuxEnabledPb  <- getPostBuild
    performEvent_ $ ffor (leftmost [ updated tmuxInterceptD
                                   , tag (current tmuxInterceptD) tmuxEnabledPb ]) $ \on ->
        liftJSM . void $ jsg ("LeksahTmux" :: Text) ^. jss ("enabled" :: Text) on
    let paneMoveE p   = fmapMaybe (\(pane, dir) -> if pane == p then Just dir else Nothing) listMoveE
        paneActivateE p = fmapMaybe (\pane -> if pane == p then Just () else Nothing) listActivateE

    -- Activating a side ("tall") or bottom ("wide1") pane gives its list keyboard
    -- focus.  We don't change the bar's visibility pref: an auto-hidden bar is
    -- kept open purely by focus (the autohide CSS reveals on :focus-within, just
    -- like :hover — see Layout.hs), so it collapses again on its own once focus
    -- leaves.  Keyed off activePaneD (mouse-down) and the flipper (flipE) — the
    -- flipper is the only way to reach an auto-hidden pane (its tab buttons are
    -- collapsed out of view), so it must be a focus trigger here too.
    let sideBottomOf = \case
            WorkspaceKey -> Just ("tall"  :: Text, ".workspace" :: Text)
            MetadataKey  -> Just ("tall",  ".metadata")
            TerminalsKey -> Just ("tall",  ".terminals")
            AgentsKey    -> Just ("tall",  ".agents-pane")
            ErrorsKey    -> Just ("wide1", ".errors")
            LogKey       -> Just ("wide1", ".log")
            GrepKey      -> Just ("wide1", ".grep")
            ChangesKey   -> Just ("wide1", ".changes")
            ManagerKey   -> Just ("wide1", ".manager")
            _            -> Nothing
        -- A side/bottom pane becomes active either by mouse-down in its body
        -- (activePaneD) or by the flipper selecting its tab (flipE).  The flipper
        -- is the *only* way to reach a hidden pane (its tab buttons are display:none
        -- while the bar is collapsed), so it must be a trigger here too — keying
        -- off activePaneD alone (mouse-down only) left flipped-to panes hidden.
        activatedPaneE = fmapMaybe sideBottomOf $ leftmost
            [ fmapMaybe id (updated activePaneD)
            , fmapMaybe (listToMaybe . M.elems) flipTabE
            , fmapMaybe (listToMaybe . M.elems) welcomePaneE
            -- ⌥⌘N / ⌃⌘N navigation focuses the pane it shows, like the flipper.
            , fmapMaybe (listToMaybe . M.elems) numSelTabE ]
    performEvent_ $ ffor activatedPaneE $ \(_, sel) -> do
        focusLog ("[" <> show wid <> "] activatedPaneE -> leksahFocusPane " <> T.unpack sel)
        liftJSM . void $ jsg ("window" :: Text) ^. js1 ("leksahFocusPane" :: Text) sel

    -- Persist the session (open files, open terminals, visible tabs) whenever it
    -- changes, but only once the saved session has been restored, so the initial
    -- (empty) state can't clobber the file before we've read it.  Debounced so a
    -- burst of restore/open events collapses into a single write.
    restoredFlagD <- holdDyn False (True <$ restoreE)
    -- Hidden windows from the session file ('wsHidden'): each one is applied
    -- once the live tree shows its session with the SAME window at that index
    -- (a session id and index can be reused after tmux restarts); a session
    -- the tree shows without it drops the entry.  Until then it stays pending
    -- — and saved — e.g. while its remote host is unreachable.
    hiddenPendingD <- foldDyn ($) [] $ leftmost
        [ const . fromMaybe [] . (>>= wsHidden) . fst <$> restoreE
        , (\tree -> filter (\(s, _, _) -> not (s `M.member` tree))) <$> updated allTreeD ]
    let hiddenConfirmE = attachWithMaybe (\pending tree ->
            let ok = [ (s, i) | (s, i, w) <- pending, Just (_, wins) <- [M.lookup s tree]
                              , any (\x -> twIndex x == i && (T.null w || twId x == w)) wins ]
            in if null ok then Nothing else Just ok)
          (current hiddenPendingD) (updated allTreeD)
    -- Servers marked "Open at Startup" (Terminals tree, a server's menu): its
    -- default session opens as a leksah window once the saved session is back
    -- — unless a window (or a nested child) on that server was restored.
    -- Once, from the active OS window; a little after the restore so the
    -- model has settled.
    startupOpenE <- delay 2 =<< headE (gate (current isActiveD) restoreE)
    performEvent_ $ ffor (tag ((,) <$> current prefsD <*> current leksahWindowsD') startupOpenE) $
        \(p, lws) -> liftIO . forM_ (rcStartup (cfgRemote p)) $ \h ->
          unless (any ((== SshServer h) . windowServer) (M.elems lws)) $
            requestRemoteTerm h
    -- Only the ACTIVE window's network persists the session: its visibleTabsD is
    -- the one saved as the shared side/bottom selection, and the per-window wide0
    -- + visibility all come from the shared '_webWindows', so any single window
    -- writes the full multi-window layout.  Gating to one avoids N racing writers.
    isActiveD   <- holdUniqDyn ((== Just wid) . _activeWindow <$> ide)
    -- The Preferences, Shortcuts and Welcome panes are transient — never
    -- save/restore them as open tabs.  (Welcome is re-minted on demand by the
    -- never-empty-window rule, so a window that held only one comes back with
    -- a fresh one rather than a stale id.)
    let notPrefs k = case k of
          PreferencesKey -> False
          ShortcutsKey   -> False
          TeamKey        -> False
          WelcomeKey{}   -> False
          _              -> True
    leksahWindowsD <- holdUniqDyn ((^. leksahWindows) <$> ide)
    paneAID <- holdUniqDyn ((^. paneAISession) <$> ide)
    tabFontD' <- holdUniqDyn ((^. tabFontSize) <$> ide)
    -- The hidden windows with their window ids, for the session file (see
    -- 'wsHidden').
    -- Entries restored but not yet confirmed by the tree are kept as they were
    -- (a write before the tree answers must not drop them).
    hiddenSaveD <- holdUniqDyn $ (\hidden pending tree ->
        [ (s, idx, maybe "" twId (M.lookup s tree >>= find ((== idx) . twIndex) . snd))
        | (s, idx) <- S.toList hidden ]
        ++ [ p | p@(s, idx, _) <- pending, not ((s, idx) `S.member` hidden) ])
        <$> hiddenWinsD <*> hiddenPendingD <*> allTreeD
    sessionD <- holdUniqDyn $
      (\wins vis recF lws mru paneAI tabFonts projRecents hiddenSave wsFile ->
          WebSession 6
            [ WebWindowSession (filter notPrefs (_wwWide0 ww)) (_wwActive ww)
                               (_wwTall ww) (_wwWide1 ww) (Just (_wwZoom ww))
            | ww <- sessionWindows wins ]
            (M.toList (M.filterWithKey (\a k -> a /= "wide0" && notPrefs k) vis))
            (Just recF)
            -- v6: SESSIONLESS leksah windows (pure native views) persist
            -- here; session-backed ones live on their tmux session as
            -- @leksah_layout v2 — LOCAL sessions only.  A window on a REMOTE
            -- session (@ssh://host#$N@) is kept here too, so restoring it needs
            -- no ssh round trip at startup (its host may well be unreachable).
            (Just [ (i, lw) | (i, lw) <- M.toAscList lws
                  , maybe True ((/= LocalServer) . serverOfTabKey) (lwSession lw) ])
            (Just mru)
            -- Explicit per-pane AI-session bindings; the derived ones are
            -- recomputed from the live sessions on demand, so only these need
            -- saving.
            (Just (M.toAscList paneAI))
            -- Per-TAB font overrides; the per-LEAF ones ride their leksah
            -- window's layout instead (@leksah_layout / wsLeksahWindows).
            (Just (M.toAscList tabFonts))
            -- Add Project…'s MRU inputs.
            (Just projRecents)
            -- Hidden tmux windows (confirmed against the tree on restore).
            (Just hiddenSave)
            -- The open workspace, reopened at start-up.
            wsFile)
        <$> webWindowsD <*> visibleTabsD <*> recentFilesD <*> leksahWindowsD
        <*> flipMruD <*> paneAID <*> tabFontD' <*> projectRecentsD
        <*> hiddenSaveD <*> (view wsPath <$> cWs ctx)
    let writeGateD = (&&) <$> restoredFlagD <*> isActiveD
        -- Gate on the gate's UPDATED value, not 'current': when a window closes,
        -- the survivor becomes the writer in the SAME update that drops the
        -- closed window from 'sessionD', and @gate (current …)@ saw "not the
        -- writer yet" and lost exactly that change — the closed window stayed
        -- in web-session.json and came back (as an empty Welcome window) on
        -- the next launch.  Becoming the writer now also saves, which is
        -- harmless (debounced, same content).
        gatedUpdates :: forall a. Dynamic t a -> Event t a
        gatedUpdates d = fmapMaybe (\(ok, v) -> if ok then Just v else Nothing)
                           (updated ((,) <$> writeGateD <*> d))
    saveSessE <- debounce (1 :: NominalDiffTime) (gatedUpdates sessionD)
    -- Once this instance has initiated a handoff, stop writing the session — the
    -- successor has restored it and is now the authoritative writer (otherwise
    -- the retiring old instance races the successor on the same file).
    performEvent_ $ ffor saveSessE $ \s -> liftIO $
        handingOff >>= \ho -> when (not ho) (writeWebSession s)
    -- Handoff flush: 'requestHandoff' fires these (via registerSessionFlush) to
    -- force the CURRENT session to disk before the successor launches, so it
    -- restores the up-to-date flipper/tab/layout state.  Only the active window
    -- actually writes (the same single-writer rule as the debounced saver) and
    -- signals completion back to the waiting 'flushSessionAndWait'.
    (flushE, fireFlush) <- newTriggerEvent
    liftIO $ registerSessionFlush (fireFlush ())
    performEvent_ $ ffor (gate (current isActiveD) flushE) $ \_ -> do
        s   <- sample (current sessionD)
        lws <- sample (current leksahWindowsD)
        liftIO $ do
            writeWebSession s
            -- Zero-downtime handoff: the successor restores the leksah
            -- windows from the tmux sessions' @leksah_layout options, so any
            -- edit still sitting in the 1s write-back debounce must land NOW
            -- (saveSessionLayouts is idempotent; unchanged sessions just get
            -- the same option value again).
            sequence_ [ saveSessionLayouts sid grp
                      | (sid, grp) <- M.toList (lwsBySession lws) ]
            signalSessionFlushDone

    -- Leksah windows ('_leksahWindows'): reconcile against the live LOCAL
    -- sessions on every pane-tree poll — dead tmux windows drop out
    -- (collapsing their splits), emptied leksah windows disappear, stray
    -- tmux windows are wrapped in new leksah windows — and keep the wide0
    -- tab lists in step (a removed window's tab goes; a new window's tab is
    -- appended to the OS window already showing that session, else the
    -- active one).  Gated to the active window (the reconcile is idempotent,
    -- but N windows would race N identical 'modifyIDE_'s) and to a NON-EMPTY
    -- tree: an empty map means tmux didn't answer, never that every session
    -- died.  The changed check runs against a snapshot, but the mutation
    -- recomputes from the live IDE inside 'modifyIDE_', so a racing layout
    -- edit can't be clobbered.
    let applyReconcile fresh tree i =
          let viewOwned = viewLeafSessions (i ^. leksahWindows)
              liveBySession = M.fromList
                [ (sid, map twId wins)
                | (sid, (_, wins)) <- M.toList tree
                , not ("ssh://" `T.isPrefixOf` sid)
                , not (sid `S.member` viewOwned) ]
              hiddenIds = S.fromList
                [ twId w
                | (sid, (_, wins)) <- M.toList tree
                , w <- wins
                , (sid, twIndex w) `S.member` (i ^. hiddenWindows) ]
              (lws', next') = reconcileWindows liveBySession hiddenIds mempty fresh
                                (i ^. nextLeksahWin) (i ^. leksahWindows)
          in syncLwTabs (i & leksahWindows .~ lws' & nextLeksahWin .~ next')
        applyRemoteReconcile fresh trees i0 =
          let step i (host, (reachable, tree))
                | not reachable = i
                | otherwise =
                    let raw = M.fromList [ (sid, map twId wins)
                                         | (sid, (_, wins)) <- M.toList tree ]
                        q = qualifyTmuxId (SshServer host)
                        -- "Hide Window" on a remote pane: (its qualified
                        -- session, window index), as for a local one
                        hiddenIds = S.fromList
                          [ q (twId w)
                          | (sid, (_, wins)) <- M.toList tree, w <- wins
                          , (q sid, twIndex w) `S.member` (i ^. hiddenWindows) ]
                        (lws', next') = reconcileRemoteHost host raw hiddenIds fresh
                                          (i ^. nextLeksahWin) (i ^. leksahWindows)
                    in i & leksahWindows .~ lws' & nextLeksahWin .~ next'
              i1 = foldl' step i0 (M.toList trees)
          in if i1 ^. leksahWindows == i0 ^. leksahWindows then i0 else syncLwTabs i1
        -- (syncLwTabs — the tab-list/window-map consistency pass — is a
        -- top-level function now: the ⌘-drag cross-window move composes it
        -- after 'moveLeafAcross' too.)
    -- The freshly minted sessions are read per pass ('freshSessionsFor'):
    -- once here for the changed check, and again by the mutation itself
    -- (below), immediately before its cell write, so a mint landing between
    -- the two is still protected.
    reconcileTreeE <- performEvent $
        ffor (gate (current isActiveD) (ffilter (not . M.null)
               (leftmost [ updated paneTreeD
                         -- a hide/un-hide changes the outcome without any
                         -- change to the tree
                         , tag (current paneTreeD) (updated hiddenWinsD) ]))) $
          \tree -> liftIO $ do
            fresh <- freshSessionsFor
            unless (S.null fresh) $ do
              armed <- atomicModifyIORef' graceEndArmed (\a -> (True, a))
              unless armed . void . forkIO $ do
                threadDelay 10500000   -- just past the 10s grace
                writeIORef graceEndArmed False
                fireGraceEnd ()
            return (fresh, tree)
    let needsReconcileE = attachWithMaybe
          (\i (fresh, tree) ->
              let i' = applyReconcile fresh tree i
              in if i' ^. leksahWindows == i ^. leksahWindows
                    && i' ^. webWindows == i ^. webWindows
                   then Nothing else Just tree)
          (current ide)
          reconcileTreeE
    -- Skip the pass while a minimal-path conversion has tmux surgery in
    -- flight: its break-pane children must not be adopted as strays before
    -- the converting leksah window claims them.
    needsReconcileGatedE <- fmap (fmapMaybe id) . performEvent $
        ffor needsReconcileE $ \tree -> liftIO $ do
            busy <- conversionActive
            return (if busy then Nothing else Just tree)
    -- (The modifyIDE_ itself rides the IDEAction event stream with the other
    -- shared-state mutations — see the mconcat block below.)
    -- …and mirror changed session-backed windows back onto their tmux
    -- sessions (@leksah_layout v2), debounced like the web-session saver,
    -- with an encoded-value cache so only sessions whose windows actually
    -- changed get a set-option.  (Sessionless windows ride 'sessionD'.)
    layoutSaveE <- debounce (1 :: NominalDiffTime) (gatedUpdates leksahWindowsD)
    lastLayoutWrites <- liftIO $ newIORef M.empty
    performEvent_ $ ffor layoutSaveE $ \lws -> liftIO . void . forkIO $ do
        let bySess = lwsBySession lws
            enc = fmap encodeLayoutOption bySess
        prev <- atomicModifyIORef' lastLayoutWrites (\p -> (enc, p))
        sequence_ [ saveSessionLayouts sid grp
                  | (sid, e) <- M.toList enc
                  , M.lookup sid prev /= Just e
                  , Just grp <- [M.lookup sid bySess] ]

    -- Persist preference toggles (toolbar buttons: show hidden/ignored files,
    -- build flags, ...) so they survive a restart.  They already load at startup
    -- via readSettings; here we write them back on change.  (Side-pane visibility is
    -- session-only and lives in the web session, not the prefs file.)
    -- (Settings persistence happens at the point of change — 'saveConfig' in
    -- the Preferences pane / the command toggles — so the old debounced
    -- write-back watcher is gone.)
    -- The colour prefs bind the CSS variables the stylesheets reference
    -- (--leksah-selection / --leksah-hover; see "IDE.Web.Theme") in a live
    -- style element, so the Preferences colour pickers apply immediately.
    themeCssD <- holdUniqDyn $
        (\p -> themeVarsCss (thSelectionColor (cfgTheme p))
                            (thHoverColor (cfgTheme p))) <$> prefsD
    el "style" $ dynText themeCssD
    -- The monospace-font prefs drive the --leksah-mono / --leksah-mono-size CSS
    -- variables the editor (CodeMirror) and monospace panes (git log, log)
    -- reference, so a change in Preferences reflows them live.
    fontCssD <- holdUniqDyn $
        (\p -> ":root{--leksah-mono:" <> fcMonoFamily (cfgFont p)
            <> ";--leksah-mono-size:" <> T.pack (show (fcMonoSize (cfgFont p))) <> "px}") <$> prefsD
    el "style" $ dynText fontCssD
    -- This OS window's page zoom (⌘+/⌘−/⌘0).  Unlike the two above it is
    -- per-WINDOW, not per-pref, so it reads 'myWinD' — but it is the same
    -- mechanism, and it lands after them so it wins on the root element.
    -- Layout.hs's html rule consumes --leksah-zoom as the CSS `zoom` property.
    zoomD <- holdUniqDyn (_wwZoom <$> myWinD)
    el "style" $ dynText (zoomVarCss <$> zoomD)
    -- Nothing fires a resize when the zoom changes — the viewport is exactly the
    -- same size, only its contents are laid out bigger or smaller.  Terminals
    -- re-fit by themselves (their ResizeObserver sees the leaf's LOCAL box
    -- change), but everything else keyed off window resize needs telling.
    -- The new zoom goes WITH the notification: this fires in the same reflex
    -- frame as the <style> patch above and may well run first, so the page
    -- cannot yet read --leksah-zoom back (see zoomOf in terminalWriteJs).
    performEvent_ $ ffor (updated zoomD) $ \zpct -> liftJSM . void $
        jsg ("window" :: Text) ^. js1 ("leksahZoomChanged" :: Text)
            (fromIntegral zpct / 100 :: Double)
    -- …and are published to window globals the terminals (xterm, fixed cell grid)
    -- read when they are created.  A terminal-font change takes effect for new
    -- terminals / on restart (open terminals keep their measured grid).
    monoPrefD <- holdUniqDyn ((\p -> (fcMonoFamily (cfgFont p), fcMonoSize (cfgFont p))) <$> prefsD)
    monoPb <- getPostBuild
    performEvent_ $ ffor (leftmost [updated monoPrefD, tag (current monoPrefD) monoPb]) $ \(fam, sz) ->
        liftJSM $ do
            w <- jsg ("window" :: Text)
            _ <- w ^. jss ("__leksahMonoFamily" :: Text) fam
            void $ w ^. jss ("__leksahMonoSize" :: Text) sz
    -- Publish the shortcut-badges preference to the ⌘-held handler (badgesJs).
    badgesPrefD <- holdUniqDyn (uiShortcutBadges . cfgUi <$> prefsD)
    badgesPb <- getPostBuild
    performEvent_ $ ffor (leftmost [updated badgesPrefD, tag (current badgesPrefD) badgesPb]) $ \v ->
        liftJSM . void $ jsg ("window" :: Text)
            ^. jss ("__leksahShortcutBadges" :: Text) v
    -- Colourful-icons preference → the icon-src swapper (colorIconsJs).
    colorPrefD <- holdUniqDyn (uiColorfulIcons . cfgUi <$> prefsD)
    colorPb <- getPostBuild
    performEvent_ $ ffor (leftmost [updated colorPrefD, tag (current colorPrefD) colorPb]) $ \v ->
        liftJSM . void $ jsg ("window" :: Text)
            ^. js1 ("leksahSetColorIcons" :: Text) v
    -- The six editor/terminal theme names → window globals the re-theme engine
    -- (themeSwitchJs) reads, then re-theme now.  Fires on any theme-pref change
    -- and once at post-build; the matchMedia listener covers OS appearance flips.
    themePrefD <- holdUniqDyn ((\p -> let t = cfgTheme p in
                                      ( thMonacoDark t, thMonacoLight t
                                      , thCodeMirrorDark t, thCodeMirrorLight t
                                      , thXtermDark t, thXtermLight t )) <$> prefsD)
    themePb <- getPostBuild
    performEvent_ $ ffor (leftmost [updated themePrefD, tag (current themePrefD) themePb]) $
        \(md, ml, cd, cl, xd, xl) -> liftJSM $ do
            w <- jsg ("window" :: Text)
            _ <- w ^. jss ("__leksahMonacoDark"  :: Text) md
            _ <- w ^. jss ("__leksahMonacoLight" :: Text) ml
            _ <- w ^. jss ("__leksahCmDark"      :: Text) cd
            _ <- w ^. jss ("__leksahCmLight"     :: Text) cl
            _ <- w ^. jss ("__leksahXtermDark"   :: Text) xd
            _ <- w ^. jss ("__leksahXtermLight"  :: Text) xl
            void $ w ^. js0 ("leksahRetheme" :: Text)

    let allE = merge (DM.fromList
            [ MenubarWidget   :=> menubarE
            , ToolbarWidget   :=> toolbarE
            , TabWidget       :=> tabE
            , FindbarWidget   :=> findbarE
            , StatusbarWidget :=> statusbarE
            , KeymapWidget    :=> keymapE
            ])
        workspaceE = select (fan (select (fanMap tabE) (Const2 WorkspaceKey))) WorkspaceTab
        editorE' = switchDyn $ leftmost . map (select (fanMap tabE) . Const2) . toList <$> openFileKeysD
        editorE = select (fan editorE') EditorTab

    return $ (\acts app -> mapM_ ($ app) acts) <$>
         ((^.. _ToolbarCommand . commandAction . _Just) <$> toolbarE)
      <> ((^.. _MenubarCommand . commandAction . _Just) <$> menubarE)
      <> ((^.. _KeymapCommand . commandAction . _Just) <$> keymapE)
      <> ((^.. traverse . _ProjectCommand . commandAction . _Just) <$> workspaceE)
      <> ((^.. traverse . _ProjectPackageEvents . traverse . _PackageCommand . commandAction . _Just) <$> workspaceE)
      <> ([triggerBackgroundBuild] <$ editorE)
      <> ([claimKeyWindow wid] <$ claimKeyE)
      -- Native view-leaf editors aren't in the tab fan above; their changes
      -- trigger the background build the same way.
      <> ([triggerBackgroundBuild] <$ layoutEditorChangedE)
      -- ⌘W close menu: "Hide Window"/"Move Pane to Hidden Window" add a tmux
      -- window to 'hiddenWindows' (dropped from tab rows + flipper, kept alive);
      -- focusing a pane in a hidden window (tree/claude/editor reopen) un-hides it.
      <> ((\sw -> [overUi (hiddenWindows %~ S.insert sw)]) <$> hideOrMoveWinE)
      <> ((\sw -> [overUi (hiddenWindows %~ S.delete sw)]) <$> unhideWinE)
      <> ((\sw -> [overUi (hiddenWindows %~ S.delete sw)]) <$> unhideSelE)
      <> ((\ok -> [overUi (hiddenWindows %~ (\h -> foldr S.insert h ok))]) <$> hiddenConfirmE)
      -- Leksah windows: reconcile against the live pane tree (recomputed
      -- from the CURRENT ide inside the mutation, so nothing stale is
      -- written; 'applyReconcile' also keeps the wide0 tab lists in step).
      <> ((\tree -> [\app -> freshSessionsFor >>= \fresh ->
                         overUi (applyReconcile fresh tree) app])
            <$> needsReconcileGatedE)
      -- The remote hosts' trees reconcile the leksah windows on their sessions
      -- (see 'reconcileRemoteHost'); an unreachable host's windows are left
      -- as they are, so they survive the host being offline.
      <> ((\trees -> [\app -> freshSessionsFor >>= \fresh ->
                         overUi (applyRemoteReconcile fresh trees) app])
            <$> gate (current isActiveD)
                  (leftmost [ updated hostTreesD
                            -- a hide/un-hide changes the outcome without
                            -- any change to the trees
                            , tag (current hostTreesD) (updated hiddenWinsD) ]))
      -- ⌥-open / ⌘D new content into an existing leksah window's split
      -- (see leafOpenE).
      <> ((\(lwi, pc, vert) ->
             [overUi (leksahWindows %~ M.adjust (leafOpenPane pc vert) lwi)])
            <$> leafOpenE)
      -- ⌘W closed a native view pane (saved first if dirty — see leafCloseReqE).
      <> ((\(n, l) -> [overUi (leksahWindows %~ M.adjust (closeLeaf l) n)])
            <$> delayedLeafCloseE)
      -- (The Preferences pane persists its own edits via 'saveConfig' now —
      -- no PrefsUpdate re-application here, or every toggle would land twice.)
      -- wide0 tab ownership lives in the shared per-window state: opening a tab
      -- moves it into THIS window (front, active), closing removes it, and
      -- focusing/clicking one floats it to the MRU front.  Every window's reflex
      -- network then re-renders its own wide0 row from that shared state.
      -- (A nested CHILD window never gets a tab: whatever asked for one —
      -- a flip, a request, a reconnect — gets the window showing it.)
      <> ((\m -> [overUi (\i -> i & webWindows %~ \wins ->
                    foldl' (\ws k -> moveTabTo wid (topKey i k) ws) wins (M.keys m))]) <$> openTabsE)
      <> ((\ks -> [overUi (webWindows %~ closeWide0 wid ks)]) <$> closeTabsE)
      -- A closed tab of a window on a REMOTE session takes the window with it:
      -- nothing else would (the local reconcile never touches it, and its
      -- session lives on), and 'syncLwTabs' would put the tab straight back.
      -- Its control client is stopped too (a closed tab has no destructor to
      -- detach it, and the remote session outlives it).
      <> ((\ks -> [\app -> do
              lws <- view leksahWindows <$> readCell (appUi app)
              let gone = [ n | LeksahWinKey n <- ks, Just lw <- [M.lookup n lws]
                             , windowServer lw /= LocalServer ]
              mapM_ stopCCFor gone
              -- (syncLwTabs: a child window the closed one was showing in a
              -- nested leaf is an ordinary window again, and gets its tab.)
              unless (null gone) $
                overUi (syncLwTabs . (leksahWindows %~ \m -> foldr M.delete m gone)) app])
            <$> closeTabsE)
      -- Closing a tab also drops it from the shared flip MRU, so the flipper
      -- forgets it at once (the display filter would hide it anyway, but a
      -- stale entry would otherwise resurface a reopened tab mid-list).
      <> ((\ks -> [overUi (flipMru %~ filter (\case
              FlipTab k -> k `notElem` ks
              _         -> True))]) <$> closeTabsE)
      -- …and a closed view leaf drops its FlipView entry the same way.
      <> ((\(n, LeafId l) -> [overUi (flipMru %~ filter (/= FlipView n l))])
            <$> delayedLeafCloseE)
      -- A closed pane also forgets which AI session it aimed at.  Keyed by the
      -- PANE, so this is the only thing that drops a binding — a binding whose
      -- SESSION has exited is kept deliberately (it gets resumed on next use).
      -- 'PRTmux' entries need no sweep: tmux never reuses a @%N@ pane id, so a
      -- stale one can't be mistaken for a new pane.
      <> ((\ks -> [overUi (paneAISession %~ M.filterWithKey (\r _ -> case r of
              PRTab k -> k `notElem` ks
              _       -> True))]) <$> closeTabsE)
      -- …and its font override.  Dropped, not kept like the AI binding above:
      -- a size means nothing without the pane, and a map that only ever grew
      -- would bloat the session file for the life of the install.
      <> ((\ks -> [overUi (tabFontSize %~ \m -> foldr M.delete m ks)])
            <$> closeTabsE)
      <> ((\(n, LeafId l) ->
              [overUi (paneAISession %~ M.delete (PRLeaf n l))])
            <$> delayedLeafCloseE)
      -- …and picking a session in the AI picker makes it that pane's default.
      <> ((\(r, sid) -> [overUi (paneAISession %~ M.insert r sid)])
            <$> aiBindE)
      <> ((\k -> [overUi (webWindows %~ activateWide0 wid k)]) <$> wide0ActivateE)
      -- Cross-window flip: make the selected item's tab active in ITS window
      -- (just raised) — or, when the item was CLICKED, move the tab over to
      -- THIS OS window and make it active here.  A pane's tab is resolved from
      -- the live leksah-window map inside the mutation.
      <> ((\(tree, (clicked, (w, fi))) -> [overUi (\i ->
              let lws = i ^. leksahWindows
                  mk = case fi of
                    FlipTab k       -> Just k
                    FlipView n _    -> Just (LeksahWinKey (topLw lws n))
                    FlipPane s wi _ ->
                      maybe (termTabKey lws s) (Just . LeksahWinKey)
                            (paneOwnerLw lws tree s wi)
                  -- A view-leaf selection also focuses that leaf in its window.
                  focusView i' = case fi of
                    FlipView n l -> i' & leksahWindows
                        %~ M.adjust (\lw -> lw { lwFocused = Just (LeafId l) }) n
                    _            -> i'
              in case mk of
                   Just k  -> focusView i & webWindows %~
                                (if clicked then moveTabTo wid k else activateWide0 w k)
                   Nothing -> i)]) <$> attach (current allTreeD) crossFlipE)
      -- An in-window view-leaf flip commit focuses the leaf (its lw tab was
      -- selected via flipTabE).
      <> ((\(n, l) -> [overUi (leksahWindows
              %~ M.adjust (\lw -> lw { lwFocused = Just (LeafId l) }) n)])
            <$> flipViewE)
      -- Float an item to the front of the SHARED flip MRU ('_flipMru') — the one
      -- flipper order every window reads (see flipBumpE above).
      <> ((\fi -> [overUi (flipMru %~ \mru -> fi : filter (/= fi) mru)]) <$> flipBumpE)
      -- Mirror this window's open flipper onto every other OS window purely through
      -- SHARED state: write '_flipMirror' and let each window draw it from its own
      -- reflex network (see flipMirrorSharedD above).  NO cross-window JS broadcast
      -- — 'ideJSM_' into every WKWebView deadlocks the jsaddle-wkwebview main-thread
      -- bridge with 2+ windows.  We tag the state with THIS window's id so the mirror
      -- knows the owner (and skips redrawing it here).
      <> ((\(items, idx) -> [overUi (flipMirror .~ Just (widN, items, idx))])
            <$> flipMirrorShowE)
      <> ((\() -> [overUi (flipMirror .~ Nothing)])
            <$> flipMirrorHideE)
  return topEvents
