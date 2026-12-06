{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecursiveDo #-}
-- | The \"Agents\" pane (lives on the side, with the Workspace and Terminals
-- trees).  It answers "what are my agents doing?" — the question the status
-- light can only answer with a count — as a single column of CARDS
-- ("IDE.Web.Widget.AgentCard"), the same cards the Team pane lays out as a
-- grid of bios:
--
--   * the TOP card is the agent you are working with — the one in the active
--     pane, else the most recently used one — and is always shown in full:
--     its bio, its facts, what it last said, its actions;
--   * the manager comes next (or, without one, the header offers to start it);
--   * every other agent is a collapsed card — face, name, state, title, what
--     it is doing — with a ⋯ that opens it.
--
-- Above the cards: a count per state that doubles as a filter, a search box
-- (@/@ focuses it), a toggle between the lineage TREE (children indented
-- under the agent that started them) and a flat needs-you-first list, ＋ for a
-- new agent and 👥 for the Team pane.  There is no message box: clicking a
-- card brings the agent's own pane up, and that is where you talk to it.
--
-- Links in a description or bio open in the OS browser; hold ⌥ (⌥⇧ for the
-- other direction) to open one in a leksah browser pane split instead.  The
-- click is routed in JS ('agentLinksJs' → @window.__leksahOpenExtUrl@, defined
-- in "IDE.Web.Main"), because the anchors are deliberately inert: the
-- sanitizer moves @href@ to @data-href@, so nothing can navigate the page.
module IDE.Web.Widget.Agents
  ( agentsCss
  , agentsWidget
  , agentLinksJs
  , agentCardActions
  , activeProjectDir
  ) where

import Control.Concurrent (forkIO)
import Control.Exception (SomeException, catch)
import Control.Lens ((^.), (.~), (&))
import Control.Monad (forM, forM_, void)
import Control.Monad.IO.Class (liftIO)

import Data.Bool (bool)
import Data.List (find, sortOn)

import Data.Map (Map)
import qualified Data.Map as M (fromList, fromListWith, findWithDefault)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Clay
       (Css, (?), (#), (-:), backgroundImage, borderRadius,
        borderStyle, color, cursor, cursorDefault, display, flex, fontSize,
        fontWeight, bold, height, hidden, hover, none, overflow, padding,
        pct, px, vGradient, None(..), Cursor(..))
import Clay.Stylesheet (key)

import Reflex
       (Dynamic, Event, ffor, foldDyn, getPostBuild, holdDyn, holdUniqDyn,
        leftmost, listViewWithKey, never, newTriggerEvent,
        tickLossyFromPostBuildTime, updated, constDyn, current, tag, ffilter, fmapMaybe)
import Reflex.Dom.Core
       (blank, def, divClass, domEvent, dyn_, dynText, elAttr, elAttr', elClass,
        elClass', elDynAttr, elDynAttr', elDynHtmlAttr', elementConfig_initialAttributes,
        inputElement, inputElementConfig_elementConfig, text,
        EventName(..), (=:), _element_raw, _inputElement_value)
import Language.Javascript.JSaddle (liftJSM, jsg, js1, eval, valToBool, valToText)

import IDE.App (App(..), getGlobalApp)
import IDE.Reactive (readCell)
import IDE.Workspace (WorkspaceService(..), activeProject, prDir)
import IDE.Web.Agent
       (ForkRequest(..), agentLastSaid, agentManagerStart, agentRefresh,
        agentManagerTriage, agentResume, agentResumeAll, agentSuspend, emptyForkRequest, forkAgent,
        renameAgentEverywhere, showAgentPane, showAgentPaneHere, agentAnswerApproval)
import IDE.Web.AgentHost (RanOn)
import IDE.Web.AgentInfo
       (AgentNode(..), acknowledgeInterrupted, agentForest, dismissAgent,
        interruptedOffer, latestInterruption, stripTags)
import IDE.Web.Claude (ClaudeCmd(..), claudeRemoveBackground, runClaudeCmd)
import IDE.Web.AgentCli (AgentCli(..), cliFromTag, cliLabel, cliTag)
import IDE.Web.AgentGlyph (cliGlyph)
import IDE.Web.Widget.AgentMenu (availableClis, availableClisFor)
import IDE.Web.Widget.ContextMenu (clickMenu)
import IDE.Web.Widget.Menu (MenuEntry(..), menuModsE)
import IDE.Web.Theme
       (btnBottomColor, btnHoverBottomColor, btnHoverTopColor, btnTopColor,
        dimColor, fgColor, hoverColor)
import IDE.Web.Widget.AgentCard
       (CardActions(..), agentCard, agentCardCss, colourOf, displayName)
import IDE.Web.Command (Command(CommandShowTeam))
import IDE.Web.KeymapRequest (requestKeymapCommand)
import IDE.Web.Frame (MonadWidget, performEvent_)
import IDE.Web.TextAssist (noTextAssist)
import IDE.Web.Widget.Workspace (agentWorktreesPanel)
import IDE.Web.Ctx (Ctx)

-- | What the cards' buttons do, for a pane that shows notices with @toast@ and
-- re-reads the agents with @refresh@.  Shared with the Team pane.
agentCardActions :: (Text -> IO ()) -> IO () -> CardActions
agentCardActions toast refresh = CardActions
  { caOpen = \n ->
      if anLive n || anState n == "starting"
        -- Into THIS OS window (the one clicked in), not raising its own.
        then showAgentPaneHere (anSession n) >>= \found -> if found then return ()
          else toast $ displayName n <> " is running, but not in a terminal \
                                        \here — there is no pane to bring up."
        -- Resumed as it was launched (its parent, role, manager brief); an
        -- agent leksah has no record of falls back to a plain resume.
        else agentResume (anSession n) >>= \case
          Right _ -> return ()
          Left _  -> runClaudeCmd (ClaudeResume (anDir n) (anSession n))
  , caRefresh = \n -> do
      _ <- agentRefresh (anSession n)
      toast ("Asked " <> displayName n <> " to refresh how it appears")
  , caSuspend = \n -> agentSuspend (anSession n) False >>= toast . T.strip >> refresh
  , caResume  = \n -> agentResume (anSession n) >>= either toast (toast . T.strip) >> refresh
  -- A row from `claude agents` (a background session) is forgotten by the
  -- CLI itself — `claude rm` — or it would come straight back.
  , caForget  = \n -> case anBackground n of
      Just job -> claudeRemoveBackground job >>= toast >> refresh
      Nothing  -> dismissAgent (anSession n) >> refresh
  , caRename  = \n new -> renameAgentEverywhere (anSession n) new >>= \case
      Left err -> toast err
      Right _  -> refresh
    -- A copy of its conversation, beside it — the user asked, so (unlike an
    -- agent's own fork) the new pane is brought up to type into.
  , caAnswer = \n yes -> agentAnswerApproval (anSession n) yes (anApproval n) >>= toast . T.strip >> refresh
  , caBranch = \n -> forkAgent (emptyForkRequest (anDir n)) { frFrom = Just (anSession n) }
      >>= \case
        Left err       -> toast err
        Right (sid, _) -> void (showAgentPane sid) >> refresh
  , caLastSaid = agentLastSaid . anSession
  }

-- | The pane.  @mruNamesD@ are the agents' names in flip-MRU order (the
-- flipper's order: the active pane first) — the first one's card leads, in
-- full, and the rest of the order breaks ties within a state group.
--
-- Polls 'agentForest' (cheap — it reads the status poll's cache), and renders
-- it with a keyed list so a poll that changes one agent's state leaves every
-- other card — and whichever the user opened — exactly as it was.
agentsWidget :: forall t m . MonadWidget t m => Ctx t -> Dynamic t [Text] -> m (Event t ())
agentsWidget ctx mruNamesD = do
  (root, _) <- elClass' "div" "agents-pane leksah-nav" $ mdo
    pb   <- getPostBuild
    tick <- tickLossyFromPostBuildTime 2
    (forestE, fireForest) <- newTriggerEvent
    (offerE, fireOffer) <- newTriggerEvent
    (latestE, fireLatest) <- newTriggerEvent
    -- The read runs OFF the reflex thread: it stats transcripts of exited
    -- agents, and a synchronous performEvent would hitch the whole UI.
    -- Each read stands alone: an exception in one (an unreadable sidecar, a
    -- demo with no home directory) must neither kill the thread with an
    -- uncaught exception nor skip the reads after it.
    let refresh = void . forkIO $ do
          safely (agentForest >>= fireForest)
          safely (interruptedOffer >>= fireOffer)
          safely (latestInterruption >>= fireLatest)
        safely act = act `catch` \(_ :: SomeException) -> return ()
    forestD <- holdUniqDyn =<< holdDyn [] forestE
    offerD  <- holdUniqDyn =<< holdDyn (Nothing :: Maybe (RanOn, [Text])) offerE
    latestD <- holdUniqDyn =<< holdDyn (Nothing :: Maybe (RanOn, [Text])) latestE
    -- One-line notices (a click that finds no pane, an agent that started or
    -- agent or failed): fired from whichever thread knows, shown as a toast on
    -- the frame thread.
    (toastE, toast) <- newTriggerEvent
    performEvent_ $ ffor toastE $ \msg -> liftJSM . void $
      jsg ("window" :: Text) ^. js1 ("__leksahBridgeToast" :: Text) (msg :: Text)
    let acts = agentCardActions toast refresh

    (hdrE, stateE, searchD, flatD) <- divClass "agents-head" $ do
      (hdr', stE, flat') <- divClass "agents-head-row" $ do
        -- The count: in words, or — when the row has no room for them
        -- ('agentLinksJs' decides, as the pane and its chips resize) — as
        -- the number and the agents' robot.  Never on two lines.
        totalD <- holdUniqDyn (length . flatten <$> forestD)
        let words' = \case
              0 -> "No agents running"
              1 -> "1 agent"
              n -> T.pack (show n) <> " agents"
        elDynAttr "span" (ffor totalD $ \n -> "class" =: "agents-head-label" <> "title" =: words' n) $ do
          elClass "span" "agents-head-wide" (dynText (words' <$> totalD))
          elClass "span" "agents-head-narrow" $ do
            dynText (T.pack . show <$> totalD)
            elAttr "img" ("class" =: "tree-icon agents-head-icon" <> "src" =: "/pics/tree-claude.svg"
                          <> "alt" =: "agents") blank
        chipEs <- forM chips $ \(st, glyph, word, colour) -> do
          countD <- holdUniqDyn . ffor forestD $ \f ->
                length [ () | n <- flatten f, inState st n ]
          let attrs c cur = "class" =: ("agents-chip" <> if cur == Just st
                                                          then " agents-chip-on" else "")
                         <> "title" =: ("Show only the agents that are " <> word
                                        <> " (click again for all)")
                         <> (if c == (0 :: Int) && cur /= Just st
                               then "style" =: "display:none" else mempty)
          (b, _) <- elDynAttr' "button" (attrs <$> countD <*> stateD) $ do
            elAttr "span" ("style" =: ("color:" <> colour)) (text glyph)
            dynText $ (\c -> " " <> T.pack (show c)) <$> countD
          return (st <$ domEvent Click b)
        -- The layout toggle; remembered per viewer.
        flatInit <- liftJSM $ valToBool =<< eval
          ("(function(){try{return localStorage.getItem('leksahAgentsFlat')==='1'}\
           \catch(e){return false}})()" :: Text)
        -- Which kind of agent ＋ starts: the last one chosen (per viewer),
        -- if it is still on PATH, else the first that is.
        clis <- liftIO availableClis
        lastCli <- liftJSM $ valToText =<< eval
          ("(function(){try{return localStorage.getItem('leksahAgentsNewCli')||''}\
           \catch(e){return ''}})()" :: Text)
        let cliInit = case [ c | c <- clis, Just c == cliFromTag lastCli ] <> clis of
              (c : _) -> c
              []      -> CliClaude
        rec flatD' <- foldDyn (const not) flatInit (leftmost [modeE, () <$ moreToggleE])
            (modeB, _) <- elDynAttr' "button"
              (ffor flatD' $ \fl -> "class" =: "agents-action agents-mode agents-fold-hide"
                 <> "title" =: (if fl then "Showing needs-you first — click for \
                                           \the tree of who started whom"
                                      else "Showing the tree of who started whom — \
                                           \click for needs-you first"))
              (dynText (bool "⌥ tree" "≡ list" <$> flatD'))
            let modeE = domEvent Click modeB
            -- A new agent: its own tab in the active project, where you then
            -- tell it what to do.  ＋ starts one of the kind beside it; that
            -- badge is the kind, and a click on it lists the others to
            -- choose from (with only one CLI on PATH, it just shows it).
            cliD <- holdDyn cliInit (leftmost [pickE, moreNewE])
            (newB, pickE) <- elClass "span" "agents-new agents-fold-hide" $ do
              (addB, _) <- elDynAttr' "button"
                (ffor cliD $ \c -> "class" =: "agents-action agents-new-add"
                   <> "title" =: ("Start a new " <> cliLabel c <> " agent in the active project, in its own tab"))
                (text "＋")
              (typeB, _) <- elDynAttr' "button"
                (ffor cliD $ \c -> "class" =: "agents-action agents-new-type"
                   <> "title" =: (if length clis < 2 then cliLabel c <> " agents"
                                  else cliLabel c <> " — click to choose which kind of agent ＋ starts"))
                (dyn_ (ffor cliD $ \c ->
                   void (elDynHtmlAttr' "span" ("class" =: "agents-new-glyph") (constDyn (cliGlyph c)))))
              chosen <- if length clis < 2 then return never else
                clickMenu typeB . fmap (fmap snd) . menuModsE $
                  [ ffor cliD $ \cur -> MenuEntry [cliGlyph c]
                      (cliLabel c <> if c == cur then "  ✓" else "") c
                  | c <- clis ]
              return (addB, chosen)
            teamE <- actionBtn "agents-fold-hide" "👥" "Open the Team pane: a bio card for every agent"
            h <- actionBtn "agents-fold-hide" "⟳" "Re-read the agent list"
            -- When the row is too narrow for them (see 'agentLinksJs'), the
            -- buttons above fold into this one's menu.
            (moreB, _) <- elAttr' "button"
              ("class" =: "agents-action agents-more" <> "title" =: "Layout, new agent, team, re-read") (text "⋯")
            moreE <- clickMenu moreB . fmap (fmap snd) . menuModsE $
              [ ffor flatD' $ \fl -> MenuEntry [] (if fl then "Show the tree of who started whom"
                                                          else "Show needs-you first") MoreToggle ]
              <> [ constDyn (MenuEntry [cliGlyph c] ("New " <> cliLabel c <> " agent") (MoreNew c)) | c <- clis ]
              <> [ constDyn (MenuEntry [] "Team pane" MoreTeam)
                 , constDyn (MenuEntry [] "Re-read the agent list" MoreRefresh) ]
            let moreToggleE = ffilter (== MoreToggle) moreE
                moreNewE = fmapMaybe (\case MoreNew c -> Just c; _ -> Nothing) moreE
        performEvent_ $ ffor (updated flatD') $ \fl -> liftJSM . void . eval $
          ("try{localStorage.setItem('leksahAgentsFlat','" <> (if fl then "1" else "0")
             <> "')}catch(e){}" :: Text)
        performEvent_ $ ffor (updated cliD) $ \c -> liftJSM . void . eval $
          ("try{localStorage.setItem('leksahAgentsNewCli','" <> cliTag c <> "')}catch(e){}" :: Text)
        let startE = leftmost [ tag (current cliD) (domEvent Click newB), moreNewE ]
        performEvent_ $ ffor startE $ \c -> liftIO . void . forkIO $
          activeProjectDir >>= \case
            Nothing -> toast "Open a project first: a new agent starts in the active project"
            -- (the kind chosen if the project's machine has it — a project
            -- on a shared host has what that host has — else its first)
            Just d  -> availableClisFor d >>= \cs -> case [ x | x <- cs, x == c ] <> cs of
              (c' : _) -> runClaudeCmd (CliNew c' d) >> refresh
              []       -> toast "No agent CLI found for the active project"
        performEvent_ $ liftIO (requestKeymapCommand CommandShowTeam)
          <$ leftmost [teamE, () <$ ffilter (== MoreTeam) moreE]
        let h' = leftmost [h, () <$ ffilter (== MoreRefresh) moreE]
        return (h', leftmost chipEs, flatD')
      inp <- inputElement $ def
        & inputElementConfig_elementConfig . elementConfig_initialAttributes .~
            ("class" =: "agents-search" <> "placeholder" =: "Search agents  (/)"
             <> noTextAssist)
      return (hdr', stE, _inputElement_value inp, flat')
    -- The state filter: click a chip to show only that state, click it again
    -- (or another) to change.
    stateD <- foldDyn (\st cur -> if cur == Just st then Nothing else Just st)
                      Nothing stateE

    -- No manager yet: offer one.  (One that exists has its own card, second.)
    let noManagerD = not . any anManager . flatten <$> forestD
    dyn_ $ ffor noManagerD $ \noManager -> if not noManager then blank else do
      (b, _) <- elAttr' "button"
        ("class" =: "agents-manager-start"
         <> "title" =: "Start a manager agent: it routes your tasks to the right \
                       \agent (or starts one), keeps their descriptions current, \
                       \and suspends and resumes them") $
        text "Start a manager"
      performEvent_ $ ffor (domEvent Click b) $ \_ -> liftIO . void . forkIO $
        activeProjectDir >>= \case
          Nothing -> toast "Open a project first: the manager starts in the active project"
          Just d  -> agentManagerStart d >>= either toast (const refresh)

    -- The agents a restart took down together (leksah's terminals went away
    -- under them), offered back once — never started without being asked.
    -- Older interruptions are not offered wholesale: their cards stay, marked
    -- ↻, for a week.
    dyn_ $ ffor offerD $ \case
      Nothing -> blank
      Just (host, sids) -> divClass "agents-interrupted" $ do
        let n = length sids
            many = if n == 1 then "1 agent was" else T.pack (show n) <> " agents were"
        elClass "span" "agents-interrupted-text" . text $
          "↻ " <> many <> " running when leksah's terminals last went away \
          \(a restart?).  Click a ↻ card to resume one, or:"
        (allB, _) <- elAttr' "button"
          ("class" =: "agents-interrupted-btn"
           <> "title" =: "Resume each of them in its own tab, one at a time") $
          text ("Resume all " <> T.pack (show n))
        (pickB, _) <- elAttr' "button"
          ("class" =: "agents-interrupted-btn"
           <> "title" =: "Ask the manager agent (starting one if there is none) \
                         \to resume only the ones you probably still want — \
                         \not the finished, superseded or throwaway ones — and \
                         \to tell you which it left and why") $
          text "Let the manager choose"
        (noB, _) <- elAttr' "button"
          ("class" =: "agents-interrupted-btn"
           <> "title" =: "Don't offer this again — their cards stay, marked ↻") $
          text "Dismiss"
        performEvent_ $ ffor (domEvent Click allB) $ \_ -> liftIO . void . forkIO $ do
          toast ("Resuming " <> T.pack (show n) <> " agents, one at a time…")
          _ <- agentResumeAll host sids
          refresh
        performEvent_ $ ffor (domEvent Click pickB) $ \_ -> liftIO . void . forkIO $ do
          toast "Asking the manager which agents to resume…"
          d <- activeProjectDir
          agentManagerTriage d (Just host) sids >>= either toast toast
          refresh
        performEvent_ $ ffor (domEvent Click noB) $ \_ -> liftIO . void . forkIO $
          acknowledgeInterrupted host >> refresh

    -- Once the offer is answered (or for agents from older interruptions) the
    -- banner stays away — but with the ↻ filter on, the manager can still be
    -- asked to sort out every interrupted agent that is left.
    let leftD = ffor ((,,,) <$> stateD <*> offerD <*> forestD <*> latestD) $
          \(st, off, f, latest) ->
            if st == Just "interrupted" && null off
              then ( [ anSession n | n <- flatten f, anState n == "interrupted" ]
                   , latest )
              else ([], Nothing)
    dyn_ $ ffor leftD $ \(left, latest) -> if null left then blank else
      divClass "agents-interrupted" $ do
        elClass "span" "agents-interrupted-text" . text $
          "↻ " <> T.pack (show (length left)) <> " interrupted agents left. \
          \Click a card to resume one, or:"
        -- Only the agents the LATEST interruption took down: older ones are
        -- not resumed wholesale.
        forM_ latest $ \(host, sids) -> do
          let k = T.pack (show (length sids))
          (allB, _) <- elAttr' "button"
            ("class" =: "agents-interrupted-btn"
             <> "title" =: ("Resume the " <> k <> " agents the latest restart took \
                            \down, each in its own tab, one at a time")) $
            text ("Resume all " <> k)
          performEvent_ $ ffor (domEvent Click allB) $ \_ -> liftIO . void . forkIO $ do
            toast ("Resuming " <> k <> " agents, one at a time…")
            _ <- agentResumeAll host sids
            refresh
        (pickB, _) <- elAttr' "button"
          ("class" =: "agents-interrupted-btn"
           <> "title" =: "Ask the manager agent (starting one if there is none) \
                         \to resume only the ones you probably still want — \
                         \not the finished, superseded or throwaway ones — and \
                         \to tell you which it left and why") $
          text "Let the manager choose"
        performEvent_ $ ffor (domEvent Click pickB) $ \_ -> liftIO . void . forkIO $ do
          toast "Asking the manager which agents to resume…"
          d <- activeProjectDir
          agentManagerTriage d Nothing left >>= either toast toast
          refresh

    performEvent_ $ liftIO refresh <$ leftmost [() <$ pb, () <$ tick, hdrE]
    -- Nothing running: say how one starts, rather than showing an empty box.
    dyn_ $ ffor (null <$> forestD) $ \empty' -> if not empty' then blank else
      divClass "agents-empty" $ text
        "Start one with ＋ above, or from a Claude session with \
        \`leksah-cmd agent fork 'do this'`."
    let shownD = shape <$> forestD <*> stateD <*> searchD <*> flatD <*> mruNamesD
    divClass "agents-list" $ do
      void . listViewWithKey shownD $ \_ cD -> do
        elDynAttr "div" (slotAttrs <$> cD) $
          agentCard acts (slotTop <$> cD) False (slotNode <$> cD)
        return (never :: Event t ())
      -- The top agent's worktrees, as a tree, right under its card: the
      -- same flex order as the top card (0), and later in the DOM than every
      -- card, so it lands directly after it.
      topSidD <- holdUniqDyn (fmap anSession <$> (topNodeOf . flatten <$> forestD <*> mruNamesD))
      elAttr "div" ("class" =: "agents-slot" <> "style" =: "order:0") $
        agentWorktreesPanel ctx topSidD
    return ()
  -- Arm the pane's JS (description links, / to search) on
  -- THIS pane's root element.  The handle, never document.querySelector: at
  -- postBuild the div isn't attached in wkwebview's batched DOM, and setting a
  -- property on null aborts the build batch (which shows up as a blank UI, not
  -- as an error).
  pb <- getPostBuild
  performEvent_ $ ffor pb $ \_ -> liftJSM . void $
    jsg ("LeksahAgentLinks" :: Text) ^. js1 ("arm" :: Text) (_element_raw root)
  return never
  where
    chips :: [(Text, Text, Text, Text)]
    chips = [ ("waiting",   "▲", "waiting for you", colourOf "waiting")
            , ("busy",      "◆", "working",         colourOf "busy")
            , ("idle",      "●", "idle",            colourOf "idle")
            , ("done",      "✓", "done",            colourOf "done")
            , ("interrupted", "↻", "interrupted by a restart", colourOf "interrupted")
            , ("suspended", "❚", "suspended",       colourOf "suspended") ]

    -- What the list shows, as session → slot.  The top agent first (always in
    -- full), then the manager, then the rest.  The top and manager cards are
    -- shown whatever the filters say: they are the ones you are working with.
    --
    -- Both layouts order agents the same way ('order'): by state group —
    -- needs you, working, idle, done, suspended, exited — then most recently
    -- used first (the flipper's order), then by name.  The list is every
    -- matching agent, flat, in that order.  The tree applies it at every level,
    -- pruned to the agents that match (an agent stays when anything under it
    -- does, so the match keeps its context), children indented under the agent
    -- that started them — a pinned card's children come up with it.
    shape forest mst q flat mru =
      M.fromList [ (anSession n, Slot i d (Just (anSession n) == topSid) n)
                 | (i, (d, n)) <- zip [0 ..] (dedupe (pinned <> rest)) ]
      where
        everyone = flatten forest
        mruIx    = M.fromListWith min (zip mru [0 :: Int ..])
        order n  = ( rankOf (anState n)
                   , M.findWithDefault maxBound (anName n) mruIx
                   , T.toLower (anName n), T.toLower (anTitle n) )
        topNode  = topNodeOf everyone mru
        topSid   = anSession <$> topNode
        manager  = find anManager everyone
        pinnedNodes = [ n | Just n <- [topNode] ]
                   <> [ n | Just n <- [manager], Just (anSession n) /= topSid ]
        pinnedIds = map anSession pinnedNodes
        -- A pinned card, and (in the tree) the matching agents it started.
        pinned = concat
          [ (0 :: Int, p) : (if flat then [] else withDepth 1 (sortTree (prune (anChildren p))))
          | p <- pinnedNodes ]
        rest
          | flat      = [ (0, n) | n <- sortOn order everyone, ok n
                                 , anSession n `notElem` pinnedIds ]
          | otherwise = withDepth 0 (sortTree (prune (without pinnedIds forest)))
        -- Pinned agents (and so their subtrees) come out of the tree: they
        -- are shown at the top, children and all.
        without ids ns = [ n { anChildren = without ids (anChildren n) }
                         | n <- ns, anSession n `notElem` ids ]
        sortTree ns = sortOn order [ n { anChildren = sortTree (anChildren n) } | n <- ns ]
        prune ns = [ n { anChildren = ks } | n <- ns
                   , let ks = prune (anChildren n), ok n || not (null ks) ]
        withDepth d = concatMap (\n -> (d, n) : withDepth (d + 1) (anChildren n))
        -- An agent appears once (the manager may be in the top card's tree).
        dedupe = go []
          where go _ [] = []
                go seen (x@(_, n) : xs)
                  | anSession n `elem` seen = go seen xs
                  | otherwise               = x : go (anSession n : seen) xs
        ok n = maybe True (`inState` n) mst && all (`T.isInfixOf` haystack n) terms
        terms = T.words (T.toLower q)
        haystack n = T.toLower $ T.unwords
          [ anName n, anTitle n, stripTags (fromMaybe "" (anDesc n))
          , stripTags (fromMaybe "" (anBio n))
          , fromMaybe "" (anBranch n), maybe "" (\(k, _) -> "#" <> T.pack (show k)) (anPr n)
          , T.pack (anDir n), fromMaybe "" (anActivity n)
          , fromMaybe "" (anRole n), fromMaybe "" (anDone n), T.unwords (anWorktrees n) ]

    -- The chips' groups: "working" takes the shell and starting states too.
    inState st n = case st of
      "busy" -> anState n `elem` ["busy", "shell", "starting"]
      _      -> anState n == st


-- | The agent you are working with: the first in flip-MRU order, preferring
-- a live agent of that name.
topNodeOf :: [AgentNode] -> [Text] -> Maybe AgentNode
topNodeOf everyone mru = listToMaybe
  [ n | nm <- mru
      , Just n <- [ maybe (find ((== nm) . anName) everyone) Just
                      (find (\x -> anName x == nm && anLive x) everyone) ] ]

-- | Where one card goes: its position (a CSS @order@ — the keyed list renders
-- in key order, and re-keying by position would rebuild, and collapse, every
-- card that moved), its depth in the tree (an indent), whether it is the top
-- card, and the agent.
data Slot = Slot
  { slotOrder :: Int
  , slotDepth :: Int
  , slotTop   :: Bool
  , slotNode  :: AgentNode
  } deriving (Eq, Show)

slotAttrs :: Slot -> Map Text Text
slotAttrs s = "class" =: "agents-slot"
           <> "style" =: ("order:" <> T.pack (show (slotOrder s))
                          <> ";margin-left:" <> T.pack (show (12 * min 4 (slotDepth s))) <> "px")

flatten :: [AgentNode] -> [AgentNode]
flatten = concatMap (\n -> n : flatten (anChildren n))

rankOf :: Text -> Int
rankOf = \case
  "waiting"   -> 0
  "busy"      -> 1
  "shell"     -> 1
  "starting"  -> 1
  "idle"      -> 2
  "interrupted" -> 3
  "done"      -> 4
  "suspended" -> 5
  _           -> 6

-- | The active project's directory, if there is one.
activeProjectDir :: IO (Maybe FilePath)
activeProjectDir = getGlobalApp >>= \case
  Nothing  -> return Nothing
  Just app -> fmap prDir . activeProject <$> readCell (wsCell (appWorkspace app))

-- | A header button (@cls@: its other classes).
actionBtn :: MonadWidget t m => Text -> Text -> Text -> m (Event t ())
actionBtn cls glyph tip = do
  (e, _) <- elAttr' "button" ("class" =: ("agents-action " <> cls) <> "title" =: tip) $
    text glyph
  return (domEvent Click e)

-- | What the header's ⋯ menu offers.
data MoreAction = MoreToggle | MoreNew AgentCli | MoreTeam | MoreRefresh
  deriving (Eq, Show)

--------------------------------------------------------------------------------

-- | Route a click on a description link.  The anchors carry @data-href@, not
-- @href@ (the sanitizer's doing), so there is no default navigation to race —
-- which matters because jsaddle-wkwebview dispatches events asynchronously and a
-- @preventDefault@ from Haskell would arrive too late.  Armed per pane by
-- 'agentsWidget'; @__leksahOpenExtUrl@ is installed per OS window by
-- "IDE.Web.Main".
agentLinksJs :: Text
agentLinksJs = T.unlines
  [ "window.LeksahAgentLinks = (function(){"
  , "  function arm(root){"
  , "    if (!root || root.__lkAgentLinks) return;"
  , "    root.__lkAgentLinks = true;"
  , "    root.addEventListener('click', function(e){"
  , "      var a = e.target && e.target.closest"
  , "                ? e.target.closest('a.agent-link[data-href]') : null;"
  , "      if (!a) return;"
  , "      e.preventDefault(); e.stopPropagation();"
  , "      var u = a.getAttribute('data-href');"
  , "      try { if (window.__leksahOpenExtUrl)"
  , "              window.__leksahOpenExtUrl(u, !!e.altKey, !!e.shiftKey); } catch(_) {}"
  , "    }, true);"
    -- The header row, fitted to the pane's width, in two steps: the agent
    -- count's words give way to the number and the robot (agents-head-tight)
    -- when the words do not fit the room the chips and buttons leave; and
    -- when even that does not fit, the buttons fold into the ⋯ menu
    -- (agents-head-fold).  Worked out from the parts' widths — the hidden
    -- forms are kept measurable (see 'agentsCss') — so it does not flicker,
    -- and looked at again whenever any part, or the row, changes size.
    -- (The header may not be built yet: tried again a few times.  Only the
    -- Agents pane has it — the Team pane arms the links too.)
  , "    if (root.classList.contains('agents-pane')) (function fitWhenThere(tries){"
  , "      var row = root.querySelector('.agents-head-row'),"
  , "          label = root.querySelector('.agents-head-label'),"
  , "          wide = root.querySelector('.agents-head-wide'),"
  , "          narrow = root.querySelector('.agents-head-narrow'),"
  , "          more = root.querySelector('.agents-more');"
  , "      if (!row || !label || !wide || !narrow || !more) {"
  , "        if (tries > 0) setTimeout(function(){ fitWhenThere(tries - 1); }, 250);"
  , "        return;"
  , "      }"
  , "      var gap = 3;"
  , "      var fit = function(){"
  , "        var folds = Array.prototype.slice.call(row.querySelectorAll('.agents-fold-hide'));"
  , "        var fixed = 0, n = 0, acts = 0, na = 0;"
  , "        Array.prototype.forEach.call(row.children, function(k){"
    -- (an open drop-down — the ⋯ menu, the kinds of agent — is not part of
    -- the row it hangs from)
  , "          if (k === label || k === more || folds.indexOf(k) >= 0 || !k.offsetWidth"
  , "              || (k.classList && k.classList.contains('context-menu'))) return;"
  , "          fixed += k.offsetWidth; n++;"
  , "        });"
  , "        folds.forEach(function(k){ if (k.offsetWidth) { acts += k.offsetWidth; na++; } });"
  , "        var room = row.clientWidth;"
  , "        var fold = fixed + acts + narrow.offsetWidth + gap * (n + na) > room;"
  , "        var forLabel = room - fixed - (fold ? more.offsetWidth + gap * (n + 1) : acts + gap * (n + na));"
  , "        var tight = fold || wide.offsetWidth > forLabel;"
  , "        if (row.classList.contains('agents-head-fold') !== fold) row.classList.toggle('agents-head-fold', fold);"
  , "        if (row.classList.contains('agents-head-tight') !== tight) row.classList.toggle('agents-head-tight', tight);"
  , "      };"
  , "      try {"
  , "        var ro = new ResizeObserver(fit);"
  , "        ro.observe(row); ro.observe(wide); ro.observe(narrow);"
  , "        Array.prototype.forEach.call(row.children, function(k){ ro.observe(k); });"
  , "      } catch(_) {}"
  , "      fit();"
  , "    })(20);"
    -- / anywhere in the pane (outside a text field) jumps to the search box.
    -- In JS because preventDefault from a Haskell handler arrives too late
    -- under wkwebview's asynchronous event dispatch.
  , "    root.addEventListener('keydown', function(e){"
  , "      var t = e.target, tag = t && t.tagName;"
  , "      if (e.key === '/' && tag !== 'INPUT' && tag !== 'TEXTAREA') {"
  , "        var s = root.querySelector('.agents-search');"
  , "        if (s) { e.preventDefault(); s.focus(); }"
  , "      }"
  , "    }, true);"
  , "  }"
  , "  return { arm: arm };"
  , "})();"
  ]

agentsCss :: Css
agentsCss = do
    -- The cards themselves (shared with the Team pane).
    agentCardCss
    -- The top agent's worktree tree, under its card.
    ".agents-worktrees" ? do
        "padding" -: "2px 4px 6px 4px"
        "white-space" -: "nowrap"
        "overflow-x" -: "auto"
        fontSize (px 12)
    ".agents-worktrees-head" ? do
        color dimColor
        fontSize (px 11)
        "margin-bottom" -: "2px"
    ".agents-worktrees > ul" ? ("margin-left" -: "4px")
    -- Head and cards: only the cards scroll.
    ".agents-pane" ? do
        height (pct 100)
        overflow hidden
        display flex
        "flex-direction" -: "column"
        -- The search/expand triangles etc. are SVG and need an explicit fill.
        key "fill" dimColor
        cursor cursorDefault
        "padding-right" -: "8px"
    ".agents-pane button" ? do
        color fgColor
        borderStyle none
        borderRadius (px 3) (px 3) (px 3) (px 3)
        backgroundImage (vGradient btnTopColor btnBottomColor)
        fontSize (px 12)
        cursor cursorDefault
    ".agents-pane button" # hover ?
        backgroundImage (vGradient btnHoverTopColor btnHoverBottomColor)
    -- The header's quiet glyph buttons (⟳, the layout toggle).
    ".agents-pane .agents-action" ? do
        padding (px 0) (px 3) (px 0) (px 3)
        fontSize (px 11)
        "background" -: "none"
        color dimColor
        "opacity" -: "0.6"
        "flex" -: "0 0 auto"
    ".agents-pane .agents-action" # hover ? do
        "opacity" -: "1"
        color fgColor
        backgroundImage (vGradient hoverColor hoverColor)
    -- The header: agent count, the state chips, the layout toggle and the
    -- re-read glyph; the search box under them.
    ".agents-pane .agents-head" ? do
        "flex" -: "0 0 auto"
        padding (px 3) (px 0) (px 4) (px 2)
    ".agents-pane .agents-head-row" ? do
        display flex
        "align-items" -: "center"
        "gap" -: "3px"
        "position" -: "relative"
    -- (the space the chips and buttons leave, and no more: what does not fit
    -- is cut, never wrapped — and 'agentLinksJs' swaps the words for the
    -- number and the robot when they would be cut)
    ".agents-pane .agents-head-label" ? do
        fontWeight bold
        color dimColor
        fontSize (px 12)
        "flex" -: "1 1 0px"
        "min-width" -: "0"
        "overflow" -: "hidden"
        "white-space" -: "nowrap"
        "position" -: "relative"
    -- (boxes of their own: an inline span has no width to measure)
    ".agents-pane .agents-head-wide" ? ("display" -: "inline-block")
    ".agents-pane .agents-head-narrow" ? do
        "display" -: "inline-flex"
        "align-items" -: "center"
        "gap" -: "3px"
    ".agents-pane .agents-head-icon" ? do
        "width" -: "13px"
        "height" -: "13px"
        "margin" -: "0"
    ".agents-pane .agents-head-tight .agents-head-label" ? ("min-width" -: "max-content")
    -- The forms not shown: out of the way, but still there to be measured
    -- (the row's fit is worked out from every part's width — 'agentLinksJs').
    let measurable = do
          "position" -: "absolute"
          "visibility" -: "hidden"
          "pointer-events" -: "none"
          "left" -: "0"
          "top" -: "0"
        -- (inherit, not visible: a pane behind another side-bar tab is
        -- visibility:hidden, and a "visible" child would show through it)
        shown = do
          "position" -: "static"
          "visibility" -: "inherit"
          "pointer-events" -: "auto"
    ".agents-pane .agents-head-narrow" ? measurable
    ".agents-pane .agents-head-tight .agents-head-narrow" ? shown
    ".agents-pane .agents-head-tight .agents-head-wide" ? measurable
    ".agents-pane .agents-more" ? measurable
    ".agents-pane .agents-head-fold .agents-more" ? shown
    ".agents-pane .agents-head-fold .agents-fold-hide" ? measurable
    -- ＋ and, beside it, the badge of the kind it starts (a button of its
    -- own: it lists the kinds to choose from).
    ".agents-pane .agents-new" ? do
        "display" -: "inline-flex"
        "align-items" -: "center"
        "gap" -: "0"
        "flex" -: "0 0 auto"
    ".agents-pane .agents-new-type" ? do
        "display" -: "inline-flex"
        "align-items" -: "center"
        "padding" -: "0 3px"
    ".agents-pane .agents-new-glyph" ? do
        "display" -: "inline-flex"
        "width" -: "12px"
        "height" -: "12px"
    ".agents-pane .agents-new-glyph > svg, .agents-pane .agents-new-glyph > img" ? do
        "width" -: "100%"
        "height" -: "100%"

    ".agents-pane .agents-chip" ? do
        "background" -: "none"
        fontSize (px 11)
        padding (px 0) (px 4) (px 0) (px 4)
        color dimColor
        "border" -: "1px solid transparent"
        "flex" -: "0 0 auto"
    ".agents-pane .agents-chip.agents-chip-on" ? do
        color fgColor
        "border" -: "1px solid var(--leksah-selection)"
    ".agents-pane .agents-search" ? do
        "width" -: "calc(100% - 8px)"
        "margin" -: "4px 0 0 0"
        fontSize (px 12)
        padding (px 2) (px 4) (px 2) (px 4)
        color fgColor
        "background" -: "var(--leksah-surface-alt)"
        "border" -: "1px solid var(--leksah-border-faint)"
        borderRadius (px 3) (px 3) (px 3) (px 3)
        "outline" -: "none"
    ".agents-pane .agents-search:focus" ?
        ("border-color" -: "var(--leksah-selection)")
    ".agents-pane .agents-manager-start" ? do
        "margin" -: "0 0 6px 2px"
        "align-self" -: "flex-start"
        padding (px 2) (px 8) (px 2) (px 8)
    ".agents-pane .agents-interrupted" ? do
        "margin" -: "0 0 6px 0"
        padding (px 4) (px 6) (px 4) (px 6)
        "border" -: "1px solid #db6d28"
        borderRadius (px 6) (px 6) (px 6) (px 6)
        fontSize (px 12)
        "display" -: "flex"
        "flex-wrap" -: "wrap"
        "gap" -: "4px 6px"
        "align-items" -: "center"
    ".agents-pane .agents-interrupted-text" ? do
        "flex" -: "1 1 100%"
        "overflow-wrap" -: "anywhere"
    ".agents-pane .agents-interrupted-btn" ?
        padding (px 1) (px 8) (px 1) (px 8)
    ".agents-pane .agents-empty" ? do
        color dimColor
        fontSize (px 12)
        padding (px 2) (px 2) (px 6) (px 2)
        "overflow-wrap" -: "anywhere"
    -- The cards: one column, ordered by CSS (see 'Slot').
    ".agents-pane .agents-list" ? do
        "flex" -: "1 1 auto"
        "min-height" -: "0"
        overflow'
        display flex
        "flex-direction" -: "column"
        "gap" -: "5px"
        "padding" -: "1px 1px 6px 1px"
    ".agents-pane .agents-slot" ? ("flex" -: "0 0 auto")
    -- An agent's face in the workspace tree's session rows.
    ".tree-face" ? do
        "display" -: "inline-flex"
        "vertical-align" -: "middle"
        "margin-right" -: "3px"
    ".tree-face svg" ? do
        "width" -: "16px"
        "height" -: "16px"
  where
    overflow' = "overflow" -: "auto"
