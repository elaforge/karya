-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE CPP #-}
-- | Internal Cmds, that keep bits of Cmd.State up to date that everyone else
-- relies on.
module Cmd.Internal (
    handleUnsynced
    , updateUiState
    , setStyle
    , syncComputed
    , defaultSelectionHooks
    , syncZoomStatus
    , canCheckpoint
#ifdef TESTING
    , recordModifiers
    , syncViews
    , horizontalTileRects
#endif
) where
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Util.GitT as GitT
import qualified Util.Lists as Lists
import qualified Util.Maps as Maps
import qualified Util.Num as Num
import qualified Util.Pretty as Pretty
import qualified Util.Rect as Rect
import qualified Util.Texts as Texts

import qualified App.Config as Config
import qualified App.Path as Path
import qualified Cmd.Cmd as Cmd
import qualified Cmd.Msg as Msg
import qualified Cmd.NoteTrackParse as NoteTrackParse
import qualified Cmd.Perf as Perf
import qualified Cmd.Selection as Selection
import qualified Cmd.TimeStep as TimeStep
import qualified Cmd.Views as Views

import qualified Derive.Attrs as Attrs
import qualified Derive.Parse as Parse
import qualified Derive.ParseTitle as ParseTitle
import qualified Derive.ScoreT as ScoreT
import qualified Derive.ShowVal as ShowVal

import qualified Perform.RealTime as RealTime
import qualified Perform.Signal as Signal
import qualified Ui.Block as Block
import qualified Ui.Color as Color
import qualified Ui.Diff as Diff
import qualified Ui.Event as Event
import qualified Ui.Id as Id
import qualified Ui.Key as Key
import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Sel as Sel
import qualified Ui.Track as Track
import qualified Ui.Types as Types
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig
import qualified Ui.UiMsg as UiMsg
import qualified Ui.Update as Update
import qualified Ui.Zoom as Zoom

import           Global
import           Types


-- * handleUnsynced

{- | Catch 'UiMsg.UiUpdate's from the UI, and update Ui.State or Cmd.State
    accordingly to reflect its changes.

    Unlike other Cmds, the state changes this makes are not synced.  This means
    they can't change anything visible on the GUI!  UiUpdates report changes
    that have already occurred directly on the UI, so syncing them would be
    redundant.  But if there are visible changes that happen as a result, such
    as color changing for focus change, the state update should happen here,
    and the color change should happen in 'updateUiState'.

    The other important difference is that this Cmd is run independently of the
    rest, and is expected to never throw.  This means a downstream Cmd that
    throws can't revert any state changes it made, which is important if they
    are tracking UI state which already changed.  Otherwise, haskell's idea of
    the fltk state will diverge from its real status.
-}
handleUnsynced :: Msg.Msg -> Cmd.CmdId Cmd.Status
handleUnsynced msg = do
    recordModifiers msg
    unsyncedUiUpdates msg

recordModifiers :: Msg.Msg -> Cmd.CmdId ()
recordModifiers (Msg.Ui (UiMsg.UiMsg ctx (UiMsg.MsgEvent mods evt))) = do
    Cmd.modify $ \st -> st { Cmd.stateModifiers = mods }
    -- Record track context when a mouse button goes down and it's the only
    -- one.  Otherwise, keep it, so a chord will retain the context from
    -- where the first button went down.  Clear when all buttons are up.
    case isMouseDown evt of
        Just btn | btns == [btn] -> set (UiMsg.ctxTrack ctx)
            where btns = mapMaybe Key.toMouse (Set.toList mods)
        _ | not (hasMouse mods) -> set Nothing
        _ -> pure ()
    where
    set stateMouseContext = Cmd.modify $ \st -> st { Cmd.stateMouseContext }
recordModifiers _ = pure ()

hasMouse :: Set Key.Modifier -> Bool
hasMouse = any (Maybe.isJust . Key.toMouse)

isMouseDown :: UiMsg.MsgEvent -> Maybe Types.MouseButton
isMouseDown (UiMsg.Mouse (UiMsg.MouseEvent { mouseState })) =
    case mouseState of
        UiMsg.MouseDown btn -> Just btn
        _ -> Nothing
isMouseDown _ = Nothing

-- Returning Done here is a kind of micro-optimization, I could probably
-- also just let them through.
unsyncedUiUpdates :: Msg.Msg -> Cmd.CmdId Cmd.Status
unsyncedUiUpdates (Msg.Ui (UiMsg.UiMsg ctx msg)) = do
    -- Focus is always set in Context, not just UiMsg.Focus.  I think I was
    -- trying to work around the bug where the UI's focus didn't agree with the
    -- haskell state.
    --
    -- This is unsynced, so it updates cmdFrom too, which means 'syncComputed'
    -- can't see the change.  So run the selection hooks here.  If the focus
    -- came from 'Cmd.focus', it's already set, so this is skipped.
    whenJust (UiMsg.ctxFocus ctx) $ \viewId ->
        unlessM ((== Just viewId) <$> Cmd.gets Cmd.stateFocusedView) $ do
            Cmd.modify $ \st -> st { Cmd.stateFocusedView = Just viewId }
            mbSel <- Ui.getSelection viewId Config.insertSelnum
            runSelectionHooks [(viewId, mbSel)]
    case msg of
        -- Already set focus above, nothing to do.
        UiMsg.MsgEvent _ (UiMsg.AuxMsg UiMsg.Focus) -> pure Cmd.Done
        UiMsg.UpdateScreenSize screen screens rect -> do
            Cmd.modify $ \st -> st
                { Cmd.stateScreens =
                    setScreen screen screens rect (Cmd.stateScreens st)
                }
            -- Screens changed, trigger 'syncViewSizes'.
            mapM_ Ui.damageView . Map.keys =<< Ui.gets Ui.stateViews
            pure Cmd.Done
        UiMsg.UiUpdate _ (UiMsg.UpdateInput {}) -> do
            -- The floating input sends its UpdateInput when it closes, so this
            -- implicitly means turn off stateFloatingInput.  TODO It's a bit
            -- unpleasant that it's implicit, maybe there should be a dedicated
            -- floating input open marker, like there is with focus.
            when (UiMsg.ctxFloatingInput ctx /= UiMsg.NoFloating) $
                Cmd.modifyEditState $ \st -> st
                    { Cmd.stateFloatingInput = False }
            pure Cmd.Continue
        UiMsg.UiUpdate viewId update -> do
            uiUpdate ctx viewId update
            -- return Continue to give 'updateUiState' a crack at it
            pure Cmd.Continue
        -- The rest of the UiUpdates are UiMsg.Mouse etc, handled by
        -- 'recordKeys'.
        _ -> pure Cmd.Continue
unsyncedUiUpdates _ = pure Cmd.Continue

setScreen :: Int -> Int -> Rect.Rect -> [Rect.Rect] -> [Rect.Rect]
setScreen screen screens rect =
    take screens . Lists.updateAt Rect.empty screen (const adjusted)
    where
    -- Subtract out windowDecorationH because it's unusable space.
    adjusted = Rect.xywh
        rect.x (rect.y + Config.windowDecorationH)
        rect.w (rect.h - Config.windowDecorationH)

-- | Subset of unsyncedUiUpdates that operates on Ui.State.
--
-- TODO Ui.M proves it doesn't do Cmd.M things, but it makes it polymorphic.
-- But, it's in the same module as its caller so should get monomorphized, so
-- not a problem?
uiUpdate :: Ui.M m => UiMsg.Context -> ViewId -> UiMsg.UiUpdate -> m ()
uiUpdate ctx viewId update = case update of
    UiMsg.UpdateTrackScroll hpos -> Ui.setTrackScroll viewId hpos
    UiMsg.UpdateTimeScroll offset -> Ui.modifyZoom viewId $ \zoom ->
        zoom { Zoom.offset = offset }
    UiMsg.UpdateViewResize rect padding -> do
        view <- Ui.getView viewId
        when (rect /= Block.viewRect view) $ Ui.setViewRect viewId rect
        when (Block.viewPadding view /= padding) $
            Ui.setViewPadding viewId padding
    UiMsg.UpdateTrackWidth width suggestedWidth -> case maybeTracknum of
        Just tracknum -> do
            blockId <- Ui.blockIdOf viewId
            collapsed <- Block.isCollapsed <$>
                Ui.trackFlags blockId tracknum
            -- fltk shouldn't send widths for collapsed tracks, but it does
            -- anyway because otherwise it would have to cache the track sizes
            -- to know which one changed.  See BlockView::track_tile_cb.
            unless collapsed $
                Ui.setTrackWidth blockId tracknum width
            when (suggestedWidth > 0) $
                Ui.setTrackSuggestedWidth blockId tracknum suggestedWidth
        Nothing -> Ui.throw $ "update with no track: " <> showt update
    -- Handled by 'uiUpdateState'.
    UiMsg.UpdateClose -> pure ()
    -- Handled in caller, modifies Cmd.State.
    UiMsg.UpdateInput {} -> pure ()
    where
    maybeTracknum = fst <$> UiMsg.ctxTrack ctx


-- * record ui updates

-- | This is the other half of 'uiUpdate', whose output is synced like normal
-- Cmds.  When its a block update I have to update the other views.
--
-- TODO these can be rolled back on exception, but should they?  They are also
-- UI updates!  Just they need to diff.
updateUiState :: Cmd.M m => Msg.Msg -> m Cmd.Status
updateUiState msg = do
    (ctx, viewId, update) <- Cmd.abortUnless (updateOf msg)
    uiUpdateState ctx viewId update

uiUpdateState :: Cmd.M m => UiMsg.Context -> ViewId -> UiMsg.UiUpdate
    -> m Cmd.Status
uiUpdateState ctx viewId = \case
    UiMsg.UpdateInput (Just text)
        -- Let Edit.handleFloatingInput get it.
        | UiMsg.ctxFloatingInput ctx /= UiMsg.NoFloating -> pure Cmd.Continue
        | otherwise -> do
            view <- Ui.getView viewId
            updateInput (Block.viewBlock view) text
            pure Cmd.Done
    -- UiMsg.UpdateTimeScroll {} -> syncZoomStatus viewId
    UiMsg.UpdateClose -> Views.close viewId >> pure Cmd.Done
    _ -> pure Cmd.Done
    where
    updateInput blockId text = case maybeTracknum of
        Just tracknum -> Ui.eventTrackAt blockId tracknum >>= \case
            Just trackId -> Ui.setTrackTitle trackId text
            Nothing -> Ui.throw $ showt (UiMsg.UpdateInput (Just text))
                <> " on non-event track " <> showt tracknum
        Nothing -> Ui.setBlockTitle blockId text
    maybeTracknum = fst <$> UiMsg.ctxTrack ctx

updateOf :: Msg.Msg -> Maybe (UiMsg.Context, ViewId, UiMsg.UiUpdate)
updateOf (Msg.Ui (UiMsg.UiMsg ctx (UiMsg.UiUpdate viewId update))) =
    Just (ctx, viewId, update)
updateOf _ = Nothing


-- * set style

setStyle :: Track.SetStyleHigh
setStyle = Track.SetStyleHigh trackBg eventStyle

-- | Set the style of an event based on its contents.  This is hardcoded
-- for now but it's easy to put in StaticConfig if needed.
eventStyle :: Id.Namespace -> Map BlockId a -> BlockId -> Bool
    -> Event.EventStyle
eventStyle namespace blocks blockId hasNoteChildren title event =
    integrated $
        Config.eventStyle (styleOf (Event.text event)) (Event.style event)
    where
    integrated
        | Maybe.isNothing (Event.stack event) = id
        | otherwise = Config.integratedStyle
    styleOf text
        | Parse.commentRemove `Text.isPrefixOf` text = Config.Commented
        | otherwise = case Parse.parseExpr text of
            Left _ -> Config.Error
            Right _
                | Parse.comment `Text.isPrefixOf` title -> Config.Commented
                | ParseTitle.isNoteTrack title ->
                    if hasNoteChildren then Config.NoteParent
                    else if isBlockCall text then Config.NoteBlockCall
                    else Config.Note
                | ParseTitle.isPitchTrack title -> Config.Pitch
                | otherwise -> Config.Control
    isBlockCall = not . null . NoteTrackParse.blockCallsOf False toBlockId
    toBlockId = NoteTrackParse.toBlockId blocks namespace (Just blockId)

-- | Set the track background color.
trackBg :: Track.Track -> Color.Color
trackBg track
    | Parse.comment `Text.isPrefixOf` title =
        Color.brightness 0.75 $ Track.trackBg track
    | ParseTitle.isPitchTrack title = Color.brightness 1.7 Config.pitchColor
    | ParseTitle.isControlTrack title =
        Color.brightness 1.7 Config.controlColor
    | otherwise = Track.trackBg track
    where title = Track.trackTitle track

-- * sync

-- | Sync computed state, derived from other state changes.  This is called
-- after every non-failing cmd.
syncComputed :: Ui.State -> Cmd.State -> Update.UiDamage -> Cmd.CmdId Cmd.Status
syncComputed uiFrom cmdFrom damage = do
    uiTo <- Ui.get
    Cmd.modify $ updateSaved damage uiFrom uiTo
    cmdTo <- Cmd.get
    let updates = fst $ Diff.run $ Diff.diffViews uiFrom uiTo damage
        newViews = mapMaybe isCreateView updates
        editState = Cmd.stateEdit cmdTo
    let neq get = get cmdFrom /= get cmdTo
    when (not (null newViews)
            || neq Cmd.stateEdit
            || neq Cmd.stateSaved
            || neq Cmd.stateSaveFile) $
        syncEditState (getSaveStatus cmdTo) editState
    syncPlayState $ Cmd.statePlay cmdTo
    syncSaveFile (Cmd.scorePathShort cmdTo) (fst <$> Cmd.stateSaveFile cmdTo)
    syncDefaults $ Ui.config#UiConfig.default_ #$ uiTo
    -- Selection changes, plus the selection of a view focused by 'Cmd.focus'.
    -- Focus changes from the UI are handled in 'unsyncedUiUpdates'.
    focusSel <- case cmdTo.stateFocusedView of
        Just viewId | cmdFrom.stateFocusedView /= Just viewId ->
            -- The view could have been destroyed later in the same cmd.
            ifM (Maybe.isJust <$> Ui.lookupView viewId)
                ((:[]) . (viewId,) <$>
                    Ui.getSelection viewId Config.insertSelnum)
                (pure [])
        _ -> pure []
    runSelectionHooks $ mapMaybe selectionUpdate updates ++ focusSel
    -- forM_ (newViews ++ mapMaybe zoomUpdate updates) syncZoomStatus
    views <- Ui.gets Ui.stateViews
    syncViews $ damagedViewsIds views damage
    pure Cmd.Continue
    where
    isCreateView (Update.View viewId Update.CreateView) = Just viewId
    isCreateView _ = Nothing
    selectionUpdate (Update.View viewId (Update.Selection selnum sel))
        | selnum == Config.insertSelnum = Just (viewId, sel)
    selectionUpdate _ = Nothing
    -- zoomUpdate (Update.View viewId (Update.Zoom {})) = Just viewId
    -- zoomUpdate _ = Nothing

-- | Flip 'Cmd._savedState' if the score has changed.  "Cmd.Save" will turn it
-- back on after a save.
updateSaved :: Update.UiDamage -> Ui.State -> Ui.State -> Cmd.State
    -> Cmd.State
updateSaved damage uiFrom uiTo cmdState = case savedState of
    Cmd.JustLoaded -> cmdState
        { Cmd.stateSaved = Cmd.Saved Cmd.SavedChanges editorOpen }
    Cmd.SavedChanges
        | Maybe.isNothing (canCheckpoint cmdState)
            && Diff.scoreChanged uiFrom uiTo damage ->
        cmdState { Cmd.stateSaved = Cmd.Saved Cmd.UnsavedChanges editorOpen }
    _ -> cmdState
    where Cmd.Saved savedState editorOpen = Cmd.stateSaved cmdState

-- | Return Just if there will be a git checkpoint.  'updateSaved' has to
-- predict this because by the time 'Cmd.Undo.saveHistory' runs, it's too
-- late to make Ui.State changes.
--
-- This is not defined in Cmd.Undo to avoid a circular import.
canCheckpoint :: Cmd.State -> Maybe (Path.Canonical, GitT.Commit)
    -- ^ I need both a repo and a previous commit to checkpoint.
canCheckpoint cmdState = case (Cmd.stateSaveFile cmdState, prev) of
    (Just (Cmd.ReadWrite, Cmd.SaveRepo repo), Just commit) ->
        Just (repo, commit)
    _ -> Nothing
    where
    prev = Cmd.histLastCommit $ Cmd.stateHistoryConfig cmdState

-- ** view sizes

-- | Make damaged views fit their tracks and the screen height, and retile
-- screens where a view changed.
--
-- This runs on every cmd, so it only retiles screens whose views differ from
-- 'Cmd.stateTiled', rather than on every damage, which includes things like
-- selection changes.
syncViews :: Set ViewId -> Cmd.CmdId ()
syncViews damaged | Set.null damaged = pure ()
syncViews damaged = do
    screens <- Cmd.gets Cmd.stateScreens
    tiled <- Cmd.gets Cmd.stateTiled
    -- Destroyed views are damaged but gone, so only fit live ones.
    live <- Ui.gets $ flip Map.restrictKeys damaged . Ui.stateViews
    mapM_ (uncurry (fitSize screens)) (Map.toList live)
    views <- Ui.gets Ui.stateViews
    -- The old position covers closes and moves between screens, the new
    -- position covers creates and moves within or into a screen.
    let affected = Set.fromList $ map (screenOf screens) $ concat
            [ Maybe.catMaybes [old, new]
            | viewId <- Set.toList damaged
            , let old = Map.lookup viewId tiled
            , let new = Block.viewRect <$> Map.lookup viewId views
            , old /= new
            ]
    unless (Set.null affected) $ do
        let byScreen = windowsByScreen screens
                (map (second Block.viewRect) (Map.toList views))
        forM_ affected $ \screen ->
            retile screen (Map.findWithDefault [] screen byScreen)
    -- Record every view, since retile moves undamaged ones too.  This also
    -- drops destroyed views.
    tiled <- Ui.gets $ fmap Block.viewRect . Ui.stateViews
    Cmd.modify $ \st -> st { Cmd.stateTiled = tiled }

-- | Set the view to its tracks' width, and the full height of its screen.
fitSize :: [Rect.Rect] -> ViewId -> Block.View -> Cmd.CmdId ()
fitSize screens viewId view = do
    block <- Ui.getBlock view.viewBlock
    let rect = view.viewRect
        screen = screenOf screens rect
    Ui.setViewRect viewId $ Rect.xywh rect.x screen.y
        (Views.width view.viewPadding.left block) screen.h

windowsByScreen :: [Rect.Rect] -> [(a, Rect.Rect)] -> Map Rect.Rect [a]
windowsByScreen screens views =
    Maps.multimap [(screenOf screens r, viewId) | (viewId, r) <- views]

screenOf :: [Rect.Rect] -> Rect.Rect -> Rect.Rect
screenOf screens = Cmd.screenOf screens . Rect.center

retile :: Cmd.M m => Rect.Rect -> [ViewId] -> m ()
retile screen viewIds = do
    views <- mapM Ui.getView viewIds
    mapM_ (uncurry Ui.setViewRect) $ tileScreen screen $
        zip viewIds (map Block.viewRect views)

-- | Arrange views horizontally on each screen.  They'll overlap if there isn't
-- room for all of them.
tileScreen :: Rect.Rect -> [(a, Rect.Rect)] -> [(a, Rect.Rect)]
tileScreen screen viewRects =
    zip viewIds (horizontalTileRects screen rects)
    where (viewIds, rects) = unzip (Lists.sortOn (Rect.x . snd) viewRects)

horizontalTileRects :: Rect.Rect -> [Rect.Rect] -> [Rect.Rect]
horizontalTileRects screen rects = zipWith place rects xs
    where
    place rect x = Rect.place x screen.y rect
    xs = scanl (+) screen.x (map (subtract overlap . Rect.w) rects)
    overlap = case rects of
        _ : _ : _ ->
            max 0 $ (Num.sum (map Rect.w rects) - Rect.w screen)
                `div` (length rects - 1)
        -- 0 or 1 rects are not going to have any overlap.
        _ -> 0

damagedViewsIds :: Map ViewId Block.View -> Update.UiDamage -> Set ViewId
damagedViewsIds views damage = damage._views
    <> if Set.null damage._blocks then mempty else Set.fromAscList
        [ viewId
        | (viewId, view) <- Map.toAscList views
        , Set.member (Block.viewBlock view) damage._blocks
        ]

-- ** hooks

-- | 'runSelectionHooks' runs these.  The idea was that it can be extended
-- for special tracks or ad-hoc.
defaultSelectionHooks :: [[(a, Maybe Cmd.TrackSelection)] -> Cmd.CmdId ()]
defaultSelectionHooks =
    [ mapM_ (syncSelectionStatus . snd)
    , mapM_ (syncSelectionControl . snd)
    ]

-- | These run on each selection change and focus change, via 'syncComputed'.
runSelectionHooks :: [(ViewId, Maybe Sel.Selection)] -> Cmd.CmdId ()
runSelectionHooks [] = pure ()
runSelectionHooks sels = do
    selTracks <- forM sels $ \(viewId, mbSel) -> case mbSel of
        Nothing -> pure (viewId, Nothing)
        Just sel -> do
            blockId <- Ui.blockIdOf viewId
            mbTrackId <- Ui.eventTrackAt blockId (Selection.selPointTrack sel)
            pure (viewId, Just (sel, blockId, mbTrackId))
    hooks <- Cmd.gets (Cmd.hooksSelection . Cmd.stateHooks)
    mapM_ ($ selTracks) hooks


-- ** sync

syncEditState :: Cmd.M m => SaveStatus -> Cmd.EditState -> m ()
syncEditState saveStatus st = do
    syncEditBox saveStatus st
    syncStepStatus st
    syncOctaveStatus st
    syncRecordedActions (Cmd.stateRecordedActions st)
    syncInstrumentAttributes (Cmd.stateInstrumentAttributes st)

-- | The two upper boxes reflect the edit state.  The lower box is red for
-- 'Cmd.ValEdit' or dark red for 'Cmd.MethodEdit'.  The upper box is green
-- for 'Cmd.stateAdvance' mode, and red otherwise.
--
-- The lower box has a @K@ if 'Cmd.stateKbdEntry' mode is enabled, and the
-- upper box has an @o@ if 'Cmd.stateChord' mode is enabled.  The upper box
-- also has a @\/@ if the score state hasn't been saved to disk, or @x@ if
-- it can't save to disk because there is no save file.
syncEditBox :: Cmd.M m => SaveStatus -> Cmd.EditState -> m ()
syncEditBox saveStatus st = do
    Cmd.setStatus Config.statusRecord $
        if Cmd.stateRecordVelocity st then Just "vel" else Nothing
    Cmd.setEditBox skel track
    where
    mode = Cmd.stateEditMode st
    skel = Block.Box (skelColor mode (Cmd.stateAdvance st)) $
        (if Cmd.stateChord st then snd else fst) $ case saveStatus of
            -- Behold my cutesy attempt to fit in both bits of info.
            CantSave -> ('x', '⊗')
            Unsaved ->  ('/', 'ø')
            Saved ->    (' ', 'o')
    track = Block.Box (editColor mode)
        (if Cmd.stateKbdEntry st then 'K' else ' ')

data SaveStatus = CantSave | Unsaved | Saved deriving (Eq, Show)

getSaveStatus :: Cmd.State -> SaveStatus
getSaveStatus state = case Cmd.stateSaveFile state of
    Nothing -> CantSave
    Just (Cmd.ReadOnly, _) -> CantSave
    Just (Cmd.ReadWrite, _)
        | editorOpen || savedState /= Cmd.SavedChanges -> Unsaved
        | otherwise -> Saved
        where Cmd.Saved savedState editorOpen = Cmd.stateSaved state

skelColor :: Cmd.EditMode -> Bool -> Color.Color
skelColor Cmd.NoEdit _ = editColor Cmd.NoEdit
skelColor _ advance
    -- Advance mode is only relevent for ValEdit.
    | advance = Config.advanceColor
    | otherwise = Config.noAdvanceColor

editColor :: Cmd.EditMode -> Color.Color
editColor mode = case mode of
    Cmd.NoEdit -> Config.boxColor
    Cmd.ValEdit -> Config.valEditColor
    Cmd.MethodEdit -> Config.methodEditColor

syncStepStatus :: Cmd.M m => Cmd.EditState -> m ()
syncStepStatus st =
    Cmd.setStatus Config.statusStep $ Just $ stepStatus <> durStatus
    where
    stepStatus = TimeStep.showTimeStep (Cmd.stateTimeStep st)
    durStatus = orient <> TimeStep.showTimeStep (Cmd.stateNoteDuration st)
    orient = case Cmd.stateNoteOrientation st of
        Types.Positive -> "+"
        Types.Negative -> "-"

syncOctaveStatus :: Cmd.M m => Cmd.EditState -> m ()
syncOctaveStatus st = do
    let octave = Cmd.stateKbdEntryOctave st
    -- This is technically global state and doesn't belong in the block's
    -- status line, but I'm used to looking for it there, so put it in both
    -- places.
    Cmd.setStatus Config.statusOctave (Just (showt octave))

syncRecordedActions :: Cmd.M m => Cmd.RecordedActions -> m ()
syncRecordedActions actions =
    Cmd.setStatus Config.statusRecordedActions $
        if Map.null actions then Nothing else Just $
            Text.intercalate ", "
                [ Text.singleton i <> "-" <> pretty act
                | (i, act) <- Map.toAscList actions
                ]

syncInstrumentAttributes :: Cmd.M m =>
    Map ScoreT.Instrument Attrs.Attributes -> m ()
syncInstrumentAttributes instAttrs =
    Cmd.setStatus Config.statusInstrumentAttrs $ if Map.null instAttrs
        then Nothing else Just $ Text.unwords
            [ ShowVal.showVal inst <> ":" <> ShowVal.showVal attrs
            | (inst, attrs) <- Map.toAscList instAttrs
            ]

syncPlayState :: Cmd.M m => Cmd.PlayState -> m ()
syncPlayState st = do
    Cmd.setStatus Config.statusPlayStep $
        if Cmd.statePlayStep st == Cmd.statePlayStep Cmd.initialPlayState
            then Nothing
            else Just $ TimeStep.showTimeStep (Cmd.statePlayStep st)
    Cmd.setStatus Config.statusPlayMult $
        if Cmd.statePlayMultiplier st == 1
            then Nothing
            else Just $ ShowVal.showVal (Cmd.statePlayMultiplier st)

syncSaveFile :: Cmd.M m => Maybe FilePath -> Maybe Cmd.Writable -> m ()
syncSaveFile mbScorePath writable =
    Cmd.setStatus Config.statusSaveFile $ case mbScorePath of
        Nothing -> Nothing
        Just scorePath -> Just $ txt scorePath
            <> if writable == Just Cmd.ReadOnly then " (ro)" else ""

syncDefaults :: Cmd.M m => UiConfig.Default -> m ()
syncDefaults (UiConfig.Default tempo) =
    Cmd.setStatus Config.statusTempo $
        if tempo == 1 then Nothing else Just (pretty tempo)

-- Zoom is actually not very useful, so this is disabled for now.  I'll leave
-- it here and the callers in place instead of deleting them so if I change my
-- mind then I still know where all the callers should be.
syncZoomStatus :: Cmd.M m => ViewId -> m ()
syncZoomStatus _ = pure ()
-- syncZoomStatus viewId = do
--     view <- Ui.getView viewId
--     Cmd.setViewStatus viewId Config.statusZoom
--         (Just (pretty (Block.viewZoom view)))

-- * selection

syncSelectionStatus :: Cmd.M m => Maybe Cmd.TrackSelection -> m ()
syncSelectionStatus = \case
    Nothing -> do
        Cmd.setStatus Config.statusSelection Nothing
        Cmd.setStatus Config.statusTrackId Nothing
    Just (sel, blockId, maybeTrackId) -> do
        ns <- Ui.getNamespace
        startSecs <- realtime blockId maybeTrackId $ Sel.min sel
        endSecs <- realtime blockId maybeTrackId $ Sel.max sel
        Cmd.setStatus Config.statusSelection $
            Just $ selectionStatus sel startSecs endSecs
        Cmd.setStatus Config.statusTrackId $
            Just $ trackSelectionStatus ns sel maybeTrackId
        -- This didn't seem too useful, but maybe I'll change my mind?
        -- Info.setInstrumentStatus blockId (Sel.curTrack sel)
    where
    realtime blockId maybeTrackId t = justm Perf.lookupRoot $ \perf ->
        Perf.lookupRealtime perf blockId maybeTrackId t

selectionStatus :: Sel.Selection -> Maybe RealTime -> Maybe RealTime -> Text
selectionStatus sel startSecs endSecs =
    scoreRange <> "t" `Texts.unwords2` case get startSecs endSecs of
        Just (start, end) | realRange /= scoreRange -> realRange <> "s"
            where realRange = showRange showReal start end
        _ -> ""
    where
    scoreRange = showRange showScore (Sel.min sel) (Sel.max sel)
    get (Just a) (Just b) = Just (a, b)
    get (Just a) Nothing = Just (a, a)
    get Nothing (Just b) = Just (b, b)
    get Nothing Nothing = Nothing
    -- ScoreTime tends to be low numbers and have fractions.  RealTime is
    -- just seconds though, so unless there's a unicode fraction, just use
    -- decimal notation.
    showScore = Pretty.fraction True . ScoreTime.toDouble
    showReal = Pretty.fraction False . RealTime.toSeconds

showRange :: (Eq a, Num a) => (a -> Text) -> a -> a -> Text
showRange fmt start end = fmt start
    <> if start == end then "" else "-" <> fmt end
    <> " (" <> fmt (end - start) <> ")"

trackSelectionStatus :: Id.Namespace -> Sel.Selection -> Maybe TrackId -> Text
trackSelectionStatus ns sel maybeTrackId =
    Text.unwords $ filter (not . Text.null)
        [ showt tstart
            <> (if tstart == tend then "" else Text.cons '-' (showt tend))
        , maybe "" (Id.showShort ns . Id.unpackId) maybeTrackId
        ]
    where (tstart, tend) = Sel.trackRange sel

-- ** selection control value

syncSelectionControl :: Cmd.M m => Maybe Cmd.TrackSelection -> m ()
syncSelectionControl (Just (sel, blockId, Just trackId)) = do
    status <- trackControl blockId trackId (Selection.selPoint sel)
    Cmd.setStatus Config.statusControl $ ("c"<>) <$> status
syncSelectionControl _ = Cmd.setStatus Config.statusControl Nothing

-- | This uses 'Cmd.perfTrackSignals' rather than 'Cmd.perfTrackDynamic'
-- because track dynamics have the callers controls on a control track
trackControl :: Cmd.M m => BlockId -> TrackId -> ScoreTime -> m (Maybe Text)
trackControl blockId trackId pos =
    justm (parseTitle <$> Ui.getTrackTitle trackId) $ \ctype ->
    case ctype of
        -- Since I'm using TrackSignals, I just have numbers, not proper
        -- pitches.  So I could show pitches, but it would just be an NN,
        -- which doesn't seem that useful.
        ParseTitle.Pitch {} -> pure Nothing
        _ -> justm (Cmd.lookupPerformance blockId) $ \perf -> pure $ do
            tsig <- Map.lookup (blockId, trackId)
                (Cmd.perfTrackSignals perf)
            pure $ showVal ctype (Track.tsSignal tsig) $
                Track.signalAt pos tsig
    where
    parseTitle = either (const Nothing) Just . ParseTitle.parseControlType
    showVal ctype sig = case ctype of
        ParseTitle.Tempo {} -> ShowVal.showVal
        _
            | Signal.minimum sig < -1 || Signal.maximum sig > 1 ->
                ShowVal.showVal
            | otherwise -> ShowVal.showHexVal
