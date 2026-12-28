-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
{- | Cmds to create and destroy blocks, views, tracks, and rulers.

    IDs are automatically created from the stateNamespace and the other IDs in
    existence.  In general I think it's a bad idea to try to hard to give IDs
    descriptive names because there's nothing keeping them that way.  The
    description should be in the track title.  Even the given numbers will get
    out of date with their position in the block.

    However, I do allow some naming beyond simple numbers for things which are
    unlikely to change, like tempo tracks and rulers, which don't have any
    other title.  And block IDs are used by the sub-derive mechanism, so those
    should be nameable.
-}
module Cmd.Create (
    -- * global modifications
    renameProject
    , renameRuler
    , renameRulers
    , renameBlock
    , orphanTracks
    , orphanRulers
    -- * block
    , blockFromTemplate
    , namedBlockFromTemplate
    , block
    , namedBlock
    , destroyBlock, destroyBlockUi
    -- * view
    , unfittedView
    , sizedView
    , view
    , viewOrFocus
    -- * track
    , spliceBelow
    , spliceAbove
    , spliceAboveAncestors
    , insertBranch
    , insertTrackRight
    , trackFocus
    , track
    , noteTrack
    , emptyTrack
    , lastTracknum
    , trackEvents
    , destroySelectedTracks
    -- * ruler
    , ruler
    , newRuler
    , setBlockRuler
#ifdef TESTING
    , module Cmd.Create
#endif
) where
import qualified Control.Monad.State.Strict as Monad.State
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Tree as Tree

import qualified Util.Lists as Lists
import qualified Util.Ranges as Ranges
import qualified Util.Rect as Rect
import qualified Util.Trees as Trees

import qualified App.Config as Config
import qualified Cmd.Cmd as Cmd
import qualified Cmd.Selection as Selection
import qualified Cmd.Views as Views
import qualified Derive.ParseTitle as ParseTitle

import qualified Ui.Block as Block
import qualified Ui.Events as Events
import qualified Ui.GenId as GenId
import qualified Ui.Id as Id
import qualified Ui.Ruler as Ruler
import qualified Ui.Sel as Sel
import qualified Ui.Track as Track
import qualified Ui.TrackTree as TrackTree
import qualified Ui.Transform as Transform
import qualified Ui.Types as Types
import qualified Ui.Ui as Ui
import qualified Ui.Update as Update

import           Global
import           Types


-- * global modifications

-- | Set the project to the given value and renamespace the old project to the
-- new one.  'Cmd.stateSaveFile' is not modified, so it will keep saving to
-- the old save file.
renameProject :: Ui.M m => Id.Namespace -> m ()
renameProject ns = do
    oldNs <- Ui.getNamespace
    renamespace oldNs ns
    Ui.setNamespace ns

-- | Rename all IDs in namespace @from@ to @to@.
renamespace :: Ui.M m => Id.Namespace -> Id.Namespace -> m ()
renamespace from to = Transform.mapNamespace $ \ns ->
    if ns == from then to else ns

renameRuler :: Ui.M m => RulerId -> RulerId -> m ()
renameRuler rulerId newName = Transform.mapRulerIds $ \id ->
    if Id.RulerId id == rulerId then Id.unpackId newName else id

-- | Rename multiple RulerIds at once.  This can swap two IDs without
-- colliding.
renameRulers :: Ui.M m => [(RulerId, Id.Id)] -> m ()
renameRulers pairs = Transform.mapRulerIds $ \id ->
    fromMaybe id $ lookup (Id.RulerId id) pairs

renameBlock :: Ui.M m => BlockId -> Id.Id -> m ()
renameBlock blockId newName = Transform.mapBlockIds $ \id ->
    if Id.BlockId id == blockId then newName else id

-- | Find tracks which are not found in any block.  Probably used to pass them
-- to Ui.destroyTrack for \"gc\".
orphanTracks :: Ui.M m => m (Set TrackId)
orphanTracks = do
    blocks <- Ui.gets (Map.elems . Ui.stateBlocks)
    let refTracks = Set.fromList (concatMap Block.blockTrackIds blocks)
    tracks <- Ui.gets (Set.fromAscList . Map.keys . Ui.stateTracks)
    pure $ tracks `Set.difference` refTracks

-- | Like 'orphanTracks' but more efficiently check if a single track is an
-- orphan.
orphanTrack :: Ui.M m => TrackId -> m Bool
orphanTrack trackId = do
    blocks <- Ui.gets (Map.elems . Ui.stateBlocks)
    pure $ any ((trackId `elem`) . Block.blockTrackIds) blocks

-- | Find rulers which are not found in any block.
orphanRulers :: Ui.M m => m [RulerId]
orphanRulers = do
    blocks <- Ui.gets (Map.elems . Ui.stateBlocks)
    let refRulers = Set.fromList (concatMap Block.blockRulerIds blocks)
    rulers <- Ui.gets (Set.fromAscList . Map.keys . Ui.stateRulers)
    pure $ Set.toList (rulers `Set.difference` refRulers)


-- * block

blockFromTemplate :: Ui.M m => Bool -> BlockId -> m BlockId
blockFromTemplate copyEvents templateId =
    namedBlockFromTemplate copyEvents templateId =<< GenId.blockId Nothing

-- | Create a block which is a copy of another.
namedBlockFromTemplate :: Ui.M m => Bool -- ^ copy the events
    -> BlockId -> Id.Id -> m BlockId
namedBlockFromTemplate copyEvents templateId name = do
    rulerId <- Ui.blockRuler templateId
    blockId <- namedBlock name rulerId
    template <- Ui.getBlock templateId
    Ui.setBlockTitle blockId (Block.blockTitle template)
    let tracks = drop 1 (Block.blockTracks template)
    newTids <- mapMaybeM (addTrack blockId) (zip [1..] tracks)
    -- Copy over the flags and merge status.  I have to merge the analogous
    -- tracks in the new block.
    let oldToNew = Map.fromList $ zip
            (Block.trackIdsOf (map Block.tracklikeId tracks))
            newTids
    forM_ (zip [1..] tracks) $ \(tracknum, btrack) -> do
        Ui.modifyTrackFlags blockId tracknum
            (const (Block.trackFlags btrack))
        Ui.setMergedTracks blockId tracknum $
            Set.fromList $ mapMaybe (`Map.lookup` oldToNew) $ Set.toList $
            Block.trackMerged btrack
    whenM (Ui.hasExplicitSkeleton blockId) $
        Ui.setSkeleton blockId =<< Ui.getSkeleton templateId
    pure blockId

    where
    addTrack blockId (tracknum, btrack) = case Block.tracklikeId btrack of
        Block.TId tid rid -> do
            track <- Ui.getTrack tid
            Just <$> trackEvents blockId rid tracknum
                (Block.trackWidth btrack)
                (Track.track (Track.trackTitle track)
                    (if copyEvents then Track.trackEvents track else mempty))
        _ -> do
            Ui.insertTrack blockId tracknum btrack
            pure Nothing

-- | BlockIds look like @ns\/b1@, @ns\/b2@, etc.
block :: Ui.M m => RulerId -> m BlockId
block = subBlock Nothing

-- | Create a block whose BlockId is prefixed by another: @ns/parent.b1@.
-- The relative block call mechanism supported by the default block call means
-- you can call it from the parent by just writing @.b1@.
subBlock :: Ui.M m => Maybe BlockId -> RulerId -> m BlockId
subBlock maybeParent rulerId = do
    blockId <- GenId.blockId maybeParent
    Ui.createBlock blockId ""
        [Block.track (Block.RId rulerId) Config.rulerWidth]

-- | Create a block with the given ID name.  Useful for blocks meant to be
-- sub-derived.  If the name doesn't contain a @\/@, it gets the current
-- namespace.
namedBlock :: Ui.M m => Id.Id -> RulerId -> m BlockId
namedBlock name rulerId = Ui.createBlock name ""
    [Block.track (Block.RId rulerId) Config.rulerWidth]

destroyBlock :: Cmd.M m => BlockId -> m ()
destroyBlock blockId = do
    -- Ui.destroyBlock will remove the views, but doing this first will
    -- find a home for focus.
    viewIds <- Map.keys <$> Ui.viewsOf blockId
    mapM_ Views.close viewIds
    destroyBlockUi blockId

-- | Delete a block and any views it appears in.  Also delete any tracks
-- that only appeared in that block.
destroyBlockUi :: Ui.M m => BlockId -> m ()
destroyBlockUi blockId = do
    block <- Ui.getBlock blockId
    let trackIds = Block.blockTrackIds block
        rulerIds = Block.blockRulerIds block
    Ui.destroyBlock blockId
    orphans <- orphanTracks
    mapM_ Ui.destroyTrack (filter (`Set.member` orphans) trackIds)
    orphans <- orphanRulers
    mapM_ Ui.destroyRuler (filter (`elem` orphans) rulerIds)

-- * view

-- | Create a view without knowing about screens.  It'll guess, assuming
-- we have one screen with unknown width.
--
-- The purpose is to create views in a Ui context, which doesn't know about
-- screens yet.
unfittedView :: Ui.M m => BlockId -> m ViewId
unfittedView = viewOnScreen Nothing

-- | This is like 'unfittedView', but tries to fit the view size to its
-- contents.
--
-- It's in Cmd.M since it needs the screen dimensions.
--
-- Views created during setup are likely to not have the correct height.
-- That's because I haven't received the screen resolution from fltk yet so
-- I make a guess in 'Cmd.getScreen'.  It should be corrected in
-- 'Internal.syncViewSizes'.
view :: Cmd.M m => BlockId -> m ViewId
view blockId = do
    -- Create on the screen with the focused view.
    screen <- maybe (Cmd.getScreen Nothing) viewScreen
        =<< Cmd.lookupFocusedView
    viewId <- viewOnScreen (Just screen) blockId
    Views.zoomToRuler viewId
    pure viewId

viewOnScreen :: Ui.M m => Maybe Rect.Rect -> BlockId -> m ViewId
viewOnScreen mbScreen blockId = do
    block <- Ui.getBlock blockId
    let width = Views.width Config.viewLeftPadding block
    otherViews <- Ui.gets $ map Block.viewRect . Map.elems . Ui.stateViews
    let (x, y) = findRect mbScreen width otherViews
    let rect = Rect.xywh x y width (maybe (snd Config.viewSize) (.h) mbScreen)
    sizedView blockId rect

sizedView :: Ui.M m => BlockId -> Rect.Rect -> m ViewId
sizedView blockId rect = do
    viewId <- GenId.viewId blockId
    block <- Ui.getBlock blockId
    viewId <- Ui.createView viewId $
        Block.view block blockId rect Config.zoom
    -- Automatically set the selection on a new view, so it has focus.
    let maybeTracknum = case Block.blockTracks block of
            [] -> Nothing
            [_] -> Just 0
            _ -> Just 1
    whenJust maybeTracknum $ \tracknum ->
        Ui.setSelection viewId Config.insertSelnum $
            Just $ Sel.point tracknum 0 Sel.Positive
            -- TODO I should use the current orientation, but that would make
            -- this and all its callers dependent on Cmd, or need another arg.
    pure viewId

-- | Create a view, or focus on it if it already exists.
viewOrFocus :: Cmd.M m => BlockId -> m (Maybe ViewId)
    -- ^ Just ViewId if a new one was created.
viewOrFocus blockId = do
    views <- Ui.viewsOf blockId
    maybe (Just <$> view blockId) (\vid -> Cmd.focus vid *> pure Nothing)
        (Lists.head (Map.keys views))

viewScreen :: Cmd.M m => ViewId -> m Rect.Rect
viewScreen viewId =
    Cmd.getScreen . Just . Rect.upperLeft . Block.viewRect
        =<< Ui.getView viewId

-- * track

-- | Create a track and splice it below the current one.  The track will
-- be inserted to the right of the selected track.
spliceBelow :: Cmd.M m => m TrackId
spliceBelow = do
    -- I want to add a track to the right of the selected track.  Taking the
    -- maximum means I should splice after a merged pitch track, if there is
    -- one.
    (blockId, selTracknums, _, _) <- Selection.tracks
    let selTracknum = maximum (1 : selTracknums)
    block <- Ui.getBlock blockId
    let tracknum = trackAfter block selTracknum
    trackId <- focusedTrack tracknum
    whenM (Ui.hasExplicitSkeleton blockId) $
        -- If you create from track 0, it'll be (1, 1) here.
        when (tracknum /= selTracknum) $
            Ui.spliceSkeletonBelow blockId tracknum selTracknum
    pure trackId

spliceAbove :: Cmd.M m => m TrackId
spliceAbove = do
    -- This doesn't need to avoid a merged track like 'spliceBelow', because
    -- it inserts to the left.
    (blockId, tracknum, _, _) <- Selection.getInsert
    trackId <- focusedTrack tracknum
    whenM (Ui.hasExplicitSkeleton blockId) $
        Ui.spliceSkeletonAbove blockId tracknum (tracknum+1)
    pure trackId

-- | Get the ancestors (topmost parents) of the selected tracks and create
-- a parent track to them.  It will be inserted to the left of the leftmost
-- ancestor.
spliceAboveAncestors :: Cmd.M m => m TrackId
spliceAboveAncestors = do
    (blockId, tracknums, _, _) <- Selection.tracks
    tree <- TrackTree.trackTreeOf blockId
    let ancestors = Lists.unique $ mapMaybe (ancestor tree) tracknums
    insertAt <- Cmd.require "no selected tracks" $ Lists.minimum ancestors
    trackId <- focusedTrack insertAt
    whenM (Ui.hasExplicitSkeleton blockId) $
        Ui.addEdges blockId (map ((,) insertAt . (+1)) ancestors)
    pure trackId
    where
    ancestor tree tracknum = case List.find find (Trees.flatPaths tree) of
            Nothing -> Nothing
            Just (track, parents, _) ->
                Just $ Ui.trackTracknum $ last (track : parents)
        where find (track, _, _) = Ui.trackTracknum track == tracknum

insertBranch :: Cmd.M m => m ()
insertBranch = do
    (blockId, tracknum, _, _) <- Selection.getInsert
    insertBranchFrom blockId tracknum

-- | Insert tracks using the given one and its children as a template.  The
-- effect is to copy the branch below the selection.
insertBranchFrom :: Cmd.M m => BlockId -> TrackNum -> m ()
insertBranchFrom blockId source = do
    tree <- TrackTree.trackTreeOf blockId
    (track, parents) <- Cmd.require ("not found: "<>pretty (blockId, source)) $
        Trees.findWithParents ((==source) . Ui.trackTracknum) tree
    let right = maximum (Ui.trackTracknum <$> track) + 1
    merged <- Ui.trackMerged blockId source
    appendBelow merged right track
    whenM (Ui.hasExplicitSkeleton blockId) $
        whenJust (Lists.head parents) $ \(Tree.Node parent _) ->
            Ui.addEdges blockId [(Ui.trackTracknum parent, right)]
    where
    -- Starting at tracknum, insert track and its children.
    appendBelow merged tracknum trackNode = do
        forM_ tracks $ \(n, title) -> track blockId n title mempty
        whenM (Ui.hasExplicitSkeleton blockId) $
            Ui.addEdges blockId skel
        -- Technically it's not necessarily merged with its neighbor, but
        -- that's how the usual cmds work, so I'll assume it's true.
        when merged $ Ui.mergeTrack blockId tracknum (tracknum+1)
        where (tracks, skel) = makeTracks tracknum [trackNode]

makeTracks :: TrackNum -> TrackTree.TrackTree
    -> ([(TrackNum, Text)], [(TrackNum, TrackNum)])
makeTracks tracknum tree =
    (concatMap Tree.flatten tracks, Trees.edges (map (fmap fst) tracks))
    where tracks = assignTracknums tracknum tree

-- | Assign ascending tracknums to the given tree in depth-first order.  Return
-- (tracknum, title) pairs.
assignTracknums :: TrackNum -> TrackTree.TrackTree
    -> [Tree.Tree (TrackNum, Text)]
assignTracknums tracknum tree =
    Monad.State.evalState (mapM assign tree) tracknum
    where
    assign (Tree.Node track children) = do
        tracknum <- next
        children <- mapM assign children
        pure $ Tree.Node (tracknum, Ui.trackTitle track) children
        where next = Monad.State.get <* Monad.State.modify (+1)

-- | Insert a track after the selection, or just append one if there isn't one.
-- This is useful for empty blocks which of course have no selection.
insertTrackRight :: Cmd.M m => m TrackId
insertTrackRight = Selection.lookupAnyInsert >>= \case
    Nothing -> appendTrack
    Just (_, (blockId, tracknum, _)) -> do
        block <- Ui.getBlock blockId
        focusedTrack (trackAfter block tracknum)

appendTrack :: Cmd.M m => m TrackId
appendTrack = focusedTrack lastTracknum

focusedTrack :: Cmd.M m => TrackNum -> m TrackId
focusedTrack tracknum = do
    viewId <- Cmd.getFocusedView
    trackFocus True viewId tracknum

-- | Add a new track.  Give keyboard focus to the title.  If there's a point
-- selection, move it to the new track too.
trackFocus :: Ui.M m => Bool -> ViewId -> TrackNum -> m TrackId
trackFocus focus viewId tracknum = do
    blockId <- Ui.blockIdOf viewId
    trackId <- track blockId tracknum "" Events.empty
    tracknum <- clipTracknum blockId tracknum
    when focus $ do
        Ui.damage $ mempty
            { Update._titleFocus = Just (viewId, Just tracknum) }
        whenJustM (Selection.lookupView viewId) $ \sel ->
            if not (Sel.isPoint sel) then pure ()
                else Selection.setView viewId $ Just $
                    Sel.modifyTracks (const tracknum) sel
    pure trackId

-- | Like 'trackEvents', but copy the ruler from the track to the left.
track :: Ui.M m => BlockId -> TrackNum -> Text -> Events.Events
    -> m TrackId
track blockId tracknum title events = do
    -- Clip to valid range so callers can use an out of range tracknum.
    tracknum <- clipTracknum blockId tracknum
    rulerId <- findRuler (tracknum-1)
    trackEvents blockId rulerId tracknum Config.trackWidth
        (Track.track title events)
    where
    findRuler tracknum
        | tracknum < 0 = pure Ui.noRuler
        | otherwise = maybe (findRuler (tracknum-1)) pure
            =<< Ui.rulerTrackAt blockId tracknum

-- | Create multiple tracks just to the right of the given track and its
-- children, where each is the child of the one before it.  If the second is a
-- pitch track, it will be created merged in.
noteTrack :: Ui.M m => BlockId -> TrackNum -> [(Text, Events.Events)]
    -> m [TrackId]
noteTrack blockId tracknum tracks = do
    start <- afterChildren blockId tracknum
    let tracknums = take (length tracks) [start..]
    trackIds <- zipWithM (\n (title, events) -> track blockId n title events)
        tracknums tracks
    whenM (Ui.hasExplicitSkeleton blockId) $
        Ui.addEdges blockId (zip tracknums (drop 1 tracknums))
    case tracks of
        _ : (title, _) : _ | ParseTitle.isPitchTrack title ->
            Ui.mergeTrack blockId start (start+1)
        _ -> pure ()
    pure trackIds

emptyTrack :: Ui.M m => BlockId -> TrackNum -> m TrackId
emptyTrack blockId tracknum = track blockId tracknum "" Events.empty

-- | Lowest level track creator.  The new TrackId will be in the same namespace
-- as the given BlockId.
trackEvents :: Ui.M m =>
    BlockId -> RulerId -> TrackNum -> Types.Width -> Track.Track -> m TrackId
trackEvents blockId rulerId tracknum width track = do
    trackId <- GenId.trackId blockId
    tid <- Ui.createTrack trackId track
    Ui.insertTrack blockId tracknum
        (Block.track (Block.TId tid rulerId) width)
    pure tid

destroySelectedTracks :: Cmd.M m => m ()
destroySelectedTracks = do
    (blockId, tracknums, _, _) <- Selection.tracks
    -- Deleting each track will decrease the tracknum of the ones after it.
    mapM_ (destroyTrack blockId) (zipWith (-) tracknums [0..])

-- | Remove a track from a block.  If that was the only block it appeared in,
-- delete the underlying track.  Rulers are never deleted automatically.
destroyTrack :: Ui.M m => BlockId -> TrackNum -> m ()
destroyTrack blockId tracknum = do
    tracklike <- Ui.require ("invalid tracknum: " <> showt tracknum)
        =<< Ui.trackAt blockId tracknum
    Ui.removeTrack blockId tracknum
    whenJust (Block.trackIdOf tracklike) $ \trackId ->
        whenM (orphanTrack trackId) $
            Ui.destroyTrack trackId

-- ** util

-- | Clip the tracknum to within the valid range.
clipTracknum :: Ui.M m => BlockId -> TrackNum -> m TrackNum
clipTracknum blockId tracknum = do
    tracks <- Ui.trackCount blockId
    pure $ max 0 (min tracks tracknum)

-- | Get the track to the right of the given tracknum.  This isn't just (+1)
-- because it skips collapsed tracks.
trackAfter :: Block.Block -> TrackNum -> TrackNum
trackAfter block tracknum
    -- It must already be the rightmost tracknum.
    | tracknum == nextTracknum = length (Block.blockTracks block)
    | otherwise = nextTracknum
    where nextTracknum = Ui.skipUnselectableTracks block tracknum 1

-- | The TrackNum just to the right of the given tracknum and its children, so
-- tracks inserted there go next to it without becoming its children.  If it's
-- not an event track, this is just the next tracknum.
afterChildren :: Ui.M m => BlockId -> TrackNum -> m TrackNum
afterChildren blockId tracknum = do
    tree <- TrackTree.trackTreeOf blockId
    clipTracknum blockId $ (+1) $
        maybe tracknum (maximum . fmap Ui.trackTracknum) $
        Trees.find ((==tracknum) . Ui.trackTracknum) tree

-- | Append track to the end.  Any unreasonably large number would do.
lastTracknum :: TrackNum
lastTracknum = 99999

-- * ruler

-- | Create a ruler with the given name.
ruler :: Ui.M m => Text -> Ruler.Ruler -> m RulerId
ruler name ruler = do
    ident <- Ui.readId name
    Ui.createRuler ident ruler

-- | Set a block to a new ruler.
newRuler :: Ui.M m => BlockId -> Text -> Ruler.Ruler -> m RulerId
newRuler blockId name r = do
    rulerId <- ruler name r
    setBlockRuler rulerId blockId
    pure rulerId

setBlockRuler :: Ui.M m => RulerId -> BlockId -> m ()
setBlockRuler rulerId blockId =
    Transform.tracks blockId (Block.setRulerId rulerId)

-- * general util

-- | Find a place to fit a window with the given width.  If screen is given,
-- find the gap on this screen.  Otherwise, assume default screen at (0, 0).
--
-- This is like a tiny window manager that only does horizontal tiling.
-- TODO should take (x1, x2) ranges since y is ignored.
findRect :: Maybe Rect.Rect -> Int -> [Rect.Rect] -> (Int, Int)
findRect mbScreen width rects =
    maybe (0, 0) Rect.upperLeft $ Lists.minimumOn delta holes
    where
    -- First pick holes that fit, by increasing size, then pick the ones
    -- that don't fit, by decreasing size.
    delta rect = (if diff == 0 then -1 else negate (signum diff), abs diff)
        where diff = rect.w - width
    holes = case mbScreen of
        Nothing -> [Rect.xywh right 0 1 1]
            where right = maximum $ 0 : map Rect.r rects
        Just screen -> findHoles rects screen

findHoles :: [Rect.Rect] -> Rect.Rect -> [Rect.Rect]
findHoles rects screen = case Ranges.extract ranges of
    Just rs@(_:_) -> [Rect.xywh x1 screen.y (x2-x1) screen.h | (x1, x2) <- rs]
    -- Found no spot, settle for upper left corner.
    _ -> [screen]
    where
    ranges = Ranges.invert (extent screen) $ Ranges.ranges $
        map (extent . Rect.intersection screen) $
        -- TODO should use same thing as Cmd.screenOf
        filter (Rect.overlaps screen) rects
    extent r = (r.x, Rect.r r)
