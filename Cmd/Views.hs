-- Copyright 2016 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
-- | Lower level 'Block.View' utilities.  Specifically, this has support for
-- "Cmd.ViewConfig" and "Cmd.Create", so they don't have to import each other.
module Cmd.Views (
    -- * open / close
    close
    , Direction(..)
    , direction
    -- * zoom
    , zoomToRuler
    , zoomFactor
    , setZoom
    , setTimeOffset
    , modifyZoom
    -- * size
    , width
    , contentsRect
    , setTrackRect
    -- * util
    , blockEnd
) where
import qualified Data.Map as Map

import qualified Util.Lists as Lists
import qualified Util.Num as Num
import qualified Util.Rect as Rect

import qualified Cmd.Cmd as Cmd
import qualified Ui.Block as Block
import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Ui as Ui
import qualified Ui.Zoom as Zoom

import           Global
import           Types


-- * open / close

close :: Cmd.M m => ViewId -> m ()
close viewId = do
    mbFocus <- Cmd.lookupFocusedView
    -- Try to find a new place to focus.  Look to the east first, because
    -- tiling will make that window replace the removed one.
    whenJust mbFocus $ \focus -> when (viewId == focus) $ do
        mbNewFocus <- (<|>)
            <$> direction focus False East
            <*> direction focus False West
        whenJust mbNewFocus Cmd.focus
    Ui.destroyView viewId

-- | Direction on the screen.  Right and Left would clash with Either.
--
-- TODO now that I do automatic horizontal tiling, North and South are
-- obsolete.  I'll keep them for the moment, perhaps someday I'll try
-- vertical tiling.
data Direction = North | South | East | West deriving (Show)

-- | Find the next view in this direction, if any.  If wrap is true and there
-- is none, wrap around to the farthest one in the opposite direction.
direction :: Ui.M m => ViewId -> Bool -> Direction -> m (Maybe ViewId)
direction viewId wrap dir = do
    others <- Ui.gets $ map (second Block.viewRect)
        . Map.toList . Map.delete viewId . Ui.stateViews
    focused <- Block.viewRect <$> Ui.getView viewId
    let (coord, forward) = case dir of
            East -> (Rect.x, True)
            West -> (Rect.x, False)
            South -> (Rect.y, True)
            North -> (Rect.y, False)
        -- Sorted in the direction of travel.
        sorted = (if forward then id else reverse) $
            Lists.sortOn (coord . snd) others
        beyond r
            | forward = coord r > coord focused
            | otherwise = coord r < coord focused
        next = Lists.head $ filter (beyond . snd) sorted
        -- Wrapping goes to the first one in the direction of travel, which is
        -- the farthest in the opposite direction.
        wrapped = if wrap then Lists.head sorted else Nothing
    pure $ fst <$> (next <|> wrapped)

-- * zoom

-- | Set zoom on the given view to make the entire block visible.
zoomToRuler :: Cmd.M m => ViewId -> m ()
zoomToRuler viewId = do
    blockEnd <- blockEnd viewId
    factor <- zoomFactor viewId blockEnd
    setZoom viewId $ Zoom.Zoom { offset = 0, factor = factor }

-- | Figure out the zoom factor to display the given amount of TrackTime.
zoomFactor :: Ui.M m => ViewId -> TrackTime -> m Double
zoomFactor viewId dur
    | dur == 0 = pure 1
    | otherwise = do
        view <- Ui.getView viewId
        let pixels = Block.viewVisibleTime view
        pure $ fromIntegral pixels / ScoreTime.toDouble dur

setZoom :: Cmd.M m => ViewId -> Zoom.Zoom -> m ()
setZoom viewId = modifyZoom viewId . const

-- | Set time scroll, clipping so it doesn't scroll past 'Block.blockEnd'.
setTimeOffset :: Cmd.M m => ViewId -> TrackTime -> m ()
setTimeOffset viewId offset = do
    view <- Ui.getView viewId
    let visible = Block.visibleTime view
    end <- Ui.blockEnd $ Block.viewBlock view
    modifyZoom viewId $ \zoom -> zoom
        { Zoom.offset = Num.clamp 0 (end - visible) offset }

modifyZoom :: Cmd.M m => ViewId -> (Zoom.Zoom -> Zoom.Zoom) -> m ()
modifyZoom viewId modify = do
    Ui.modifyZoom viewId modify
    -- it's a no-op and Internal adds many deps
    -- Internal.syncZoomStatus viewId

-- * size

width :: Int -> Block.Block -> Int
width padding block = padding + tracks
    where
    tracks = Num.sum $ map Block.displayTrackWidth $ Block.blockTracks block

-- | Get the View's Rect, resized to fit its contents at its current zoom.  Its
-- position is unchanged.
contentsRect :: Ui.M m => Block.View -> m Rect.Rect
contentsRect view = do
    blockEnd <- Ui.blockEnd (Block.viewBlock view)
    block <- Ui.getBlock (Block.viewBlock view)
    let (x, y) = Rect.upperLeft (Block.trackRect view)
        w = Num.sum $ map Block.displayTrackWidth (Block.blockTracks block)
        h = Zoom.toPixels (Block.viewZoom view) blockEnd
    pure $ Block.adjustTrackRect view $ Rect.xywh x y (max w 40) (max h 40)

setTrackRect :: Ui.M m => ViewId -> Rect.Rect -> m ()
setTrackRect viewId rect = do
    view <- Ui.getView viewId
    Ui.setViewRect viewId $ Block.adjustTrackRect view rect

-- * util

blockEnd :: Ui.M m => ViewId -> m TrackTime
blockEnd = Ui.blockEnd . Block.viewBlock <=< Ui.getView
