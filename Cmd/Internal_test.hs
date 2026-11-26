-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Cmd.Internal_test where
import qualified Data.Map as Map
import qualified Data.Set as Set

import qualified Util.Log as Log
import qualified Util.Rect as Rect
import qualified App.Config as Config
import qualified Cmd.Cmd as Cmd
import qualified Cmd.CmdTest as CmdTest
import qualified Cmd.Internal as Internal
import qualified Cmd.Msg as Msg
import qualified Ui.Block as Block
import qualified Ui.Sel as Sel
import qualified Ui.Ui as Ui
import qualified Ui.UiMsg as UiMsg
import qualified Ui.UiTest as UiTest

import           Global
import           Util.Test


test_focus_selection_hooks :: Test
test_focus_selection_hooks = do
    let ([v1, v2], ustate) = UiTest.run Ui.empty $
            UiTest.mkviews [("b1", [(">", [])]), ("b2", [(">", [])])]
        -- Log which views the hooks were called on.
        hook sels = Log.notice $ showt (map fst sels)
        cstate = CmdTest.defaultCmdState
            { Cmd.stateFocusedView = Just v1
            , Cmd.stateHooks = mempty { Cmd.hooksSelection = [hook] }
            }
        logs = map Log.msgText . CmdTest.resultLogs
        -- Like the responder: run the cmd, then syncComputed against the
        -- state from before the cmd.
        withSync cmd = logs $ CmdTest.run ustate cstate $ do
            cmd
            Internal.syncComputed ustate cstate mempty
    -- Focus from a cmd.
    equal (withSync (Cmd.focus v2)) [showt [v2]]
    -- No focus change, no hook.
    equal (withSync (pure ())) []
    -- Focus from the UI.  This is unsynced, so syncComputed can't see it.
    let focusMsg = Msg.Ui $ UiMsg.UiMsg
            (CmdTest.emptyContext { UiMsg.ctxFocus = Just v2 })
            (UiMsg.MsgEvent mempty (UiMsg.AuxMsg UiMsg.Focus))
    equal (logs (CmdTest.run ustate cstate (Internal.handleUnsynced focusMsg)))
        [showt [v2]]

test_syncViews :: Test
test_syncViews = do
    let screen = Rect.xywh 0 0 1000 500
        cstate = CmdTest.defaultCmdState { Cmd.stateScreens = [screen] }
        ([v1, v2], ustate) = UiTest.run Ui.empty $
            UiTest.mkviews [("b1", [(">", [])]), ("b2", [(">", [])])]
        step (ustate, cstate) cmd = case CmdTest.resultFailed r of
            Just err -> error $ untxt err
            Nothing -> (CmdTest.resultUiState r, CmdTest.resultCmdState r)
            where
            r = CmdTest.run ustate cstate $ do
                damaged <- cmd
                Internal.syncViews damaged
        rects (ustate, _) = map (Block.viewRect . snd) $
            Map.toList (Ui.stateViews ustate)
        xs = map Rect.x . rects
        tiled = step (ustate, cstate) (pure (Set.fromList [v1, v2]))
    -- Views fill the screen height and are laid out left to right.
    let [r1, r2] = rects tiled
    equal (map (\r -> (Rect.y r, Rect.h r)) [r1, r2]) [(0, 500), (0, 500)]
    equal (xs tiled) [0, Rect.r r1]

    -- A selection change damages the view but doesn't move anything.
    let selected = step tiled $ do
            Ui.setSelection v1 Config.insertSelnum
                (Just (Sel.point 1 0 Sel.Positive))
            pure (Set.singleton v1)
    equal (rects selected) (rects tiled)

    -- Moving a view, as if the user dragged it, retiles back into place.
    let moved = step tiled $ do
            Ui.setViewRect v2 (Rect.place 700 0 r2)
            pure (Set.singleton v2)
    equal (rects moved) (rects tiled)

    -- Closing a view retiles the rest.  Destroyed views are damaged, and
    -- shouldn't cause an error.
    let closed = step tiled $ do
            Ui.destroyView v1
            pure (Set.singleton v1)
    equal (xs closed) [0]
    equal (Map.keys (Cmd.stateTiled (snd closed))) [v2]

test_horizontalTileRects :: Test
test_horizontalTileRects = do
    let f screen rs = map extract $
            Internal.horizontalTileRects (mkrect screen) (map mkrect rs)
        mkrect (x, y, w, h) = Rect.xywh x y w h
        extract r = (Rect.x r, Rect.y r, Rect.w r, Rect.h r)
    equal (f (8, 8, 8, 8) []) []
    equal (f (8, 8, 8, 8) [(1, 1, 2, 1)]) [(8, 8, 2, 1)]
    equal (f (8, 8, 8, 8) [(1, 1, 16, 16)]) [(8, 8, 16, 16)]

    -- No overlap, different widths.
    equal (f (8, 8, 8, 8) [(1, 1, 2, 1), (0, 0, 1, 1)])
        [(8, 8, 2, 1), (10, 8, 1, 1)]
    -- Overlapping.
    equal (f (0, 0, 8, 8) [(0, 0, 6, 1), (1, 0, 6, 1)])
        [(0, 0, 6, 1), (2, 0, 6, 1)]
