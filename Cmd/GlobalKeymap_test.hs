-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Cmd.GlobalKeymap_test where
import qualified Cmd.GlobalKeymap as GlobalKeymap
import qualified Cmd.NoteTrackKeymap as NoteTrackKeymap

import           Util.Test


test_collisions :: Test
test_collisions = do
    equal GlobalKeymap.allKeymapErrors []
    equal NoteTrackKeymap.errors []
