-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.JScore.Db_test where
import qualified Data.Map as Map

import qualified Derive.JScore.Db as Db

import           Global
import           Util.Test.Global


test_find :: Test
test_find = do
    let f wanted = Db.find (Map.fromList wanted)
            [(Map.fromList tags, name) | (name, tags) <- blocks]
        blocks :: [(Text, [(Text, Text)])]
        blocks =
            [ ("a", [inst, ("seleh", "1"), ("gatra", "3231")])
            , ("b", [inst, ("seleh", "1"), ("gatra", "5321"), ("chord", "c")])
            , ("c", [inst, ("seleh", "2"), ("gatra", "3532")])
            , ("d", [inst, ("seleh", "2"), ("name", "kuning ayu")])
            , ("e", [("instrument", "gender-panerus"), ("seleh", "1")])
            ]
        inst = ("instrument", "gender-barung")
    -- Instrument is required.
    equal (f [("instrument", "gambang")]) []
    equal (f [("instrument", "gender-panerus"), ("seleh", "1")]) ["e"]
    -- Name is required.
    equal (f [inst, ("name", "kuning")]) ["d"]
    equal (f [inst, ("name", "kuning"), ("seleh", "2")]) ["d"]
    equal (f [inst, ("name", "kuning"), ("seleh", "1")]) []
    equal (f [inst, ("name", "lompong")]) []
    -- Prefer gatra, fall back on seleh, which is required.
    equal (f [inst, ("seleh", "1"), ("gatra", "5321")]) ["b"]
    equal (f [inst, ("seleh", "1"), ("gatra", "6121")]) ["a", "b"]
    equal (f [inst, ("seleh", "6"), ("gatra", "6216")]) []
    -- Other tags narrow if they can.
    equal (f [inst, ("seleh", "1"), ("chord", "c")]) ["b"]
    equal (f [inst, ("seleh", "2"), ("chord", "c")]) ["c", "d"]
