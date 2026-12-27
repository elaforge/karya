-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.C.Java.Java_test where
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Derive.Derive as Derive
import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.JScore.Db as Db
import qualified Derive.JScore.JScore as JScore
import qualified Derive.Score as Score
import qualified Derive.ShowVal as ShowVal
import qualified Derive.Stream as Stream

import qualified Ui.Ui as Ui
import qualified Ui.UiTest as UiTest

import           Global
import           Util.Test.Global


test_cengkok :: Test
test_cengkok = do
    let run irama call = first (take 2) $ DeriveTest.extract extract $
            DeriveTest.deriveBlockSetup (DeriveTest.withPatches ["gb"])
                state blockId
            where
            ((blockId, _), state) = UiTest.run Ui.empty $ do
                load
                UiTest.mkblockTitle
                    "import java | scale=pelog-lima"
                    [ ("cengkok-irama", [(0, 0, showt (irama :: Int))])
                    , (">gb", [(0, 4, call)])
                    ]
        extract e = (Score.eventStart e, DeriveTest.ePitch e)
    -- Irama 1 is tanggung.
    equal (run 1 "cengkok 1") ([(0.5, "31"), (0.5, "35")], [])
    equal (run 1 "cengkok 2") ([(0.5, "32"), (0.5, "35")], [])
    equal (run 2 "cengkok 2") ([(0.25, "32"), (0.25, "35")], [])
    equal (run 2 "cengkok 3")
        ([], ["no cengkok: instrument=gender-barung irama=dadi seleh=3"])

    -- Loading again replaces the blocks.
    equal (Map.size $ Ui.stateBlocks $ snd $ UiTest.run Ui.empty $
            load >> load)
        4

-- I considered inferring it from a pitch track, but went for integrate instead.
-- test_cengkok_balungan :: Test
-- test_cengkok_balungan = do
--     let run irama balungan call = DeriveTest.extract extract $
--             DeriveTest.deriveBlockSetup
--                 (DeriveTest.withPatches ["balungan", "gb"])
--                 state blockId
--             where
--             ((blockId, _), state) = UiTest.run Ui.empty $ do
--                 load
--                 UiTest.mkblockTitle "import java | scale=pelog-lima" $
--                     UiTest.instNoteTrack1 "balungan" balungan ++
--                     [ ("cengkok-irama", [(0, 0, showt (irama :: Int))])
--                     , (">gb", [(0, 4, call)])
--                     ]
--         extract e = (Score.eventStart e, DeriveTest.ePitch e)
--     pprint (run 1 ["45", "43", "42", "41"] "cengkok")

test_cengkok_gatra :: Test
test_cengkok_gatra = do
    let run call = first (take 2) $ DeriveTest.extract extract $
            DeriveTest.deriveBlockSetup (DeriveTest.withPatches ["gb"])
                state blockId
            where
            ((blockId, _), state) = UiTest.run Ui.empty $ do
                load
                UiTest.mkblockTitle "import java | scale=pelog-lima"
                    [ ("cengkok-irama", [(0, 0, "1")])
                    , (">gb", [(0, 4, call)])
                    ]
        extract e = (Score.eventStart e, DeriveTest.ePitch e)
    equal (run "cengkok 3231") ([(0.5, "31"), (0.5, "35")], [])
    equal (run "cengkok 3532") ([(0.5, "32"), (0.5, "35")], [])
    equal (run "cengkok '3532'") ([(0.5, "32"), (0.5, "35")], [])
    equal (run "cengkok '3.3.'")
        ( []
        , ["no cengkok: gatra=3.3. instrument=gender-barung irama=tanggung\
            \ seleh=3"]
        )
    equal (run "cengkok 5321")
        ( []
        , ["no cengkok: gatra=5321 instrument=gender-barung irama=tanggung\
            \ seleh=1"]
        )

test_cengkok_integrate :: Test
test_cengkok_integrate = do
    let result = DeriveTest.deriveBlockSetup (DeriveTest.withPatches ["gb"])
            state blockId
        ((blockId, _), state) = UiTest.run Ui.empty $ do
                load
                UiTest.mkblockTitle "import java | scale=pelog-lima"
                    [ ("cengkok-irama", [(0, 0, "1")])
                    , (">gb | <", [(0, 4, "cengkok 3231")])
                    ]
        extract (Derive.CollectedEvent _ inst e) =
            ( inst, Derive.eventStart e, Derive.eventDuration e
            , ShowVal.showVal (Derive.eventExpr e)
            )
    -- It integrates to the block call, and not the block's notes.
    equal (map (\i -> (map extract (Derive.integratedParsed i),
            length (Stream.eventsOf (Derive.integratedEvents i))))
            (Derive.rIntegrated result))
        [([(Just "gb", 0, 4, "untitled/db-4-gender-barung-tanggung")], 0)]

test_make_cengkok :: Test
test_make_cengkok = do
    let run notes = DeriveTest.deriveTracksSetup
            (DeriveTest.withPatches ["balungan"])
            "import java | scale=pelog-lima" $
            UiTest.instNoteTrack "balungan | < | make-cengkok gb" notes
        extract e =
            ( Score.eventStart e, Score.eventDuration e
            , Score.eventIntegrate e
            )
        integrated = map (map extract . fst . Stream.partition
                . Derive.integratedEvents)
            . Derive.rIntegrated
    let add4 notes = [(s, d, "4" <> Text.singleton p) | (s, d, p) <- notes]
    let notes = add4 [(s, 1, p) | (s, p) <- zip (Lists.range_ 0 1) "132313532"]
    equal (integrated (run notes))
        [[(0, 4, "cengkok 3231"), (4, 4, "cengkok 3532")]]
    equal (integrated (run $ add4 [(1, 1, '3'), (2, 3, '3')]))
        [[(0, 4, "cengkok '33..'")]]
    equal (integrated (run $ add4 [(2, 2, '3'), (4, 2, '2')]))
        [[(0, 4, "cengkok '.3.2'")]]
    -- Notes not on a step are ignored.
    equal (integrated $ run $
            add4 [(1, 0.5, '3'), (1.5, 2.5, '5'), (4, 1, '2')])
        [[(0, 4, "cengkok '3..2'")]]

load :: Ui.M m => m ()
load = void $ JScore.integrateCengkok "db.jscore" entries
    where
    entries = either (error . untxt) id $ Db.parse "db.jscore" jscore

jscore :: Text
jscore = mconcat
    [ "%laras = pelog-lima\n\
      \%instrument = gender-barung\n\
      \%irama = tanggung\n"
    , mkBlock ("3231", "", [(5, 1), (5, 1)])
    , mkBlock ("3532", "", [(5, 2), (5, 2)])
    , "%irama = dadi\n"
    , mkBlock ("3231", "", replicate 4 (5, 1))
    , mkBlock ("3532", "", replicate 4 (5, 2))
    ]

mkBlock :: (Text, Text, [(Int, Int)]) -> Text
mkBlock (balungan, name, pitches) = Text.unwords $
    balungan : name : if null pitches then [] else concat
        [ ["[", ">"], List.intersperse "|" (map (mk . fst) pitches)
        , [">"], List.intersperse "|" (map (mk . snd) pitches)
        , ["]\n"]
        ]
    where mk = mconcat . replicate 4 . showt
