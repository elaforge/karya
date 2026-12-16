-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.C.Java.Java_test where
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.JScore.Db as Db
import qualified Derive.JScore.JScore as JScore
import qualified Derive.Score as Score

import qualified Ui.Ui as Ui
import qualified Ui.UiTest as UiTest

import           Global
import           Util.Test.Global


test_cengkok :: Test
test_cengkok = do
    let run irama call = first (take 2) $ DeriveTest.extract extract $
            DeriveTest.deriveBlockSetup (DeriveTest.withPatches ["gb"])
                state top
            where
            (top, state) = UiTest.run Ui.empty $ do
                load
                head <$> UiTest.mkblocks
                    [ ( "top=ruler -- import java | scale=pelog-lima"
                      , [ ("cengkok-irama", [(0, 0, showt (irama :: Int))])
                        , (">gb", [(0, 4, call)])
                        ]
                      )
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
