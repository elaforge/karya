-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Toplevel_test where
import qualified Data.List as List
import qualified Data.Maybe as Maybe
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Texts as Texts
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.JScore.Toplevel as Toplevel

import qualified Ui.Event as Event

import           Global
import           Types
import           Util.Test.Global


test_generate :: Test
test_generate = do
    let header = "%irama = lancar\n%laras = slendro-manyura\n"
    let f = generate [Toplevel.Balungan] . (header <>)
    let panerus = "%instrument = gender-panerus\n"
        barung = "%instrument = gender-barung\n"
    rightEqual (f $ barung <> mkBlock ("3231", "dualolo", [(5, 1)]))
        [ (">balungan", mkEvents 1 "3231")
        , (">gb", [(0, 4, "gb-l-dll-kp-1")])
        ]
    rightEqual (f $ barung <> mkBlocks
        [("3231", "dualolo", [(5, 1)]), ("5321", "dualolo", [])])
        [ (">balungan", mkEvents 1 "32315321")
        , (">gb", [(0, 4, "gb-l-dll-kp-1"), (4, 4, "gb-l-dll-kp-1")])
        ]
    -- Different instruments.
    rightEqual (f $ Text.unlines
        [ barung, mkBlock ("3231", "dualolo", [(5, 1)])
        , panerus, mkBlock ("3231", "", [(5, 1)])
        ])
        [ (">balungan", mkEvents 1 "3231")
        , (">gb", [(0, 4, "gb-l-dll-kp-1")])
        , (">gp", [(0, 4, "gp-l-seleh-1")])
        ]
    -- multiple buko parts, can be different lengths
    rightEqual (f $ Text.unlines
        [ "balungan [ >buko 1212 >ompak 3231 ]"
        , barung
        , "%section = ompak"
        , mkBlock ("....", "buko", [(5, 1)])
        , mkBlock ("3231", "dualolo", [(5, 1)])
        , panerus
        , mkBlock ("....", "buko", [(3, 2), (5, 1)])
        , mkBlock ("3231", "", [(5, 1)])
        ])
        [ (">balungan", mkEvents 5 "12123231")
        , (">gb", [(4, 4, "gb-l-buko"), (8, 4, "gb-l-dll-kp-1")])
        , (">gp", [(0, 8, "gp-l-buko"), (8, 4, "gp-l-seleh-1")])
        ]

test_generate_balungan :: Test
test_generate_balungan = do
    let header =
            "%irama = lancar\n%laras = slendro-manyura\n\
            \%instrument = gender-barung\n"
    let f = generate [minBound ..] . (header <>)
    pprint (f $ mkBlocks [("3231^", "", [(5, 1)])])

test_peking :: Test
test_peking = do
    -- 'test_pekingPattern' has the patterns for each irama.
    let f = fmap (concatMap snd . filter ((== ">peking") . fst))
            . generate [Toplevel.Peking] . (header <>) . Text.unlines
        header =
            "%irama = tanggung\n\
            \%laras = slendro-manyura\n\
            \%instrument = gender-barung\n"
        -- pitches = fmap $ Text.concat . map (\(_, _, p) -> Text.drop 1 p)
        eStartPitch = fmap $ map (\(s, _, p) -> (s, read @Int (untxt p)))
        ePitch = fmap (map snd) . eStartPitch
    let block gatra name = mkBlock (gatra, name, [(5, 1), (5, 1)])
    -- Don't play buko.
    rightEqual (eStartPitch $ f
        [ "balungan [ >buko 5321 >ompak 6532 ]"
        , "%section = ompak"
        , block "6532" ""
        ])
        $ zip (Lists.range_ 4.5 0.5) [56, 56, 55, 55, 53, 53, 52, 52]
    rightEqual (eStartPitch $ f
        [ block "...." "buko"
        , block "6532" ""
        ])
        $ zip (Lists.range_ 4.5 0.5) [56, 56, 55, 55, 53, 53, 52, 52]
    -- A rest is the previous pitch, so .3.2 is 2332.  Each A repeats the
    -- previous B, so it's replaced with a neighbor.
    rightEqual (ePitch $ f [block "6532" "", block ".3.2" ""])
        [ 56, 56, 55, 55, 53, 53, 52, 52
        , 55, 55, 53, 53, 51, 51, 52, 52
        ]
    -- .3.2 is lost
    rightEqual (eStartPitch $ f [block ".3.2" "", block "6532" ""])
        $ zip (Lists.range_ 4.5 0.5) [56, 56, 55, 55, 53, 53, 52, 52]

test_pekingPattern :: Test
test_pekingPattern = do
    let f irama = map (T.pcChar . T.pitchPc)
            . Toplevel.pekingPattern T.SlendroManyura irama
            . map (T.Pitch 0 . fromMaybe (error "bad pitch") . T.charPc)
    equal (f T.Lancar "6532") "6532"
    equal (f T.Tanggung "6532") "66553322"
    equal (skip $ f T.Dadi "6532") "65653232"
    -- 'a' and 'c' are the neighbors on the other side of B and D.
    equal (skip $ f T.Wiled "6532") "65353212"
    equal (skip $ f T.Wiled "1235") "12323565"
    -- nibani wiled, use neighbors but avoid repeating pitches
    equal (skip $ f T.Wiled "22332211") "1232532312326121"

    -- TODO actual score, why doesn't it match?
    equal (skip $ f T.Wiled "33223311")
        -- "6353321223533161"
        "5323123253232161"
    -- Octaves are ignored, so 6 is above 3 and below 1.  Each A after the
    -- first repeats the previous B, so it's replaced with a neighbor.
    equal (skip $ f T.Wiled "6332233113322116")
        "63231232532321615323123261215616"

    equal (skip $ f T.Rangkep "6532") "6565353532321212"
    -- Use neighbors for repeated notes.
    equal (f T.Tanggung "1111") "22112211"
    equal (skip $ f T.Wiled "2232") "12323212"

skip :: [a] -> [a]
skip (x:_:xs) = x : skip xs
skip xs =  xs

mkEvents :: TrackTime -> [Char] -> [(TrackTime, TrackTime, Text)]
mkEvents start es =
    [(s, d, "3" <> Text.singleton e) | (s, d, e) <- zip3 starts durs es]
    where
    starts = Lists.range_ start 1
    durs = replicate (length es - 1) 1 ++ [0]

mkBlock :: (Text, Text, [(Int, Int)]) -> Text
mkBlock (balungan, name, pitches) = Text.unwords $
    balungan : name : if null pitches then [] else concat
        [ ["[", ">"], List.intersperse "|" (map (mk . fst) pitches)
        , [">"], List.intersperse "|" (map (mk . snd) pitches)
        , ["]"]
        ]
    where mk = mconcat . replicate 4 . showt

mkBlocks :: [(Text, Text, [(Int, Int)])] -> Text
mkBlocks = Text.unlines . map mkBlock

-- Make sure there is a valid Meta.
scoreMeta :: T.Instrument -> Text
scoreMeta inst =
    "%irama = tanggung\n\
    \%laras = slendro-manyura\n\
    \%instrument = " <> T.instrumentEnum inst <> "\n"

type Track = (Text, [Event])
type Event = (TrackTime, TrackTime, Text)

-- | Convert the score, and return the toplevel block's tracks, which are
-- from 'Toplevel.generate'.  Each note track's pitches are shown in the text
-- of its notes.
generate :: [Toplevel.Instrument] -> Text -> Either Text [Track]
generate insts = fmap (extract . fst) . convertSource insts
    where
    extract top = map eTrack (JScore.blockTracks top)
    eTrack (note, pitches) =
        ( Convert.trackTitle note
        , zipWith addPitch pitchTexts (map eEvent (Convert.trackEvents note))
        )
        where
        pitchTexts =
            map (Just . Event.text) (concatMap Convert.trackEvents pitches)
            ++ repeat Nothing
    eEvent e = (Event.start e, Event.duration e, Event.text e)
    addPitch mbPitch (s, d, text) =
        (s, d, Texts.join2 " " (fromMaybe "" mbPitch) text)

convertSource :: [Toplevel.Instrument] -> Text
    -> Either Text (JScore.ConvertedBlock, [JScore.ConvertedBlock])
convertSource insts code =
    first (Text.intercalate "; ") $
    JScore.convertScore Nothing insts "fn" code
        =<< first (:[]) (Parse.parseScore code)
