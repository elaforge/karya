-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Toplevel_test where
import qualified Data.List as List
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
    let header = "%irama = lancar\n%laras = slendro-manyura\n\
            \%section = ompak\n"
    let f = generate [Toplevel.Balungan] . (header <>)
    let panerus = "%instrument = gender-panerus\n"
        barung = "%instrument = gender-barung\n"
    rightEqual (f $ ompak "3231" <> barung
            <> mkBlock ("3231", "dualolo", [(5, 1)]))
        [ (">balungan", mkEvents 1 "3231")
        , (">gb", [(0, 4, "gb-l-dll-kp-1")])
        ]
    rightEqual (f $ ompak "3231 '5321" <> barung <> mkBlocks
        [("3231", "dualolo", [(5, 1)]), ("5321", "dualolo", [])])
        [ (">balungan", mkEvents 1 "32315321")
        , (">gb", [(0, 4, "gb-l-dll-kp-1"), (4, 4, "gb-l-dll-kp-1")])
        ]
    -- Different instruments.
    rightEqual (f $ Text.unlines
        [ ompak "3231"
        , barung, mkBlock ("3231", "dualolo", [(5, 1)])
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

test_generate_playOrder :: Test
test_generate_playOrder = do
    let f = fmap (lookup ">balungan") . generate [Toplevel.Balungan]
            . Text.unlines
        lancar block = ["%irama = lancar", mkBlock block]
        tanggung block = ["%irama = tanggung", mkBlock block]
        score =
            [ "%laras = slendro-manyura"
            , "balungan [ >ompak 3231 2321 ]"
            , "%instrument = gender-panerus"
            , "%section = ompak"
            ] ++ lancar ("3231", "", [(5, 1)])
            ++ ["%instrument = gender-barung"]
            ++ lancar ("3231", "dualolo", [(5, 1)])
            ++ tanggung ("3231", "dualolo", [(5, 1), (5, 1)])
            ++ tanggung ("2321", "dualolo", [(5, 1), (5, 1)])
    -- The balungan follows the longest part: lancar continues in tanggung,
    -- which is then played from the beginning.
    rightEqual (f score) (Just (mkEvents 1 "3231232132312321"))
    -- Blocks with a transition are omitted.
    rightEqual
        (f $ score ++ tanggung ("5326", "dualolo ->ngelik", [(5, 1), (5, 1)]))
        (Just (mkEvents 1 "3231232132312321"))

test_generate_balungan :: Test
test_generate_balungan = do
    let header =
            "%irama = lancar\n%laras = slendro-manyura\n\
            \%section = ompak\n%instrument = gender-barung\n"
            <> ompak "3231^"
    let f = generate
            [ Toplevel.Balungan, Toplevel.Gong, Toplevel.Kenong
            , Toplevel.Peking Toplevel.Yogya
            ] . (header <>)
    pprint (f $ mkBlocks [("3231^", "", [(5, 1)])])

test_peking :: Test
test_peking = do
    -- 'test_pekingPattern' has the patterns for each irama.  Solo is the
    -- same notes as Yogya, each one step later, so the first step is empty
    -- and the last note is dropped.
    let f style = fmap (map (\(s, _, p) -> (s, Text.last p))
                . concatMap snd . filter ((== ">peking") . fst))
            . generate [Toplevel.Peking style] . (header <>) . Text.unlines
        yogya = f Toplevel.Yogya
        solo = f Toplevel.Solo
        header =
            "%irama = tanggung\n\
            \%laras = slendro-manyura\n\
            \%section = ompak\n\
            \%instrument = gender-barung\n"
        at start step = zip (Lists.range_ start step)
        block gatra name = mkBlock (gatra, name, [(5, 1), (5, 1)])
        dadiBlock gatra = mkBlock (gatra, "", replicate 4 (5, 1))
    -- Don't play buko.
    let withBuko =
            [ "balungan [ >buko 5321 >ompak 6532 ]"
            , "%section = ompak"
            , block "6532" ""
            ]
    rightEqual (yogya withBuko) (at 4.5 0.5 "66553322")
    rightEqual (solo withBuko) (at 5 0.5 "6655332")
    let bukoBlock = [ompak "6532", block "...." "buko", block "6532" ""]
    rightEqual (yogya bukoBlock) (at 4.5 0.5 "66553322")
    rightEqual (solo bukoBlock) (at 5 0.5 "6655332")
    -- A rest is the previous pitch, so .3.2 is 2332.  Each A repeats the
    -- previous B, so it's replaced with a neighbor.
    let rest = [ompak "6532 .3.2", block "6532" "", block ".3.2" ""]
    rightEqual (yogya rest) (at 0.5 0.5 "6655332255331122")
    rightEqual (solo rest) (at 1 0.5 "665533225533112")
    -- .3.2 is lost
    let lost = [ompak ".3.2 '6532", block ".3.2" "", block "6532" ""]
    rightEqual (yogya lost) (at 4.5 0.5 "66553322")
    rightEqual (solo lost) (at 5 0.5 "6655332")

    -- In Solo, on an irama change, the last note of the gatra before goes
    -- at the new speed.  The irama changes with the section, otherwise the
    -- new irama would continue the section.
    let balungan = "balungan [ >a 2321 '5321 >b 3231 ]"
    let toDadi =
            [ balungan
            , "%section = a", block "2321" "", block "5321" ""
            , "%section = b", "%irama = dadi", dadiBlock "3231"
            ]
    rightEqual (yogya toDadi) $
        at 0.5 0.5 "2233221155332211" ++ at 8.25 0.25 "3322332233113311"
    rightEqual (solo toDadi) $
        at 1 0.5 "223322115533221" ++ at 8.25 0.25 "1332233223311331"
    let toTanggung =
            [ balungan
            , "%section = a", "%irama = dadi", dadiBlock "2321"
            , dadiBlock "5321"
            , "%section = b", "%irama = tanggung", block "3231" ""
            ]
    rightEqual (yogya toTanggung) $
        at 0.25 0.25 "22332233221122115533553322112211"
        ++ at 8.5 0.5 "33223311"
    rightEqual (solo toTanggung) $
        at 0.5 0.25 "2233223322112211553355332211221"
        ++ at 8.5 0.5 "13322331"

test_instrumentTrack :: Test
test_instrumentTrack = do
    let f inst = fmap concat . blockTracks . (scoreMeta inst "1235" <>)
            . Text.unlines
    -- Gatras are 2 bars in tanggung.
    rightEqual (f T.GenderBarung ["1235 [ > 1 2/ 3 5 | .... ]"])
        [(">gb", [(0.5, 0.5, ""), (1, 0, ""), (1.5, 0.5, ""), (2, 2.5, "")])]
    rightEqual (f T.Gambang ["1235 [ > 112/23355 | .... ]"])
        [ (">gam | hand=l", map (, 0, "") (Lists.range 0.25 2 0.25))
        , (">gam | hand=r", map (uncurry (, 0,))
            [ (0.25, ""), (0.5, ""), (0.75, "/")
            , (1.25, "") , (1.5, ""), (1.75, ""), (2, "")
            ])
        ]

test_inferDurations :: Test
test_inferDurations = do
    let f inst = fmap extract . blockTracks . (scoreMeta inst "1235" <>)
            . Text.unlines
        extract = map eStartDur . concatMap snd . take 1 . concat
        eStartDur (s, d, _) = (s, d)
    -- If sustainNeighbors = True:
    -- In wiled, panerus notes are one step long, unless the next note is a
    -- neighbor.
    rightEqual (f T.GenderPanerus
        [ "%irama = wiled"
        , "1235 [ > 1..2.6.5 | .... | .... | .... ]"
        ])
        [(0.125, 3/8), (0.5, 1/16), (0.75, 2/8), (1, 2/16)]

test_sectionPasses :: Test
test_sectionPasses = do
    let f = Toplevel.sectionPasses 8 -- a section of 8 gatras
        group irama = map ((irama <>) . showt) :: [Int] -> [Text]
    equal (f [group "t" [1..8]]) [group "t" [1..8]]
    -- The irama changes after 3, so it continues at 4, and plays the new
    -- irama again from the beginning.
    equal (f [group "t" [1..3], group "d" [1..8]])
        [group "t" [1..3] ++ group "d" [4..8], group "d" [1..8]]
    -- The whole section in each irama.
    equal (f [group "t" [1..8], group "d" [1..8]])
        [group "t" [1..8], group "d" [1..8]]
    -- Several changes in one pass.
    equal (f [group "t" [1..3], group "d" [1..5], group "w" [1..8]])
        [ group "t" [1..3] ++ group "d" [4..5] ++ group "w" [6..8]
        , group "w" [1..8]
        ]
    -- The part stops early.
    equal (f [group "t" [1..3], group "d" [1..5]])
        [group "t" [1..3] ++ group "d" [4..5]]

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

-- | Make sure there is a valid Meta, and a balungan with the given gatras.
scoreMeta :: T.Instrument -> Text -> Text
scoreMeta inst balungan =
    "%irama = tanggung\n\
    \%laras = slendro-manyura\n"
    <> ompak balungan <>
    "%section = ompak\n\
    \%instrument = " <> T.instrumentEnum inst <> "\n"

-- | A balungan with an ompak section.
ompak :: Text -> Text
ompak gatras = "balungan [ >ompak " <> gatras <> " ]\n"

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
    addPitch mbPitch (s, d, text) =
        (s, d, Texts.join2 " " (fromMaybe "" mbPitch) text)

-- | Convert the score, and return the tracks of each of its blocks, which
-- are from 'Toplevel.instrumentTrack'.
blockTracks :: Text -> Either Text [[Track]]
blockTracks = fmap (map extract . snd) . convertSource []
    where
    extract = map (eTrack . fst) . JScore.blockTracks
    eTrack track =
        (Convert.trackTitle track, map eEvent (Convert.trackEvents track))

eEvent :: Event.Event -> Event
eEvent e = (Event.start e, Event.duration e, Event.text e)

convertSource :: [Toplevel.Instrument] -> Text
    -> Either Text (JScore.ConvertedBlock, [JScore.ConvertedBlock])
convertSource insts code =
    first (Text.intercalate "; ") $
    JScore.convertScore Nothing insts "fn" code
        =<< first (:[]) (Parse.parseScore code)
