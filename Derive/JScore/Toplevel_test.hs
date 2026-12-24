-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Toplevel_test where
import qualified Data.List as List
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Logger as Logger
import qualified Util.Texts as Texts
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.JScore.Check as Check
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
    let f = generate [Toplevel.Balungan] order . Text.unlines
        order =
            [ ("buko", T.Tanggung, Nothing)
            , ("ompak", T.Tanggung, Just (0, 1))
            , ("ompak", T.Dadi, Just (1, 2))
            , ("ngelik", T.Dadi, Nothing)
            , ("ompak", T.Dadi, Nothing)
            ]
        tanggung = [(5, 1), (5, 1)]
        dadi = replicate 4 (5, 1)
    let source =
            [ "%laras = slendro-manyura"
            , "balungan [ >buko ...1 >ompak 1235 2356 >ngelik 5321 ]"
            , "%instrument = gender-barung"
            , "%irama = tanggung"
            , "%section = ompak"
            , mkBlock ("....", "buko", replicate 4 (5, 1))
            , mkBlock ("1235", "", tanggung)
            , "%irama = dadi"
            , mkBlock ("1235", "", dadi)
            , mkBlock ("2356", "", dadi)
            , "%section = ngelik"
            , mkBlock ("5321", "", dadi)
            , "%instrument = gender-panerus"
            , "%irama = tanggung"
            , "%section = ompak"
            , mkBlock ("....", "buko", tanggung)
            , mkBlock ("1235", "", tanggung)
            ]
    -- The order calls each section block.  Identical entries would call
    -- the same block.
    rightEqual (f source)
        [ ("score", [(">",
            [ (0, 8, "buko"), (8, 4, "ompak-1"), (12, 4, "ompak-2")
            , (16, 4, "ngelik"), (20, 8, "ompak-3")
            ])])
        -- Bukos end together.
        , ("buko",
            [ (">balungan", [(8, 0, "31")])
            , (">gb", [(0, 8, "gb-t-buko")])
            , (">gp", [(4, 4, "gp-t-buko")])
            ])
        , ("ompak-1",
            [ (">balungan", mkEvents 1 "1235")
            , (">gb", [(0, 4, "gb-t-seleh-5")])
            , (">gp", [(0, 4, "gp-t-seleh-5")])
            ])
        -- Only the second gatra, and gender-panerus doesn't play dadi.
        , ("ompak-2",
            [ (">balungan", mkEvents 1 "2356")
            , (">gb", [(0, 4, "gb-d-seleh-6")])
            ])
        , ("ngelik",
            [ (">balungan", mkEvents 1 "5321")
            , (">gb", [(0, 4, "gb-d-seleh-1")])
            ])
        , ("ompak-3",
            [ (">balungan", mkEvents 1 "12352356")
            , (">gb", [(0, 4, "gb-d-seleh-5"), (4, 4, "gb-d-seleh-6")])
            ])
        ]

test_peking :: Test
test_peking = do
    -- 'test_pekingPattern' has the patterns for each irama.  Solo is the
    -- same notes as Yogya, each one step later, so the first step is empty
    -- and the last note is dropped.
    let generate style order = fmap extract
            . generateBlocks [Toplevel.Peking style] order . (header <>)
            . Text.unlines
        extract = map (\(s, _, p) -> (s, Text.last p))
            . concatMap snd . filter ((== ">peking") . fst) . uncurry flatten
        header =
            "%irama = tanggung\n\
            \%laras = slendro-manyura\n\
            \%section = ompak\n\
            \%instrument = gender-barung\n"
    let yogya = generate Toplevel.Yogya
        solo = generate Toplevel.Solo
        ompakOrder = [("ompak", T.Tanggung, Nothing)]
        at start step = zip (Lists.range_ start step)
        block gatra name = mkBlock (gatra, name, [(5, 1), (5, 1)])
        dadiBlock gatra = mkBlock (gatra, "", replicate 4 (5, 1))
    rightEqual (yogya ompakOrder [ompak "..3.", block "..3." ""]) $
        at 0.5 0.5 "55335533"
    -- Don't play buko.
    let bukoBlock = [ompak "6532", block "...." "buko", block "6532" ""]
        bukoOrder = ("buko", T.Tanggung, Nothing) : ompakOrder
    rightEqual (yogya bukoOrder bukoBlock) (at 4.5 0.5 "66553322")
    rightEqual (solo bukoOrder bukoBlock) (at 5 0.5 "6655332")
    -- A rest is the previous pitch, so .3.2 is 2332.  Each A repeats the
    -- previous B, so it's replaced with a neighbor.
    let rest = [ompak "6532 .3.2", block "6532" "", block ".3.2" ""]
    rightEqual (yogya ompakOrder rest) (at 0.5 0.5 "6655332255331122")
    rightEqual (solo ompakOrder rest) (at 1 0.5 "665533225533112")
    -- With no previous pitch, .3.2 is 3332.
    let first = [ompak ".3.2 '6532", block ".3.2" "", block "6532" ""]
    rightEqual (yogya ompakOrder first) (at 0.5 0.5 "5533112266553322")
    rightEqual (solo ompakOrder first) (at 1 0.5 "553311226655332")

    -- Each section is its own block, so in Solo, the last note of a section
    -- isn't played at the start of the next one.
    let balungan = "balungan [ >a 2321 '5321 >b 3231 ]"
    let toDadi =
            [ balungan
            , "%section = a", block "2321" "", block "5321" ""
            , "%section = b", "%irama = dadi", dadiBlock "3231"
            ]
        dadiOrder = [("a", T.Tanggung, Nothing), ("b", T.Dadi, Nothing)]
    rightEqual (yogya dadiOrder toDadi) $
        at 0.5 0.5 "2233221155332211" ++ at 8.25 0.25 "3322332233113311"
    rightEqual (solo dadiOrder toDadi) $
        at 1 0.5 "223322115533221" ++ at 8.5 0.25 "332233223311331"
    let toTanggung =
            [ balungan
            , "%section = a", "%irama = dadi", dadiBlock "2321"
            , dadiBlock "5321"
            , "%section = b", "%irama = tanggung", block "3231" ""
            ]
        tanggungOrder = [("a", T.Dadi, Nothing), ("b", T.Tanggung, Nothing)]
    rightEqual (yogya tanggungOrder toTanggung) $
        at 0.25 0.25 "22332233221122115533553322112211"
        ++ at 8.5 0.5 "33223311"
    rightEqual (solo tanggungOrder toTanggung) $
        at 0.5 0.25 "2233223322112211553355332211221"
        ++ at 9 0.5 "3322331"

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
    equal (skip $ f T.Wiled "33223311") "5323123253232161"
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

-- | Put the section blocks' events where the score calls them, and merge the
-- tracks with the same title.  Each note track's pitches are shown in the
-- text of its notes.
flatten :: Toplevel.ConvertedBlock -> [Toplevel.ConvertedBlock] -> [Track]
flatten score sections =
    [ (title, concatMap snd tracks)
    | (title, tracks) <- Lists.keyedGroupStable fst
        [ (title, map (shift start) events)
        | (note, _) <- score.cblockTracks
        , (start, _, name) <- map eEvent (Convert.trackEvents note)
        , Just section <- [lookup name byName]
        , (title, events) <- map eTrackPitch section.cblockTracks
        ]
    ]
    where
    byName = [(section.cblockName, section) | section <- sections]
    shift start (s, d, text) = (s + start, d, text)

-- | Run 'Toplevel.generate', and return the tracks of each block.
generate :: [Toplevel.Instrument] -> T.Order -> Text
    -> Either Text [(Text, [Track])]
generate insts order code = do
    (scoreBlock, sections) <- generateBlocks insts order code
    pure
        [ (block.cblockName, map eTrackPitch block.cblockTracks)
        | block <- scoreBlock : sections
        ]

-- | Check, resolve, and run 'Toplevel.generate'.
generateBlocks :: [Toplevel.Instrument] -> T.Order -> Text
    -> Either Text (Toplevel.ConvertedBlock, [Toplevel.ConvertedBlock])
generateBlocks insts order code = do
    parsed <- Parse.parseScore code
    let ((metaBlocks, mbBalungan), errs) =
            Logger.runId $ Check.forIntegrate Nothing parsed
    unless (null errs) $
        Left $ Text.unlines $ map (T.showError "fn" code) errs
    balungan <- tryJust "no balungan" mbBalungan
    metaBlocks <- first (Text.unlines . map fst) $
        JScore.resolveBlocks metaBlocks
    Toplevel.generate [minBound..] insts order balungan metaBlocks

-- | Show a note track's pitches in the text of its notes.
eTrackPitch :: (Convert.Track, [Convert.Track]) -> Track
eTrackPitch (note, pitches) =
    ( Convert.trackTitle note
    , zipWith addPitch pitchTexts (map eEvent (Convert.trackEvents note))
    )
    where
    pitchTexts = map (Just . Event.text) (concatMap Convert.trackEvents pitches)
        ++ repeat Nothing
    addPitch mbPitch (s, d, text) =
        (s, d, Texts.join2 " " (fromMaybe "" mbPitch) text)

-- | Convert the score, and return the tracks of each of its blocks, which
-- are from 'Toplevel.instrumentTrack'.
blockTracks :: Text -> Either Text [[Track]]
blockTracks = fmap (\(_, _, blocks) -> map extract blocks) . convertSource []
    where
    extract = map (eTrack . fst) . Toplevel.cblockTracks
    eTrack track =
        (Convert.trackTitle track, map eEvent (Convert.trackEvents track))

eEvent :: Event.Event -> Event
eEvent e = (Event.start e, Event.duration e, Event.text e)

convertSource :: [Toplevel.Instrument] -> Text
    -> Either Text
        ( JScore.ConvertedBlock, [JScore.ConvertedBlock]
        , [JScore.ConvertedBlock]
        )
convertSource insts code =
    first (Text.intercalate "; ") $
    JScore.convertScore config "fn" code
        =<< first (:[]) (Parse.parseScore code)
    where
    config = JScore.defaultConfig
        { JScore.configToplevelInstruments = insts }
