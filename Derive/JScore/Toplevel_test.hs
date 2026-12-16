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

import qualified Ui.Event as Event

import           Global
import           Types
import           Util.Test.Global


test_generate :: Test
test_generate = do
    let header = "%irama = lancar\n%laras = slendro-manyura\n"
    let f = fmap fst . generate . (header <>)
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

-- | Convert the score, and return the toplevel block's tracks and duration,
-- which are from 'Toplevel.generate'.  Each note track's pitches are shown in
-- the text of its notes.
generate :: Text -> Either Text ([Track], T.Time)
generate = fmap (extract . fst) . convertSource
    where
    extract top =
        (map eTrack (JScore.blockTracks top), JScore.blockDuration top)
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

convertSource :: Text
    -> Either Text (JScore.ConvertedBlock, [JScore.ConvertedBlock])
convertSource code =
    first (Text.intercalate "; ") $
    JScore.convertScore Nothing [minBound ..] "fn" code
    =<< first (:[]) (Parse.parseScore code)
