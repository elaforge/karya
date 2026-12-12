-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Toplevel_test where
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Texts as Texts
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.T as T

import qualified Ui.Event as Event

import           Global
import           Types
import           Util.Test.Global


test_generate :: Test
test_generate = do
    let f = fmap fst . generate . (scoreMeta T.GenderBarung <>)
    -- Each balungan note lasts until the next, and the last has 0 duration.
    let events es =
            [ (t, if t == fromIntegral (Text.length es) then 0 else 1
              , "3" <> Text.singleton e
              )
            | (t, e) <- zip (Lists.range_ 1 1) (Text.unpack es)
            ]
    rightEqual (f
        "3231 dualolo [\n\
        \    > 5555 | 5555\n\
        \    > 1111 | 1111\n\
        \]\n"
        )
        [ (">balungan", events "3231")
        , (">gb", [(0, 4, "gb-t-dll-kp-1")])
        ]
    rightEqual (f
        "3231 dualolo [\n\
        \    > 5555 | 5555\n\
        \    > 1111 | 1111\n\
        \]\n\
        \5321 dualolo\n"
        )
        [ (">balungan", events "32315321")
        , (">gb", [(0, 4, "gb-t-dll-kp-1"), (4, 4, "gb-t-dll-kp-1")])
        ]
    -- Different instruments.
    rightEqual (f
        "3231 dualolo [\n\
        \    > 5653 | .6.56 1\n\
        \    > .12_ | 6 2 321\n\
        \]\n\
        \%instrument = gender-panerus\n\
        \3231 [\n\
        \    > '161..616 | ..616.61\n\
        \    >  ...35... | 35...5..\n\
        \]\n"
        )
        [ (">balungan", events "3231")
        , (">gb", [(0, 4, "gb-t-dll-gb-1")])
        , (">gp", [(0, 4, "gp-t-seleh-1")])
        ]
    -- A buko is optional, other instruments start after it.
    rightEqual (f
        ".... buko [\n\
        \    > 5555 | 5555\n\
        \    > 1111 | 1111\n\
        \]\n\
        \3231 dualolo [\n\
        \    > 5653 | .6.56 1\n\
        \    > .12_ | 6 2 321\n\
        \]\n\
        \%instrument = gender-panerus\n\
        \3231 [\n\
        \    > '161..616 | ..616.61\n\
        \    >  ...35... | 35...5..\n\
        \]\n"
        )
        [ (">balungan", [(t + 4, d, e) | (t, d, e) <- events "3231"])
        , (">gb", [(0, 4, "gb-t-buko"), (4, 4, "gb-t-dll-gb-1")])
        , (">gp", [(4, 4, "gp-t-seleh-1")])
        ]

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
generate =
    bimap (Text.intercalate "; ") (extract . fst) . JScore.convertSource "fn"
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
