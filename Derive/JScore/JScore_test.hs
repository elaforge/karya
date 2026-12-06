-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.JScore_test where
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.JScore.JScore as JScore
import qualified Ui.Event as Event

import           Global
import           Types
import           Util.Test.Global


test_convertSource :: Test
test_convertSource = do
    let header =
            "%laras = slendro-manyura\n\
            \%instrument = gender-barung\n\
            \%irama = tanggung\n"
    let f = fmap fst . convertSource . (header <>)
    let events es =
            [ (t, -0, Text.singleton e)
            | (t, e) <- zip (Lists.range_ 1 1) es
            ]
    rightEqual (f
        "3231 dualolo [\n\
        \    > 5555 | 5555\n\
        \    > 1111 | 1111\n\
        \]\n"
        )
        [ ("-- >", events "3231")
        , (">gb", [(0, 4, "gb-t-dll-kp-1")])
        ]
    rightEqual (f
        "3231 dualolo [\n\
        \    > 5555 | 5555\n\
        \    > 1111 | 1111\n\
        \]\n\
        \5321 dualolo\n"
        )
        [ ("-- >", events "32315321")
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
        [ ("-- >", events "3231")
        , (">gb", [(0, 4, "gb-t-dll-gb-1")])
        , (">gp", [(0, 4, "gp-t-seleh-1")])
        ]
    leftLike (f
        "3231 dualolo [\n\
        \    > 5653 | .6.56 1\n\
        \    > .12_ | 6 2 321\n\
        \]\n\
        \%instrument = gender-panerus\n\
        \5231 [\n\
        \    > '161..616 | ..616.61\n\
        \    >  ...35... | 35...5..\n\
        \]\n"
        )
        "*inconsistent gatra:\n3231 5231*"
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
        [ ("-- >", [(t + 4, d, e) | (t, d, e) <- events "3231"])
        , (">gb", [(0, 4, "gb-t-buko-kp-1"), (4, 4, "gb-t-dll-gb-1")])
        , (">gp", [(4, 4, "gp-t-seleh-1")])
        ]

test_resolveEmpty :: Test
test_resolveEmpty = do
    let header =
            "%laras = slendro-manyura\n\
            \%instrument = gender-barung\n\
            \%irama = tanggung\n"
    let f = fmap (extract . fst) . convertSource . (header <>) . makeLines
        extract = map (map (\(_, _, e) -> e) . snd) . drop 1
    let k51 = Just ("5", "1")
    leftLike (f
        [ ("3231", "dualolo", k51)
        , ("5321", "tumurun", Nothing)
        ])
        "tumurun: no matches, candidates: dualolo kempyung 1"
    -- only show matching prefix candidates, if any
    leftLike (f
        [ ("3231", "dualolo gede", k51)
        , ("5321", "tumurun", k51)
        , ("5321", "dualolo", Nothing)
        ])
        "dualolo: no matches, candidates: dualolo-gede"
    rightEqual (f
        [ ("3231", "dualolo", k51)
        , ("5321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-kp-1"]]
    leftLike (f
        [ ("3231", "dualolo", k51)
        , ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dualolo", Nothing)
        ])
        "multiple matches: dualolo kempyung 1, dualolo 2"
    -- disambiguate with kempyung
    rightEqual (f
        [ ("3231", "dualolo", k51)
        , ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dll kp", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-2", "gb-t-dll-kp-1"]]
    -- if kempyung given, must match
    leftLike (f
        [ ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dll kp", Nothing)
        ])
        "no matches, candidates: dualolo 2"
    -- disambiguate with balungan
    rightEqual (f
        [ ("3231", "dll", k51)
        , ("5321", "dualolo", Just ("6", "1"))
        , ("5321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-1", "gb-t-dll-1"]]
    -- disambiguate with balungan seleh
    rightEqual (f
        [ ("3231", "dll", k51)
        , ("5322", "dualolo", Just ("6", "2"))
        , ("3321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-kp-2", "gb-t-dll-kp-1"]]
    -- multiple identical matches not ambiguous
    rightEqual (f
        [ ("3231", "dll", k51)
        , ("3231", "dll", k51)
        , ("3231", "dll", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-kp-1", "gb-t-dll-kp-1"]]

test_encodeNames :: Test
test_encodeNames = do
    let header =
            "%laras = slendro-manyura\n\
            \%instrument = gender-barung\n\
            \%irama = tanggung\n"
    let f = fmap (extract . fst) . convertSource . (header <>)
        extract = map (map (\(_, _, e) -> e) . snd) . drop 1
    let make = Text.unlines . map makeLine
            . map (\(a, b, (p1, p2)) -> (a, b, Just (showt p1, showt p2)))
    rightEqual (f $ make
        [ ("3211", "tumurun", (5, 1))
        , ("5211", "tumurun", (5, 1))
        , ("5311", "tumurun", (5, 1))
        ])
        [["gb-t-tm-kp-1", "gb-t-tm-kp-1", "gb-t-tm-kp-1"]]
    -- Same tracks get unified, and different final chords don't need
    -- disambiguation.
    rightEqual (f $ make
        [ ("3211", "tumurun", (5, 1))
        , ("5211", "tumurun", (5, 1))
        , ("5311", "tumurun", (6, 2))
        ])
        [["gb-t-tm-kp-1", "gb-t-tm-kp-1", "gb-t-tm-kp-2"]]
    rightEqual (f $ make
        [ ("1111", "tumurun", (5, 1))
        , ("2222", "tumurun", (6, 2))
        , ("1111", "tumurun", (5, 1))
        ])
        [["gb-t-tm-kp-1", "gb-t-tm-kp-2", "gb-t-tm-kp-1"]]
    -- Same name, chord, and gatra, but different tracks, needs an index.
    rightEqual (f $ make [("1111", "tumurun", (5, 1))]
        <> "\n 1111 tumurun [ > 3555 | 5555 > 1111 | 1111 ]"
        )
        [["gb-t-tm-kp-1-1111-a", "gb-t-tm-kp-1-1111-b"]]

makeLine :: (Text, Text, Maybe (Text, Text)) -> Text
makeLine (balungan, name, mbPitches) = Text.unwords $
    balungan : name : case mbPitches of
        Nothing -> []
        Just (p1, p2) ->
            [ "["
            , ">", pitches p1, "|", pitches p1
            , ">", pitches p2, "|", pitches p2
            , "]"
            ]
    where pitches = mconcat . replicate 4

makeLines :: [(Text, Text, Maybe (Text, Text))] -> Text
makeLines = Text.unlines . map makeLine

type Track = (Text, [Event])
type Event = (TrackTime, TrackTime, Text)

convertSource :: Text -> Either Text ([Track], [[Track]])
convertSource =
    bimap (Text.intercalate "; ") extract . JScore.convertSource "fn"
    where
    extract (top, bs) = (eBlock top, map eBlock bs)
    eBlock = map (eTrack . fst) . JScore.blockTracks
    eTrack track =
        (Convert.trackTitle track, map eEvent (Convert.trackEvents track))
    eEvent e = (Event.start e, Event.duration e, Event.text e)

test_convertSource_half_gatra :: Test
test_convertSource_half_gatra = do
    let header =
            "%laras = slendro-manyura\n\
            \%instrument = gender-panerus\n\
            \%irama = wiled\n"
    let f = fmap (second (map (map snd))) . convertSource . (header <>)
        block = [(0.5, 0.5, ""), (1, 0.5, ""), (1.5, 0.5, ""), (2, 0, "")]
    -- Half gatras are 2t, and their balungan has only the 2nd and 4th notes.
    rightEqual (f
        ".3.2 [\n\
        \    > 5 | 5 | 5 | 5\n\
        \]\n\
        \...5 [\n\
        \    > 6 | 6 | 6 | 6\n\
        \]\n"
        )
        ( [ ("-- >", [(1, -0, "3"), (2, -0, "2"), (4, -0, "5")])
          , (">gp", [(0, 2, "gp-w-seleh-2"), (2, 2, "gp-w-seleh-5")])
          ]
        , [[block], [block]]
        )
    leftLike (f "6532 [\n    > 5\n]\n") "half gatra should have"
