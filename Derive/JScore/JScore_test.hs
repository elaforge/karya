-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.JScore_test where
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Texts as Texts
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.EnvKey as EnvKey
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.Score as Score

import qualified Ui.Block as Block
import qualified Ui.Event as Event
import qualified Ui.Id as Id
import qualified Ui.Ui as Ui
import qualified Ui.UiTest as UiTest

import           Global
import           Types
import           Util.Test.Global


-- Make sure there is a valid Meta.
scoreMeta :: T.Instrument -> Text
scoreMeta inst =
    "%irama = tanggung\n\
    \%laras = slendro-manyura\n\
    \%instrument = " <> T.instrumentEnum inst <> "\n"

test_convertSource :: Test
test_convertSource = do
    let f = fmap fst . convertSource . (scoreMeta T.GenderBarung <>)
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
        [ (">", events "3231")
        , (">gb", [(0, 4, "gb-t-dll-kp-1")])
        ]
    rightEqual (f
        "3231 dualolo [\n\
        \    > 5555 | 5555\n\
        \    > 1111 | 1111\n\
        \]\n\
        \5321 dualolo\n"
        )
        [ (">", events "32315321")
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
        [ (">", events "3231")
        , (">gb", [(0, 4, "gb-t-dll-gb-1")])
        , (">gp", [(0, 4, "gp-t-seleh-1")])
        ]
    -- TODO move to Check_test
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
        "inconsistent gatra in section (no section): 05,02,03,01 vs\
        \ 03,02,03,01"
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
        [ (">", [(t + 4, d, e) | (t, d, e) <- events "3231"])
        , (">gb", [(0, 4, "gb-t-buko"), (4, 4, "gb-t-dll-gb-1")])
        , (">gp", [(4, 4, "gp-t-seleh-1")])
        ]

test_resolveEmpty :: Test
test_resolveEmpty = do
    let f = fmap (extract . fst) . convertSource
            . (scoreMeta T.GenderBarung <>) . makeLines
        extract = map (map eventText . snd) . drop 1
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
    -- TODO if not JScore.closestMatch
    -- leftLike (f
    --     [ ("3231", "dualolo", k51)
    --     , ("3231", "dualolo", Just ("5", "2"))
    --     , ("5321", "dualolo", Nothing)
    --     ])
    --     "multiple matches: dualolo kempyung 1, dualolo 2"
    rightEqual (f
        [ ("3231", "dualolo", k51)
        , ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-2", "gb-t-dll-2"]]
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
    -- 66.. is a better match for ..6.
    rightEqual (f
        [ ("66..", "dll", k51)
        , ("2356", "dll", Just ("6", "1"))
        , ("..6.", "dll", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-1", "gb-t-dll-kp-1"]]

test_encodeNames :: Test
test_encodeNames = do
    let f = fmap (extract . fst) . convertSource . (scoreMeta T.GenderBarung <>)
        extract = map (map eventText . snd) . drop 1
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

test_events :: Test
test_events = do
    let f inst = fmap extract . convertSource . (scoreMeta inst <>)
            . Text.unlines
        extract = concat . snd
    -- Gatras are 2 bars in tanggung.
    rightEqual (f T.GenderBarung ["1235 [ > 1 2/ 3 5 | . ]"])
        [(">gb", [(0.5, 0.5, ""), (1, 0, ""), (1.5, 0.5, ""), (2, 0, "")])]
    rightEqual (f T.Gambang ["1235 [ > 1 2/ 3 5 | . ]"])
        [ (">gam | hand=l",
            [(0.5, 0, ""), (1, 0, ""), (1.5, 0, ""), (2, 0, "")])
        , (">gam | hand=r", [(0.5, 0, ""), (1, 0, "/"), (2, 0, "")])
        ]

test_balunganTrack :: Test
test_balunganTrack = do
    let header =
            "%laras = slendro-manyura\n\
            \%irama = tanggung\n"
    let f = fmap (extract . fst) . convertSource . (header <>) . Text.unlines
        make balungan = makeLine (balungan, "", Just ("5", "1"))
        extract = map (map eventText . snd) . take 1
    let panerus = "%instrument = gender-panerus"
        barung = "%instrument = gender-barung"
        ompak = "%section = ompak"
    -- A buko is on the track, even though it's not in the checked balungan.
    rightEqual (f
        [ barung, makeLine ("1235", "buko", Just ("5", "1"))
        , make "5321"
        , panerus, make "5321"
        ])
        [["31", "32", "33", "35", "35", "33", "32", "31"]]
    -- The explicit balungan is used even where no part plays it, and each
    -- section name goes after its first note.
    rightEqual
        (f [ "balungan [ >ompak 1235 >ngelik 5321 ]"
           , barung, ompak, make "1235"
           ])
        [ [ "31 -- ompak", "32", "33", "35", "35 -- ngelik", "33", "32"
          , "31"
          ]
        ]

eventText :: (a, b, c) -> c
eventText (_, _, c) = c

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
    extract (top, bs) = (map eTop (JScore.blockTracks top), map eBlock bs)
    eBlock = map (eTrack . fst) . JScore.blockTracks
    eTrack track =
        (Convert.trackTitle track, map eEvent (Convert.trackEvents track))
    eEvent e = (Event.start e, Event.duration e, Event.text e)
    -- Show the toplevel's pitches in the text of their notes.
    eTop (note, pitches) = second (zipWith addPitch pitchTexts) (eTrack note)
        where
        pitchTexts = map (Just . Event.text)
            (concatMap Convert.trackEvents pitches) ++ repeat Nothing
    addPitch mbPitch (s, d, text) =
        (s, d, Texts.join2 " " (fromMaybe "" mbPitch) text)

test_integrate_rename :: Test
test_integrate_rename = do
    let run state = Ui.exec state . JScore.integrate "fn"
            . (scoreMeta T.GenderBarung <>)
        extract = map fst . UiTest.extractBlocks
        -- The first track and the pitch of the first note.
        firstTrack name state = do
            tracks <- lookup name (UiTest.extractBlocks state)
            (_, notes) : (_, pitches) : _ <- pure tracks
            pure (take 1 notes, map eventText (take 1 pitches))
        dll1 = "3231 dualolo [ > 5555 | 5555 > 1111 | 1111 ]\n"
        dll2 = "3232 dualolo [ > 6666 | 6666 > 2222 | 2222 ]\n"
        edit name state = expectRight $ Ui.exec state $ do
            ns <- Ui.getNamespace
            let blockId = Id.BlockId $ Id.id ns name
            trackId <- Ui.require "no tracks" . Lists.head
                . Block.blockTrackIds =<< Ui.getBlock blockId
            Ui.insertEvent trackId (Event.event 0 1 "edit")
    let state = edit "gb-t-dll-kp-1" $ expectRight $ run Ui.empty dll1
    equal (firstTrack "gb-t-dll-kp-1" state) $
        Just ([(0, 0.5, "edit")], ["31"])
    -- Changing the seleh changes the name, but it's the same block, so the
    -- edit is kept.
    let renamed = expectRight $ run state dll2
    equal (extract renamed) ["gb-t-dll-kp-2", "score -- cancel"]
    equal (firstTrack "gb-t-dll-kp-2" renamed) $
        Just ([(0, 0.5, "edit")], ["32"])

    -- Two blocks can swap names.
    let state = edit "gb-t-dll-kp-1" $ expectRight $
            run Ui.empty (dll1 <> dll2)
    let swapped = expectRight $ run state (dll2 <> dll1)
    equal (extract swapped)
        ["gb-t-dll-kp-1", "gb-t-dll-kp-2", "score -- cancel"]
    equal (firstTrack "gb-t-dll-kp-2" swapped) $
        Just ([(0, 0.5, "edit")], ["32"])
    equal (firstTrack "gb-t-dll-kp-1" swapped) $
        Just ([(0.5, 0.5, "")], ["31"])

    -- Changing the section changes the key but not the name, so the block
    -- with the name is adopted, and keeps the edit.
    let state = edit "gb-t-dll-kp-1" $ expectRight $
            run Ui.empty ("%section = ompak\n" <> dll1)
    let adopted = expectRight $ run state ("%section = ngelik\n" <> dll1)
    equal (firstTrack "gb-t-dll-kp-1" adopted) $
        Just ([(0, 0.5, "edit")], ["31"])
    -- Also blocks from the old single "jscore" key.
    let oldKey = expectRight $ Ui.exec state $ do
            ns <- Ui.getNamespace
            let blockId = Id.BlockId $ Id.id ns "gb-t-dll-kp-1"
            manual <- Block.blockIntegratedManual <$> Ui.getBlock blockId
            forM_ (Map.keys manual) $ \key ->
                Ui.setIntegratedManual blockId key Nothing
            Ui.setIntegratedManual blockId "jscore"
                (Just (concat (Map.elems manual)))
    equal (firstTrack "gb-t-dll-kp-1" (expectRight (run oldKey dll1))) $
        Just ([(0, 0.5, "edit")], ["31"])

test_final_duration :: Test
test_final_duration = do
    -- A gatra's final notes get their duration from the following gatra.
    let score =
            "%irama = tanggung\n%laras = pelog-lima\n\
            \%instrument = gender-barung\n"
            <> Text.unlines (replicate 2
                "3231 dualolo [ > 5555 | 5555 > 1111 | 1111 ]")
        create = do
            top <- Ui.require "no toplevel" . fst
                =<< either (Ui.throw . Text.unlines) pure
                =<< JScore.integrate "fn" score
            title <- Block.blockTitle <$> Ui.getBlock top
            Ui.setBlockTitle top ("scale=pelog-lima | " <> title)
            pure top
        (top, state) = UiTest.run Ui.empty create
        result = DeriveTest.deriveBlockSetup (DeriveTest.withPatch id "gb")
            state top
        extract e = (Score.eventStart e, Score.eventDuration e,
            DeriveTest.eEnviron EnvKey.hand e)
        -- The balungan track also has notes, but without a hand.
        finals = filter (\(s, _, hand) -> s `elem` [4, 8] && hand /= Nothing)
    equal (first finals (DeriveTest.extract extract result))
        ( [ (4, 0.5, Just "l"), (4, 0.5, Just "r")
          , (8, 1, Just "l"), (8, 1, Just "r")
          ]
        , []
        )

test_buko :: Test
test_buko = do
    -- A buko has its own length, and the bukos of different instruments end
    -- at the same time, where the gatras start.
    let source = scoreMeta T.GenderBarung <>
            ".... buko [ > 5555 | 5555 | 5555 | 5555 ]\n\
            \3231 [ > 5555 | 5555 > 1111 | 1111 ]\n\
            \%instrument = gender-panerus\n\
            \.... buko [ > 12121212 | 12121212 ]\n\
            \3231 [ > 21212121 | 21212121 ]\n"
        f = fmap extract . JScore.convertSource "fn"
        extract (top, blocks) =
            ( [ (Convert.trackTitle t, map eTime (Convert.trackEvents t))
              | (t, _) <- drop 1 (JScore.blockTracks top)
              ]
            , map JScore.blockDuration blocks
            )
        eTime e = (Event.start e, Event.duration e)
    rightEqual (f source)
        ( [(">gb", [(0, 8), (8, 4)]), (">gp", [(4, 4), (8, 4)])]
        , [8, 4, 4, 4]
        )
    -- The buko's ruler is as long as the buko.
    let rulerEnds = UiTest.eval Ui.empty $ do
            _ <- either (Ui.throw . Text.unlines) pure
                =<< JScore.integrate "fn" source
            blockIds <- Ui.allBlockIds
            mapM (\b -> (Id.identName b,) <$> Ui.blockRulerEnd b) blockIds
    equal [(name, end) | (name, end) <- rulerEnds, "buko" `Text.isInfixOf` name]
        [("gb-t-buko", 8), ("gp-t-buko", 4)]

test_laras :: Test
test_laras = do
    -- Parts in different laras are converted to the first one, so their
    -- balungan agrees.
    let source =
            "%irama = tanggung\n%laras = slendro-manyura\n\
            \%instrument = gender-barung\n\
            \3231 [ > 5555 | 5555 > 1111 | 1111 ]\n\
            \%laras = pelog-barang\n%instrument = gender-panerus\n\
            \3237 [ > 27272727 | 27272727 ]\n"
        f toLaras = bimap (Text.intercalate "; ") (balungan . fst) $
            JScore.convertScore toLaras "fn" source $
            expectRight (Parse.parseScore source)
        balungan top =
            [ Event.text e
            | (_, pitches) <- take 1 (JScore.blockTracks top)
            , track <- pitches, e <- Convert.trackEvents track
            ]
    rightEqual (f Nothing) ["33", "32", "33", "31"]
    -- Or the given one.
    rightEqual (f (Just T.PelogBarang)) ["33", "32", "33", "27"]
    leftLike (f (Just T.SlendroNem))
        "no conversion from slendro-manyura to slendro-nem"

test_gongKenong :: Test
test_gongKenong = do
    let f = fmap (filter ((`elem` [">gong", ">kenong"]) . fst) . fst)
            . convertSource . (scoreMeta T.GenderBarung <>)
    -- Kenong is pitched in octave 3, and also plays on gong.  Gong is just an
    -- O.
    rightEqual (f "2126^ [ > 5555 | 5555 > 1111 | 1111 ]\n\
            \3532) [ > 5555 | 5555 > 2222 | 2222 ]\n")
        [ (">gong", [(8, 0, "O")])
        , (">kenong", [(4, 4, "36"), (8, 0, "32")])
        ]
    -- A rest plays the previous pitch.  Kenong lasts until the end.
    rightEqual (f "33.^. [ > 3333 | 3333 > 1111 | 1111 ]\n")
        [(">kenong", [(3, 1, "33")])]
    -- No marks, no tracks.
    rightEqual (f "2126 [ > 5555 | 5555 > 1111 | 1111 ]\n") []
