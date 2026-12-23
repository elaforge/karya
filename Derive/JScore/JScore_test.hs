-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.JScore_test where
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.JScore.Toplevel as Toplevel
import qualified Derive.JScore.Toplevel_test as Toplevel_test

import qualified Ui.Block as Block
import qualified Ui.Event as Event
import qualified Ui.Id as Id
import qualified Ui.Ui as Ui
import qualified Ui.UiTest as UiTest

import           Global
import           Types
import           Util.Test.Global


-- | Make sure there is a valid Meta, and a balungan with the given gatras.
scoreMeta :: T.Instrument -> Text -> Text
scoreMeta inst balungan =
    "%irama = tanggung\n\
    \%laras = slendro-manyura\n\
    \balungan [ >ompak " <> balungan <> " ]\n\
    \%section = ompak\n\
    \%instrument = " <> T.instrumentEnum inst <> "\n"

test_resolveEmpty :: Test
test_resolveEmpty = do
    let f balungan = fmap (extract . fst . extractBlocks) . convertSource
            . (scoreMeta T.GenderBarung balungan <>) . mkBlocks
        extract = map (map eventText . snd) . drop 1
    let k51 = Just ("5", "1")
    leftLike (f "3231 '5321"
        [ ("3231", "dualolo", k51)
        , ("5321", "tumurun", Nothing)
        ])
        "tumurun: no matches, candidates: dualolo kempyung 1"
    -- only show matching prefix candidates, if any
    leftLike (f "3231 '5321 '5321"
        [ ("3231", "dualolo gede", k51)
        , ("5321", "tumurun", k51)
        , ("5321", "dualolo", Nothing)
        ])
        "dualolo: no matches, candidates: dualolo-gede"
    rightEqual (f "3231 '5321"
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
    rightEqual (f "3231 3231 '5321"
        [ ("3231", "dualolo", k51)
        , ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-2", "gb-t-dll-2"]]
    -- disambiguate with kempyung
    rightEqual (f "3231 3231 '5321"
        [ ("3231", "dualolo", k51)
        , ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dll kp", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-2", "gb-t-dll-kp-1"]]
    -- if kempyung given, must match
    leftLike (f "3231 '5321"
        [ ("3231", "dualolo", Just ("5", "2"))
        , ("5321", "dll kp", Nothing)
        ])
        "no matches, candidates: dualolo 2"
    -- disambiguate with balungan
    rightEqual (f "3231 '5321 '5321"
        [ ("3231", "dll", k51)
        , ("5321", "dualolo", Just ("6", "1"))
        , ("5321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-1", "gb-t-dll-1"]]
    -- disambiguate with balungan seleh
    rightEqual (f "3231 '5322 3321"
        [ ("3231", "dll", k51)
        , ("5322", "dualolo", Just ("6", "2"))
        , ("3321", "dualolo", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-kp-2", "gb-t-dll-kp-1"]]
    -- multiple identical matches not ambiguous
    rightEqual (f "3231 3231 3231"
        [ ("3231", "dll", k51)
        , ("3231", "dll", k51)
        , ("3231", "dll", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-kp-1", "gb-t-dll-kp-1"]]
    -- 66.. is a better match for ..6.
    rightEqual (f "66.. ,2356 ..6."
        [ ("66..", "dll", k51)
        , ("2356", "dll", Just ("6", "1"))
        , ("..6.", "dll", Nothing)
        ])
        [["gb-t-dll-kp-1", "gb-t-dll-1", "gb-t-dll-kp-1"]]

test_encodeNames :: Test
test_encodeNames = do
    let f balungan = fmap (extract . fst . extractBlocks) . convertSource
            . (scoreMeta T.GenderBarung balungan <>)
        extract = map (map eventText . snd) . drop 1
    let make = Text.unlines . map mkBlock
            . map (\(a, b, (p1, p2)) -> (a, b, Just (showt p1, showt p2)))
    rightEqual (f "3211 '5211 '5311" $ make
        [ ("3211", "tumurun", (5, 1))
        , ("5211", "tumurun", (5, 1))
        , ("5311", "tumurun", (5, 1))
        ])
        [["gb-t-tm-kp-1", "gb-t-tm-kp-1", "gb-t-tm-kp-1"]]
    -- Same tracks get unified, and different final chords don't need
    -- disambiguation.
    rightEqual (f "3211 '5211 '5311" $ make
        [ ("3211", "tumurun", (5, 1))
        , ("5211", "tumurun", (5, 1))
        , ("5311", "tumurun", (6, 2))
        ])
        [["gb-t-tm-kp-1", "gb-t-tm-kp-1", "gb-t-tm-kp-2"]]
    rightEqual (f "1111 2222 1111" $ make
        [ ("1111", "tumurun", (5, 1))
        , ("2222", "tumurun", (6, 2))
        , ("1111", "tumurun", (5, 1))
        ])
        [["gb-t-tm-kp-1", "gb-t-tm-kp-2", "gb-t-tm-kp-1"]]
    -- Same name, chord, and gatra, but different tracks, needs an index.
    rightEqual (f "1111 1111" $ make [("1111", "tumurun", (5, 1))]
        <> "\n 1111 tumurun [ > 3555 | 5555 > 1111 | 1111 ]"
        )
        [["gb-t-tm-kp-1-1111-a", "gb-t-tm-kp-1-1111-b"]]

eventText :: (a, b, c) -> c
eventText (_, _, c) = c

mkBlocks :: [(Text, Text, Maybe (Text, Text))] -> Text
mkBlocks = Text.unlines . map mkBlock

mkBlock :: (Text, Text, Maybe (Text, Text)) -> Text
mkBlock (balungan, name, mbPitches) = Text.unwords $
    balungan : name : case mbPitches of
        Nothing -> []
        Just (p1, p2) ->
            [ "["
            , ">", pitches p1, "|", pitches p1
            , ">", pitches p2, "|", pitches p2
            , "]"
            ]
    where pitches = mconcat . replicate 4

type Track = (Text, [Event])
type Event = (TrackTime, TrackTime, Text)

-- | The section blocks' tracks laid out by the score, see
-- 'Toplevel_test.flatten', and the tracks of each instrument block.
extractBlocks
    :: ( JScore.ConvertedBlock, [JScore.ConvertedBlock]
       , [JScore.ConvertedBlock]
       )
    -> ([Track], [[Track]])
extractBlocks (score, sections, blocks) =
    (Toplevel_test.flatten score sections, map eBlock blocks)
    where
    eBlock = map (eTrack . fst) . Toplevel.cblockTracks
    eTrack track =
        (Convert.trackTitle track, map eEvent (Convert.trackEvents track))
    eEvent e = (Event.start e, Event.duration e, Event.text e)

convertSource :: Text
    -> Either Text
        ( JScore.ConvertedBlock, [JScore.ConvertedBlock]
        , [JScore.ConvertedBlock]
        )
convertSource code =
    first (Text.intercalate "; ") $
    -- Peking has its own test in Toplevel_test.
    JScore.convertScore
        (config [Toplevel.Balungan, Toplevel.Gong, Toplevel.Kenong]) "fn" code
    =<< first (:[]) (Parse.parseScore code)

-- | Only include the given toplevel instruments.
config :: [Toplevel.Instrument] -> JScore.Config
config insts =
    JScore.defaultConfig { JScore.configToplevelInstruments = insts }

test_integrate_rename :: Test
test_integrate_rename = do
    let run state balungan = Ui.exec state . JScore.integrate (config []) "fn"
            . (scoreMeta T.GenderBarung balungan <>)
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
    let state = edit "gb-t-dll-kp-1" $ expectRight $ run Ui.empty "3231" dll1
    equal (firstTrack "gb-t-dll-kp-1" state) $
        Just ([(0, 0.5, "edit")], ["31"])
    -- Changing the seleh changes the name, but it's the same block, so the
    -- edit is kept.
    let renamed = expectRight $ run state "3232" dll2
    equal (extract renamed) ["gb-t-dll-kp-2", "ompak", "score -- cancel"]
    equal (firstTrack "gb-t-dll-kp-2" renamed) $
        Just ([(0, 0.5, "edit")], ["32"])

    -- Two blocks can swap names.
    let state = edit "gb-t-dll-kp-1" $ expectRight $
            run Ui.empty "3231 3232" (dll1 <> dll2)
    let swapped = expectRight $ run state "3232 3231" (dll2 <> dll1)
    equal (extract swapped)
        ["gb-t-dll-kp-1", "gb-t-dll-kp-2", "ompak", "score -- cancel"]
    equal (firstTrack "gb-t-dll-kp-2" swapped) $
        Just ([(0, 0.5, "edit")], ["32"])
    -- The repeated 5 damps it halfway.
    equal (firstTrack "gb-t-dll-kp-1" swapped) $
        Just ([(0.5, 0.25, "")], ["31"])

    -- Changing the section changes the key but not the name, so the block
    -- with the name is adopted, and keeps the edit.
    let state = edit "gb-t-dll-kp-1" $ expectRight $
            run Ui.empty "3231" dll1
    let adopted = expectRight $ run state "3231" ("%section = ngelik\n" <> dll1)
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
    equal (firstTrack "gb-t-dll-kp-1" (expectRight (run oldKey "3231" dll1))) $
        Just ([(0, 0.5, "edit")], ["31"])

test_buko :: Test
test_buko = do
    -- A buko has its own length, and the bukos of different instruments end
    -- at the same time, where the gatras start.
    let source = scoreMeta T.GenderBarung "3231" <>
            ".... buko [ > 5555 | 5555 | 5555 | 5555 ]\n\
            \3231 [ > 5555 | 5555 > 1111 | 1111 ]\n\
            \%instrument = gender-panerus\n\
            \.... buko [ > 12121212 | 12121212 ]\n\
            \3231 [ > 21212121 | 21212121 ]\n"
        f = fmap extract . convertSource
        extract converted@(_, _, blocks) =
            ( [ (title, map (\(s, d, _) -> (s, d)) events)
              | (title, events) <- fst (extractBlocks converted)
              , title `elem` [">gb", ">gp"]
              ]
            , map (.cblockDuration) blocks
            )
    rightEqual (f source)
        ( [(">gb", [(0, 8), (8, 4)]), (">gp", [(4, 4), (8, 4)])]
        , [8, 4, 4, 4]
        )
    -- The buko's ruler is as long as the buko.
    let rulerEnds = UiTest.eval Ui.empty $ do
            _ <- either (Ui.throw . Text.unlines) pure
                =<< JScore.integrate (config []) "fn" source
            blockIds <- Ui.allBlockIds
            mapM (\b -> (Id.identName b,) <$> Ui.blockRulerEnd b) blockIds
    equal
        [ (name, end)
        | (name, end) <- rulerEnds, "-buko" `Text.isSuffixOf` name
        ]
        [("gb-t-buko", 8), ("gp-t-buko", 4)]

test_laras :: Test
test_laras = do
    -- Parts in different laras are converted to the first one, so their
    -- balungan agrees.
    let source =
            "%irama = tanggung\n%laras = slendro-manyura\n\
            \balungan [ >ompak 3231 ]\n%section = ompak\n\
            \%instrument = gender-barung\n\
            \3231 [ > 5555 | 5555 > 1111 | 1111 ]\n\
            \%laras = pelog-barang\n%instrument = gender-panerus\n\
            \3237 [ > 27272727 | 27272727 ]\n"
        f toLaras = bimap (Text.intercalate "; ") balungan $
            JScore.convertScore
                ((config [Toplevel.Balungan]) { JScore.configLaras = toLaras })
                "fn" source $
            expectRight (Parse.parseScore source)
        balungan =
            maybe [] (map eventText) . lookup ">balungan" . fst . extractBlocks
    rightEqual (f Nothing) ["33", "32", "33", "31"]
    -- Or the given one.
    rightEqual (f (Just T.PelogBarang)) ["33", "32", "33", "27"]
    leftLike (f (Just T.SlendroNem))
        "no conversion from slendro-manyura to slendro-nem"

test_gongKenong :: Test
test_gongKenong = do
    let f balungan = fmap (extract . extractBlocks) . convertSource
            . (scoreMeta T.GenderBarung balungan <>)
        extract = filter ((`elem` [">gong", ">kenong"]) . fst) . fst
    -- Kenong is pitched in octave 3, and also plays on gong.  Gong is just an
    -- O.
    rightEqual (f "2126^ '3532)" "2126^ [ > 5555 | 5555 > 1111 | 1111 ]\n\
            \3532) [ > 5555 | 5555 > 2222 | 2222 ]\n")
        [ (">gong", [(8, 0, "O")])
        , (">kenong", [(4, 4, "36"), (8, 0, "32")])
        ]
    -- A rest plays the previous pitch.  Kenong lasts until the end.
    rightEqual (f "33.^." "33.^. [ > 3333 | 3333 > 1111 | 1111 ]\n")
        [(">kenong", [(3, 1, "33")])]
    -- No marks, no tracks.
    rightEqual (f "2126" "2126 [ > 5555 | 5555 > 1111 | 1111 ]\n") []
