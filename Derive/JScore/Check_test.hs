-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Check_test where
import qualified Data.Text as Text

import qualified Util.Logger as Logger
import qualified Util.Test.Testing as Testing
import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import           Derive.JScore.T (Pitch(..), PitchClass(..))

import           Global
import           Util.Test.Global


-- Make sure there is a valid Meta.
scoreMeta :: Text
scoreMeta =
    "%irama = lancar\n\
    \%laras = slendro-manyura\n\
    \%instrument = gender-barung\n"

test_formatScore :: Test
test_formatScore = do
    let f extract score = fmap (eBlock extract) $ formatScore $
            scoreMeta <> score
    let eNotes = mconcatMap (pretty . T.mapNote T.notePitch)
    -- normalizeHands
    rightEqual (f (map eNotes . T.blockTracks) "1235 [ > 1235 > .5.3.2.1 ]")
        [["01.02.03.05.", ".05.03.02.01"]]
    -- 4x difference needs 3 rests after each note.
    rightEqual
        (f (map eNotes . T.blockTracks)
            "1235 [ > 2222 > 1111111111111111 ]")
        [["02...02...02...02...", Text.replicate 16 "01"]]
    rightEqual
        (f (map eNotes . T.blockTracks)
            "1235 [ > 2222222222222222 > 1111 ]")
        [[Text.replicate 16 "02", "01...01...01...01..."]]
    leftLike (f id "1235 [ > 3333 > 1111 | 2222 ]")
        "left hand with no right hand"
    leftLike (f id "1235 [ > 1235 > 12345 ]") "not a power of 2: 5"
    -- checkRange
    leftLike (f id "%instrument = gender-panerus\n1235 [ > ,1656 ]")
        "out of range for GenderPanerus: -25"
    leftLike (f id "%instrument = gender-panerus\n1235 [ > '1353 ]")
        "out of range for GenderPanerus: 15"
    leftLike
        (f id "%instrument = gender-panerus\n%laras = pelog-lima\n\
            \1235 [ > 1234 ]")
        "GenderPanerus doesn't have 4"
    leftLike
        (f id "%instrument = gender-panerus\n%laras = pelog-lima\n\
            \1235 [ > 1271 ]")
        "PelogLima doesn't have 7"
    -- checkHands
    rightEqual (f (const ()) "1235 [ > 2222 > .1.1.1.1 ]") ([()])
    leftLike (f (const ()) "1235 [ > 2212 > 1.1.1.1. ]") "left hand >= right"
    -- unwrapTracks
    rightEqual (f (length . T.blockTracks)
            "1235 [\n    > 5555\n    > 1111\n    > 5555\n    > 1111\n]")
        [2]
    leftLike (f id "1235 [\n    > 55 | 55\n    > 11  | 11\n]")
        "barlines don't line up"
    leftLike
        (f id "1235 [\n    > 12 | 35\n    > 12 | 35\n\
            \    > 12 | 35\n    > 12  | 35\n]")
        "barlines don't line up"
    -- resolveGatra
    let half = "%instrument = gender-panerus\n%irama = wiled\n"
        b pc = T.Balungan (Just (Pitch 0 pc)) Nothing
    rightEqual (f T.blockGatra (half <> ".3.2 [ > 1 ]"))
        [T.Gatra2 (b P3) (b P2)]
    leftLike (f T.blockGatra (half <> "6532 [ > 1 ]")) "half gatra should have"

test_normalizeName :: Test
test_normalizeName = do
    let f score = fmap (eBlock T.blockNames) $ formatScore $ scoreMeta <> score
    rightEqual (f "1235 kk [ > 1235 ]") [["kutuk-kuning"]]
    leftLike (f "1235 zz [ > 1235 ]") "unknown name"
    leftLike (f "1235 kk kp gb [ > 5555 > 1111 ]") "multiple chords"
    leftLike (f "1235 kk gb [ > 5555 > 1111 ]")
        "explicit Gembyang, but inferred Kempyung"
    leftLike (f "1235 kk gb [ > 3333 > 1111 ]")
        "explicit Gembyang, but inferred none"

eBlock :: (block -> a) -> [T.Toplevel block] -> [a]
eBlock f = mapMaybe $ \case
    T.BlockDefinition b -> Just $ f b
    _ -> Nothing

formatScore :: Text -> Either Text [T.Toplevel Check.Block]
formatScore source = case Parse.parseScore source of
    Left err -> Left err
    Right score
        | null errs -> Right $ map snd toplevels
        | otherwise -> Left $ Text.unwords $ map (T.showError "fn" source) errs
        where
        (T.Score toplevels, errs) = Logger.runId $ Check.forFormat score

test_infer_octave :: Test
test_infer_octave = do
    let f = Check.inferOctave
    let p = T.ParsedPitch
    equal (f (1, Just P1) (p 0 P2)) (Pitch 1 P2)
    equal (f (1, Just P1) (p 0 P7)) (Pitch 0 P7)
    -- First ' forces upward motion.
    equal (f (1, Just P1) (p 1 P2)) (Pitch 1 P2)
    equal (f (1, Just P1) (p 1 P7)) (Pitch 1 P7)
    -- Additional 's add octaves.
    equal (f (1, Just P1) (p 2 P2)) (Pitch 2 P2)
    -- Same for ,
    equal (f (1, Just P1) (p (-1) P2)) (Pitch 0 P2)
    equal (f (1, Just P1) (p (-1) P7)) (Pitch 0 P7)
    equal (f (1, Just P1) (p (-2) P2)) (Pitch (-1) P2)

test_resolve_pitch :: Test
test_resolve_pitch = do
    let f = fmap (map extract) . resolveTokens T.Dadi
        extract = T.notePitch . snd
    rightEqual (f "1471")
        [Pitch 3 P1, Pitch 3 P4, Pitch 3 P7, Pitch 4 P1]
    rightEqual (f "11") [Pitch 3 P1, Pitch 3 P1]
    rightEqual (f "147,1") [Pitch 3 P1, Pitch 3 P4, Pitch 3 P7, Pitch 3 P1]

test_resolve_duration_bias_start :: Test
test_resolve_duration_bias_start = do
    let f = fmap (map extract) . resolveTokens T.Dadi
        extract (t, n) = (t, T.noteDuration n)
    -- With < 8 slots, every slot is a beat, so it's the same as BiasEnd.
    rightEqual (f "1234") [(1/4, 1/4), (2/4, 1/4), (3/4, 1/4), (4/4, 0)]
    -- Otherwise even slots are beats, and are placed on the end of the beat.
    rightEqual (f ".1.2.3.4")
        [(3/8, 1/4), (5/8, 1/4), (7/8, 1/4), (9/8, 0)]
    rightEqual (f "1.2.3.4.")
        [(2/8, 1/4), (4/8, 1/4), (6/8, 1/4), (8/8, 1/8)]
    rightEqual (f "1") [(1, 0)]
    rightEqual (f "1 | 23") [(1, 1/2), (1+1/2, 1/2), (2, 0)]
    rightEqual (f "12..") [(1/4, 1/4), (2/4, 2/4)]
    rightEqual (f "12_.") [(1/4, 1/4), (2/4, 1/4)]
    rightEqual (f "1_.2") [(1/4, 1/4), (4/4, 0)]

test_resolve_duration_bias_end :: Test
test_resolve_duration_bias_end = do
    let f = fmap (map extract) . resolveTokens T.Wiled
        extract (t, n) = (t, T.noteDuration n)
    rightEqual (f "1234") [(1/4, 1/4), (2/4, 1/4), (3/4, 1/4), (4/4, 0)]
    rightEqual (f ".1.2.3.4") [(1/4, 1/4), (2/4, 1/4), (3/4, 1/4), (4/4, 0)]
    rightEqual (f "1.2.3.4.")
        [(1/8, 1/4), (3/8, 1/4), (5/8, 1/4), (7/8, 1/8)]
    rightEqual (f "1") [(1, 0)]
    rightEqual (f "1 | 23") [(1, 1/2), (1+1/2, 1/2), (2, 0)]
    rightEqual (f "12..") [(1/4, 1/4), (2/4, 2/4)]
    rightEqual (f "12_.") [(1/4, 1/4), (2/4, 1/4)]
    rightEqual (f "1_.2") [(1/4, 1/4), (4/4, 0)]

test_infer_rests :: Test
test_infer_rests = do
    let f irama = fmap (map extract) . resolveTokens irama
        extract (t, n) = (t * 8, T.noteDuration n * 8)
    {-
        Beats are on 2 4 6 8.  BiasStart puts beats on the even slots:

        0  1  2  3  4    1
           2. 12 6. 56 | 3 5 3 5

        BiasEnd puts them on the odd ones:

        0  1  2  3  4    1
          .2 .1 26 .5 | 63.5.3.5
    -}
    let expected =
            [ (2, 2), (4, 1), (5, 1), (6, 2), (8, 1), (9, 1)
            , (10, 2), (12, 2), (14, 2), (16, 0)
            ]
    rightEqual (f T.Dadi "2 126 56 | 3 5 3 5") expected
    rightEqual (f T.Dadi "2. 12 6. 56 | 3 5 3 5") expected
    rightEqual (f T.Wiled ".2 .1 26 .5 | 63.5.3.5") expected
    rightEqual (f T.Wiled "2 126 5 | 63 5 3 5") expected

    -- Inferred rests go after odd groups for BiasStart.
    -- BiasStart beats are 1 2 5 5, and the 6 is past the end of the bar.
    rightEqual (f T.Dadi "1 235 56")
        [(2, 2), (4, 1), (5, 1), (6, 2), (8, 1), (9, 0)]
    equal (f T.Dadi "1 235 56") (f T.Dadi "1.235.56")
    -- And before them for BiasEnd, so the format output parses back.
    equal (f T.Wiled " .21612.") (f T.Wiled "..21612.")
    equal (f T.Wiled "6. 53.3.") (f T.Wiled "6..53.3.")
    equal (f T.Wiled "1 235 56") (f T.Wiled ".1.23556")

    -- This is .235, even though it looks misleading.
    -- The problem is rests are only inferred when it's not already a power of
    -- 2.
    rightEqual (const () <$> f T.Dadi ". 235") ()
    rightEqual (const () <$> f T.Dadi "12345 6") ()

err :: Int -> Text -> T.Error
err pos = T.err (T.Pos pos)

parseTokens :: Text -> [T.ParsedToken]
parseTokens = Testing.expectRight . fmap T.trackTokens
    . Parse.parseText . ("> "<>)

-- | Gender barung is BiasStart in Dadi and BiasEnd in Wiled.  Both are
-- written 4 bars / gatra, so this gets back to 1 gatra = 1t.
resolveTokens :: T.Irama -> Text
    -> Either [T.Error] [(T.Time, T.Note Pitch T.Time)]
resolveTokens mIrama source
    | null errs = Right $ concat $ Check.resolveTokens meta [tokens]
    | otherwise = Left errs
    where
    (tokens, errs) = Logger.runId $
        Check.checkTokens (Check.metaBias meta) (parseTokens source)
    meta = Check.Meta
        { mLaras = T.SlendroManyura
        , mIrama
        , mInstrument = T.GenderBarung
        }
