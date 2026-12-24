-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Check_test where
import qualified Data.Text as Text

import qualified Util.Logger as Logger
import qualified Util.Num as Num
import qualified Util.Test.Testing as Testing
import qualified Util.Texts as Texts

import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import           Derive.JScore.T (Pitch(..), PitchClass(..))

import           Global
import           Util.Test.Global


test_checkTracks :: Test
test_checkTracks = do
    let f = fmap (map (mconcatMap (pretty . T.mapNote T.notePitch)))
            . runCheckTracks T.GenderBarung
    -- normalizeBarlines makes every bar 8 slots.
    rightEqual (f "1235 [ > 1235 > .5.3.2.1 ]") ["1.2.3.5.", ".5.3.2.1"]
    -- Only 4 or 8 slots are allowed.
    leftLike (f "1235 [ > 2222 > 1111111111111111 ]")
        "bar should have 4 or 8 slots: 16"
    leftLike (f "1235 [ > 1235 > 12 ]") "bar should have 4 or 8 slots: 2"
    leftLike (f "1235 [ > 1235 > 12345 ]") "bar should have 4 or 8 slots: 5"
    -- checkHands
    rightEqual (const () <$> f "1235 [ > 2222 > .1.1.1.1 ]") ()
    leftLike (f "1235 [ > 2212 > 1.1.1.1. ]") "left hand >= right"

test_inferGambang :: Test
test_inferGambang = do
    let f = fmap (map (map (stripNote . pretty)))
            . runCheckTracks T.Gambang
        stripNote = Texts.dropPrefix "Note " . Texts.dropSuffix " ()"
    rightEqual (f "1235 [ > 11112/355 ]")
        [ [p 11, p 11, p 11, p 11, p 12 <> "/", ".", p 15, p 15]
        , ["1", "1", "1", "1", "2", "3", "5", "5"]
        ]

test_unwrapTracks :: Test
test_unwrapTracks = do
    let f = runCheck . Check.unwrapTracks . parsedTracks . parseBlock
    rightEqual (length <$> f "1235 [\n > 5555\n > 1111\n > 5555\n > 1111\n]") 2
    leftLike (f "1235 [\n    > 55 | 55\n    > 11  | 11\n]")
        "barlines don't line up"
    leftLike
        (f "1235 [\n    > 12 | 35\n    > 12 | 35\n\
            \    > 12 | 35\n    > 12  | 35\n]")
        "barlines don't line up"

test_checkLength :: Test
test_checkLength = do
    -- Lancar is 1 bar per gatra, but a buko can be longer.
    let f source = runCheck $ Check.checkLength
            (mkMeta T.GenderBarung T.Lancar) T.fakePos
            (block { T.blockTracks = map T.trackTokens (parsedTracks block) })
            where block = parseBlock source
    rightEqual (f "1235 [ > 1111 ]") ()
    leftLike (f "1235 [ > 1111 | 1111 | 1111 ]")
        "expected 1 bars for gender-barung in lancar but got [3]"
    rightEqual (f "1235 buko [ > 1111 | 1111 | 1111 ]") ()

test_checkRange :: Test
test_checkRange = do
    let f = runCheck . Check.checkRange T.GenderPanerus . (:[]) . tokens
    rightEqual (f "1235") ()
    leftLike (f ",1656") $ "out of range for GenderPanerus: " <> p (-25)
    leftLike (f "'1353") $ "out of range for GenderPanerus: " <> p 15

test_checkPitch :: Test
test_checkPitch = do
    let f = runCheck . Check.checkPitch T.GenderPanerus T.PelogLima . (:[])
            . tokens
    rightEqual (f "1235") ()
    leftLike (f "1234") "gender-panerus doesn't have 4"
    leftLike (f "1271") "pelog-lima doesn't have 7"
    -- The block's gatra is also checked.
    let resolve laras = fmap (const ())
            . runCheck . Check.resolveBlock
                ((mkMeta T.GenderPanerus T.Tanggung) { Check.mLaras = laras })
            . parseBlock
    rightEqual (resolve T.PelogBarang "6756 [ > 6756 | 6756 ]") ()
    -- TODO I no longer checkGatraPitch.
    -- leftLike (resolve T.PelogBarang "6156 [ > 6756 | 6756 ]")
    --     "pelog-barang doesn't have 1"

test_balungan :: Test
test_balungan = do
    let f = checkBalungan . ("%irama = tanggung" :)
        make = (<> " [ > 5555 | 5555 > 1111 | 1111 ]")
        barung = "%instrument = gender-barung"
        ompak = "%section = ompak"
        ngelik = "%section = ngelik"
        balungan = "balungan [ >buko ...1 >ompak 1235 2356 >ngelik 5321 ]"
    rightEqual (f [balungan, barung, ompak, make "1235", make "2356"]) ()
    leftLike (f [balungan, barung, ngelik, make "5323"])
        "ngelik: 5321 /= 5323"
    leftLike
        (f [balungan, barung, ompak, make "1235", make "2356", make "5321"])
        "ompak: extra gatras"

test_balunganIrama :: Test
test_balunganIrama = do
    let f = checkBalungan
        barung = "%instrument = gender-barung"
        ompak = "%section = ompak"
        ngelik = "%section = ngelik"
        lancar block = ["%irama = lancar", block <> " [ > 5555 > 1111 ]"]
        tanggung block =
            ["%irama = tanggung", block <> " [ > 5555 | 5555 > 1111 | 1111 ]"]
        balungan = "balungan [ >ompak 1235 2356 >ngelik 5321 ]"
    -- Each irama is written from the beginning of the section.
    rightEqual
        (f $ [balungan, barung, ompak] ++ lancar "1235" ++ tanggung "1235"
            ++ tanggung "2356" ++ [ngelik] ++ tanggung "5321")
        ()
    leftLike (f $ [balungan, barung, ompak] ++ lancar "1235" ++ tanggung "2356")
        "ompak: 1235 /= 2356"

test_checkBalungan :: Test
test_checkBalungan = do
    let f = fmap (const ()) . runCheck . Check.getBalungan
            . Testing.expectRight . Parse.parseScore . Text.unlines
    rightEqual (f ["balungan [ >ompak 1235 ]"]) ()
    leftLike (f ["balungan [ >ompak 1235 ]", "balungan [ >ngelik 5321 ]"])
        "only one balungan allowed"

-- | Run 'Check.forIntegrate' and return any errors.
checkBalungan :: [Text] -> Either Text ()
checkBalungan lines
    | null errs = Right ()
    | otherwise = Left $ Text.unlines errs
    where
    (_, errs) = forIntegrate $
        Text.unlines ("%laras = slendro-manyura" : lines)

test_normalizeName :: Test
test_normalizeName = do
    let f source = fmap T.blockNames $ runCheck $ do
            tracks <- checkTracks T.GenderBarung
                (map T.trackTokens (parsedTracks block))
            Check.normalizeBlockName (mkMeta T.GenderBarung T.Lancar)
                T.fakePos (block { T.blockTracks = tracks })
            where block = parseBlock source
    rightEqual (f "1235 kk [ > 1235 ]") ["kutuk-kuning"]
    leftLike (f "1235 zz [ > 1235 ]") "unknown name"
    leftLike (f "1235 kk kp gb [ > 5555 > 1111 ]") "multiple chords"
    leftLike (f "1235 kk gb [ > 5555 > 1111 ]")
        "explicit Gembyang, but inferred Kempyung"
    leftLike (f "1235 kk gb [ > 3333 > 1111 ]")
        "explicit Gembyang, but inferred none"

test_inferChord :: Test
test_inferChord = do
    let f source = fmap (\b -> (b.blockChord, b.blockFinal)) $ runCheck $ do
            tracks <- checkTracks T.GenderBarung
                (map T.trackTokens (parsedTracks block))
            Check.normalizeBlockName (mkMeta T.GenderBarung T.Lancar)
                T.fakePos (block { T.blockTracks = tracks })
            where block = parseBlock source
    rightEqual (f "1235 [ > 1235 ]") (Nothing, Just (T.Pitch 0 T.P5))
    rightEqual (f "1235 [ > 2235 > 1111 ]")
        (Just T.Kempyung, Just (T.Pitch 0 T.P1))
    rightEqual (f "1235 [ > 2235 > 111. ]")
        (Nothing, Just (T.Pitch 0 T.P5))

-- * util

-- | Return the value, or the messages if the check warned.
runCheck :: Check.CheckM a -> Either Text a
runCheck check = case Logger.runId check of
    (a, []) -> Right a
    (_, errs) -> Left $ Text.intercalate "; " [msg | T.Error _ msg <- errs]

mkMeta :: T.Instrument -> T.Irama -> Check.Meta
mkMeta mInstrument mIrama = Check.Meta
    { mLaras = T.SlendroManyura
    , mIrama
    , mInstrument
    , mSection = ""
    }

-- | Parse a single block.
parseBlock :: Text -> T.ParsedBlock
parseBlock source = case Testing.expectRight (Parse.parseScore source) of
    T.Score [(_, T.BlockDefinition block)] -> block
    score -> error $ "expected one block: " <> show score

parsedTracks :: T.ParsedBlock -> [T.Track T.ParsedToken]
parsedTracks = maybe [] (\(T.Tracks tracks) -> tracks) . T.blockTracks

-- | Run 'Check.checkTracks' on a single block.
runCheckTracks :: T.Instrument -> Text -> Either Text [[Check.Token]]
runCheckTracks inst =
    runCheck . Check.checkTracks (makeMeta inst) . map T.trackTokens
    . parsedTracks . parseBlock

checkTracks :: T.Instrument -> [[T.ParsedToken]] -> Check.CheckM [[Check.Token]]
checkTracks inst = Check.checkTracks (makeMeta inst)

makeMeta :: T.Instrument -> Check.Meta
makeMeta mInstrument = Check.Meta
    { mLaras = T.SlendroManyura
    , mIrama = T.Tanggung
    , mInstrument
    , mSection = ""
    }

-- | Single track of tokens, with pitches resolved.
tokens :: Text -> [Check.Token]
tokens = Testing.expectRight . runCheck . Check.checkTokens Check.BiasEnd
    . parseTokens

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
    rightEqual (f "1.1.") [Pitch 3 P1, Pitch 3 P1]
    rightEqual (f "147,1") [Pitch 3 P1, Pitch 3 P4, Pitch 3 P7, Pitch 3 P1]

test_resolve_duration_bias_start :: Test
test_resolve_duration_bias_start = do
    let f = fmap (map extract) . resolveTokens T.Dadi
        extract (t, n) = (t, T.noteDuration n)
    -- 4 slots are doubled to 8, each note followed by a rest.
    rightEqual (f "1234") [(1/4, 1/4), (2/4, 1/4), (3/4, 1/4), (4/4, 0)]
    -- Even slots are beats, and are placed on the end of the beat.
    rightEqual (f ".1.2.3.4") [(3/8, 1/4), (5/8, 1/4), (7/8, 1/4), (9/8, 0)]
    -- Either slot of the last beat has 0 duration.
    rightEqual (f "1.2.3.4.") [(2/8, 1/4), (4/8, 1/4), (6/8, 1/4), (8/8, 0)]
    rightEqual (f "1.2.3.45") [(2/8, 1/4), (4/8, 1/4), (6/8, 1/4), (8/8, 1/8),
        (9/8, 0)]
    -- Otherwise, the end of the block is where the next bar's first slot
    -- would be.
    rightEqual (f "5...6...") [(2/8, 4/8), (6/8, 4/8)]
    rightEqual (f "1...") [(1/4, 1)]
    rightEqual (f "1... | 2.3.") [(1/4, 1), (1+1/4, 1/2), (1+3/4, 1/2)]
    rightEqual (f "12..") [(1/4, 1/4), (2/4, 3/4)]
    rightEqual (f "123.") [(1/4, 1/4), (2/4, 1/4), (3/4, 1/2)]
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
    rightEqual (f "...1") [(1, 0)]
    rightEqual (f "...1 | .2.3") [(1, 1/2), (1+1/2, 1/2), (2, 0)]
    rightEqual (f "12..") [(1/4, 1/4), (2/4, 2/4)]
    rightEqual (f "12_.") [(1/4, 1/4), (2/4, 1/4)]
    rightEqual (f "1_.2") [(1/4, 1/4), (4/4, 0)]

test_resolve_duration_damp_repeats :: Test
test_resolve_duration_damp_repeats = do
    let f irama = fmap (map extract) . resolveTokens irama
        extract (t, n) = (t * 8, T.noteDuration n * 8)
    -- A note followed by the same pitch is damped halfway to it.
    rightEqual (f T.Dadi "5.5.") [(2, 2), (6, 4)]
    rightEqual (f T.Dadi "55..") [(2, 1), (4, 6)]
    -- Different pitches still sustain.
    rightEqual (f T.Dadi "5.6.") [(2, 4), (6, 4)]
    rightEqual (f T.Wiled ".53.3.21") [(2, 1), (3, 1), (5, 2), (7, 1), (8, 0)]
    rightEqual (f T.Dadi "5..5") [(2, 3), (8, 0)]
    -- A non-sustaining rest still damps first.
    rightEqual (f T.Dadi "5_.5") [(2, 2), (8, 0)]
    -- Also across a barline.
    rightEqual (f T.Dadi "1235 | .561")
        [(2, 2), (4, 2), (6, 2), (8, 2), (12, 2), (14, 2), (16, 0)]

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
    -- The first 5 is damped by the rest before the second.
    rightEqual (f T.Dadi "1 235 56")
        [(2, 2), (4, 1), (5, 1), (6, 1), (8, 1), (9, 0)]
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

test_resolve_duration_damp_neighbor :: Test
test_resolve_duration_damp_neighbor = do
    let f laras rights lefts = fmap (map (map extract)) $
            resolveTracks laras T.Dadi [rights, lefts]
        extract (t, n) = (t * 8, T.noteDuration n * 8)
        lh laras rights lefts = last <$> f laras rights lefts
        rh laras rights lefts = head <$> f laras rights lefts
        slendro = T.SlendroManyura
    -- The lh 2 sustains until the rh 3 one step above it.
    rightEqual (lh slendro "..3." "2...") [(2, 4)]
    -- Or the same pitch.
    rightEqual (lh slendro "..2." "2...") [(2, 4)]
    -- Not a step.
    rightEqual (lh slendro "..5." "2...") [(2, 8)]
    rightEqual (lh slendro "..1." "2...") [(2, 8)]
    -- Only the next rh note counts.
    rightEqual (lh slendro "..13" "2...") [(2, 8)]

    -- The rh is damped by the lh one step below, or the same pitch.
    rightEqual (rh slendro "2..." "..1.") [(2, 4)]
    rightEqual (rh slendro "2..." "..2.") [(2, 4)]
    rightEqual (rh slendro "2..." "..3.") [(2, 8)]

    -- The step depends on laras: above 6 is 7 in pelog barang, so 1 is out
    -- of range.  In pelog nem it's 1, and 7 is outside the pathet but still
    -- in range.
    rightEqual (lh T.PelogBarang "..7." "6...") [(2, 4)]
    rightEqual (lh T.PelogBarang "..'1." "6...") [(2, 8)]
    rightEqual (lh T.PelogNem "..'1." "6...") [(2, 4)]
    rightEqual (lh T.PelogNem "..7." "6...") [(2, 4)]

test_resolveDuration_zeroDur :: Test
test_resolveDuration_zeroDur = do
    let f = first (map extractBlock . fst) . forIntegrate
        extractBlock = (.blockTracks) . snd
        header = "%laras = slendro-manyura\n\
            \%irama = tanggung\n\
            \%instrument = gender-barung\n"
    let (blocks, warns) = f $ header <>
            ".... buko [\n\
            \    > 5555 | 6666 | 5 5 5 53\n\
            \    > 1111 | 2222 | 1 1 1 1\n\
            \]\n\
            \3231 [\n\
            \    > 5653 | .6.56 5\n\
            \    > .12_ | 6 2 321\n\
            \]\n"
    equal warns []
    let startDurs = map (map (second (.noteDuration)) . concat) blocks
    -- Final buko notes are zero dur, as are final 3231 notes.
    equal (map (filter ((== 0) . snd)) startDurs)
        [ [(6 + 1 / 4, 0), (6, 0)]
        , [(4, 0), (4, 0)]
        ]

err :: Int -> Text -> T.Error
err pos = T.err (T.Pos pos)

p :: Int -> Text
p n =
    pretty $ T.Pitch oct $ fromMaybe (error $ "no pitch: " <> show (oct, pc)) $
        Num.toEnum (abs pc - 1)
    where
    (oct, pc) = n `quotRem` 10

parseTokens :: Text -> [T.ParsedToken]
parseTokens = Testing.expectRight . fmap T.trackTokens
    . Parse.parseText . ("> "<>)

-- | Gender barung is BiasStart in Dadi and BiasEnd in Wiled.  Both are
-- written 4 bars / gatra, so this gets back to 1 gatra = 1t.
resolveTokens :: T.Irama -> Text
    -> Either [T.Error] [(T.Time, T.Note Pitch T.Time)]
resolveTokens irama = fmap concat . resolveTracks T.SlendroManyura irama . (:[])

-- | Like 'resolveTokens', but for multiple tracks, e.g. [rights, lefts].
resolveTracks :: T.Laras -> T.Irama -> [Text]
    -> Either [T.Error] [[(T.Time, T.Note Pitch T.Time)]]
resolveTracks mLaras mIrama sources
    | null errs = Right $ Check.resolveTokens meta tracks
    | otherwise = Left errs
    where
    (tracks, errs) = Logger.runId $
        mapM (Check.checkTokens (Check.metaBias meta) . parseTokens) sources
    meta = Check.Meta
        { mLaras
        , mIrama
        , mInstrument = T.GenderBarung
        , mSection = ""
        }

forIntegrate :: Text
    -> ( ( [(Check.Meta, T.Block T.Pitch [[Check.Event]])]
         , Maybe (T.Balungan T.Pitch)
         )
      , [Text]
      )
forIntegrate code = case Parse.parseScore code of
    Left err -> error (untxt err)
    Right score -> fmap (map showError) $
        Logger.runId (Check.forIntegrate Nothing score)
    where
    showError = T.showError "fn" code
