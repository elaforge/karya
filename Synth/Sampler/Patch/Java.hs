-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Javanese gamelan instruments.
module Synth.Sampler.Patch.Java (patches) where
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text

import           System.FilePath ((</>))

import qualified Util.Lists as Lists
import qualified Util.Maps as Maps
import qualified Util.Num as Num

import qualified Cmd.Instrument.ImInst as ImInst
import qualified Derive.Args as Args
import qualified Derive.Attrs as Attrs
import qualified Derive.Call as Call
import qualified Derive.Controls as Controls
import qualified Derive.Derive as Derive
import qualified Derive.Instrument.DUtil as DUtil
import qualified Derive.Scale as Scale

import qualified Instrument.Common as Common
import qualified Perform.Im.Patch as Im.Patch
import qualified Perform.Pitch as Pitch
import qualified Synth.Lib.AUtil as AUtil
import qualified Synth.Sampler.Patch as Patch
import qualified Synth.Sampler.Patch.Lib.Bali as Lib.Bali
import qualified Synth.Sampler.Patch.Lib.Drum as Drum
import qualified Synth.Sampler.Patch.Lib.Prepare as Prepare
import qualified Synth.Sampler.Patch.Lib.Util as Util
import           Synth.Sampler.Patch.Lib.Util (Dynamic(..))
import qualified Synth.Sampler.Sample as Sample
import qualified Synth.Shared.Control as Control
import qualified Synth.Shared.Note as Note
import qualified Synth.Shared.Signal as Signal

import           Global


sampleFormat :: Util.SampleFormat
sampleFormat = Util.Wav

patches :: [Patch.Patch]
patches = map makePatch [genderPanerus, slenthem, peking, kenong]

data Instrument = Instrument
    { name :: Text
    -- | Peak level in dBFS of a note at dyn 1.  Notes at lower dyn follow
    -- the dyn law down from here.
    , level :: Util.Db
    , variations :: Variations
    , tuning :: Tuning
    , dynamicTweaks :: Map Sample.SamplePath Util.Db
    , articulations :: Set Articulation
    }

defaultLevel :: Util.Db
defaultLevel = -6

data Variations
    -- | Samples recorded in standard Dynamic levels.  Give how many samples
    -- at each level, and the average peak level in dBFS of the open samples
    -- at each level.
    = FixedDyns VariationsOf Peaks
    | VarDyns VarDyns

-- | How many variation samples are available on each axis.
type VariationsOf = Articulation -> (Pitch, Util.Dynamic) -> Util.Variation

-- | Average peak level in dBFS of the open samples for each pitch and
-- Dynamic, or Nothing if they weren't measured.
type Peaks = Pitch -> Util.Dynamic -> Maybe Util.Db

-- | Peaks measured for each pitch, given in order PP MP MF FF.  Generated
-- with 'sox $fname -n stat', averaging the dB of 'Maximum amplitude' of the
-- variations.
makePeaks :: [(Pitch, [Util.Db])] -> Peaks
makePeaks pitchDbs = \pitch dyn -> Map.lookup (pitch, dyn) peaks
    where
    peaks = Map.fromList
        [ ((pitch, dyn), db)
        | (pitch, dbs) <- pitchDbs, (dyn, db) <- zip Util.enumAll dbs
        ]

-- TODO convert from Dyn to Db
type VarDyns = Map Pitch (Map Articulation (Map Util.Dyn [Sample.SamplePath]))

-- | Each sample's peak level in dBFS, which should be negative, where 0 is
-- full volume.  Via 'normalize --no-adjust *', pick 'peak' numbers.
makeVarDyns :: [(Pitch, [(Articulation, [Util.Db])])] -> VarDyns
makeVarDyns pitchArtDbs = Map.fromList
    [ (pitch, Map.fromList [(art, make pitch art dbs) | (art, dbs) <- arts])
    | (pitch, arts) <- pitchArtDbs
    ]
    where
    make pitch art dbs = Maps.multimap $ zip (map AUtil.dbToDyn dbs)
        (map (unparseFilenameVarDyn pitch art) [1 .. length dbs])

type Tuning = Map Pitch Pitch.NoteNumber

genderPanerus :: Instrument
genderPanerus = Instrument
    { name = "gender-panerus"
    -- Lower, since samples vary from the average, and notes ring together.
    , level = -12
    , variations = FixedDyns variationsOf peaks
    , tuning = Map.fromList $ zip (filter (not . is4) [Pitch 2 P6 ..])
        [ 58.68 -- 26
        , 60.13 -- 27
        , 62.18 -- 31 TODO approx, no resonator
        , 63.65 -- 32
        , 65    -- 33
        , 69.05 -- 35
        , 70.5  -- 36
        , 72.14 -- 37
        , 74.25 -- 41 TODO approx
        , 75.68 -- 42
        , 77    -- 43
        , 81.03 -- 45
        , 82.48 -- 46
        , 84.14 -- 47
        , 86.4  -- 51 TODO approx
        , 87.7  -- 52
        , 88.98 -- 53
        ]
    , dynamicTweaks = Map.fromList
        [ ("open/26-mf-v4.wav", -2)
        , ("open/27-mf-v2.wav", 2)
        , ("open/27-mp-v2.wav", 3)
        , ("open/27-pp-v1.wav", 5)
        , ("open/27-pp-v2.wav", 7)
        , ("open/33-mf-v3.wav", -1)
        , ("open/33-pp-v3.wav", -3)
        , ("open/35-ff-v4.wav", -3)
        , ("open/35-mp-v3.wav", 2)
        , ("open/35-mp-v4.wav", 4)
        , ("open/35-pp-v3.wav", -2)
        , ("open/37-ff-v3.wav", -2)
        , ("open/37-ff-v4.wav", -4)
        , ("open/37-mp-v1.wav", 5)
        , ("open/41-mf-v1.wav", 2)
        , ("open/42-mp-v4.wav", -3)
        , ("open/42-mp-v5.wav", -4)
        , ("open/42-pp-v3.wav", 3)
        , ("open/45-mf-v1.wav", 3)
        , ("open/45-mf-v2.wav", 3)
        , ("open/45-mf-v3.wav", 3)
        , ("open/47-ff-v4.wav", -3)
        , ("open/51-pp-v1.wav", -4)
        , ("open/52-ff-v2.wav", 4)
        , ("open/52-mf-v6.wav", -4)
        ]
    , articulations = Set.fromList [Open, Mute]
    }
    where
    variationsOf Open = \case
        (Pitch 2 P6, MP) -> 3
        (Pitch 3 P2, MF) -> 3
        (Pitch 3 P2, FF) -> 3
        (Pitch 3 P3, MP) -> 3
        (Pitch 3 P3, MF) -> 3
        (Pitch 3 P3, FF) -> 2
        (Pitch 3 P5, MF) -> 5
        (Pitch 3 P7, MP) -> 5
        (Pitch 3 P7, MF) -> 5
        (Pitch 4 P1, MP) -> 5
        (Pitch 4 P1, MF) -> 5
        (Pitch 4 P2, PP) -> 5
        (Pitch 4 P2, MP) -> 5
        (Pitch 4 P2, MF) -> 5
        (Pitch 4 P3, MF) -> 3
        (Pitch 4 P5, MF) -> 5
        (Pitch 4 P6, MF) -> 5
        (Pitch 4 P7, PP) -> 3
        (Pitch 4 P7, MF) -> 5
        (Pitch 5 P1, MP) -> 5
        (Pitch 5 P1, MF) -> 5
        (Pitch 5 P2, MF) -> 6
        (Pitch 5 P3, MF) -> 5
        (Pitch 5 P3, FF) -> 5
        _ -> 4
    variationsOf Mute = \case
        -- TODO samples not yet edited, but should be 6 per dyn level
        _ -> 0
    variationsOf Character = const 0
    variationsOf MuteLoose = const 0
    -- The pitches are very inconsistent, so each one needs its own peaks.
    peaks = makePeaks
        [ (Pitch 2 P6, [-31.5, -25.2, -21.3, -16.6])
        , (Pitch 2 P7, [-31.2, -19.3, -13.6, -7.7])
        , (Pitch 3 P1, [-39.7, -37.7, -30.0, -19.7])
        , (Pitch 3 P2, [-27.8, -17.8, -12.4, -5.3])
        , (Pitch 3 P3, [-33.3, -22.0, -13.5, -6.4])
        , (Pitch 3 P5, [-31.0, -22.1, -13.5, -6.9])
        , (Pitch 3 P6, [-33.6, -25.1, -15.0, -7.4])
        , (Pitch 3 P7, [-32.8, -25.3, -13.0, -8.0])
        , (Pitch 4 P1, [-49.6, -38.3, -25.3, -14.4])
        , (Pitch 4 P2, [-33.2, -28.0, -21.8, -9.5])
        , (Pitch 4 P3, [-39.6, -31.7, -20.4, -8.4])
        , (Pitch 4 P5, [-41.6, -37.9, -28.7, -17.8])
        , (Pitch 4 P6, [-38.7, -35.1, -22.8, -14.8])
        , (Pitch 4 P7, [-35.8, -33.9, -25.9, -16.8])
        , (Pitch 5 P1, [-42.1, -38.8, -25.8, -17.3])
        , (Pitch 5 P2, [-38.2, -35.6, -29.1, -19.8])
        , (Pitch 5 P3, [-41.7, -36.1, -30.8, -22.6])
        ]

slenthem :: Instrument
slenthem = Instrument
    { name = "slenthem"
    , level = defaultLevel
    , variations = FixedDyns variationsOf (const peak)
    , tuning = Map.fromList $ zip (map (Pitch 2) [P1 ..])
        -- TODO copy pasted from Scale.Java
        [ 50.18 -- 21
        , 51.65 -- 22
        , 53    -- 23
        , 56    -- 24
        , 57.05 -- 25
        , 58.68 -- 26
        , 60.13 -- 27
        ]
    -- TODO: 22-ff-v[1-4].wav are distorted
    , dynamicTweaks = Map.fromList
        [ ("open/21-pp-v3.wav", -3)
        , ("open/21-ff-v4.wav", 4)
        , ("open/21-mf-v4.wav", -2)
        , ("open/22-mp-v1.wav", -3)
        , ("open/22-mp-v2.wav", -3)
        , ("open/22-pp-v3.wav", 1)
        , ("open/24-ff-v3.wav", -2)
        , ("open/24-ff-v4.wav", -3)
        , ("open/24-mf-v1.wav", 2)
        , ("open/24-mf-v2.wav", 2)
        , ("open/24-mf-v3.wav", -3)
        , ("open/24-mf-v4.wav", -3)
        , ("open/24-mp-v1.wav", -3)
        , ("open/24-pp-v2.wav", -5)
        , ("open/25-ff-v1.wav", 2)
        , ("open/25-mf-v1.wav", -3)
        , ("open/25-mf-v3.wav", -5)
        , ("open/25-mf-v3.wav", -5)
        , ("open/25-mf-v4.wav", -5)
        , ("open/25-pp-v1.wav", 2)
        , ("open/26-mp-v2.wav", 2)
        , ("open/26-ff-v4.wav", -2)
        , ("open/27-pp-v4.wav", 2)
        ]
    , articulations = Set.fromList [Open, Mute]
    }
    where
    variationsOf Open = \case
        (Pitch 2 P6, PP) -> 3
        (Pitch 2 P6, MF) -> 5
        (Pitch 2 P7, FF) -> 3
        _ -> 4
    variationsOf Mute = \case
        (Pitch 2 P5, PP) -> 5
        _ -> 6
    variationsOf Character = const 0
    variationsOf MuteLoose = const 0
    peak = Just . \case
        PP -> -25.5
        MP -> -18.5
        MF -> -9.3
        FF -> -3.3

peking :: Instrument
peking = Instrument
    { name = "peking"
    , level = defaultLevel
    , variations = FixedDyns variationsOf (const peak)
    , tuning = Map.fromList $ zip (map (Pitch 5) [P1 ..])
        -- TODO copy pasted from Scale.Java, retune from samples
        [ 86.4  -- 51
        , 87.7  -- 52
        , 88.98 -- 53
        , 80 + 12    -- 44
        , 81.03 + 12 -- 45
        , 82.48 + 12 -- 46
        , 84.14 + 12 -- 47
        ]
    , dynamicTweaks = Map.fromList
        [ ("character/56-mf-v1.wav", -6)
        , ("character/56-mf-v2.wav", -6)
        , ("character/56-mf-v3.wav", -6)
        , ("character/56-mf-v4.wav", -6)
        , ("character/56-mf-v5.wav", -6)
        ]
    , articulations = Set.fromList [Open, Mute, Character]
    }
    where
    variationsOf Open = const 4
    variationsOf Mute = \case
        (Pitch 5 P3, MF) -> 5
        _ -> 6
    variationsOf Character = \(Pitch _ p, dyn) ->
        fromMaybe 0 $ Map.lookup dyn =<< Map.lookup p byPitch
        where
        byPitch = Map.fromList $ zip [P1 ..] $ map Map.fromList
            [ [(MP, 2), (MF, 2), (FF, 2)]
            , [(MP, 1), (MF, 4)]
            , [(MF, 4)]
            , [(MP, 2), (MF, 4)]
            , [(MP, 2), (MF, 2)]
            , [(MF, 5)]
            , [(MP, 4), (MF, 4)]
            ]
    variationsOf MuteLoose = const 0
    peak = Just . \case
        PP -> -20.9
        MP -> -12.8
        MF -> -3.3
        FF -> 0

characterControl :: Control.Control
characterControl = "peking-character"

characterAttr :: Attrs.Attributes
characterAttr = Attrs.attr "character"

supportCharacter :: Im.Patch.Patch -> Im.Patch.Patch
supportCharacter patch = patch
    { Im.Patch.patchControls = Im.Patch.patchControls patch
        <> Map.singleton characterControl
            "Chance to add +character to a note without other attributes.\
            \ At 0, never add it, at 1, always add it."
    }

-- | Add +character to a note with the chance in 'characterControl', unless
-- it already has attributes, e.g. +mute.
addCharacter :: Derive.NoteArgs -> Derive.NoteDeriver -> Derive.NoteDeriver
addCharacter args deriver = do
    chance :: Double <- fromMaybe 0 <$>
        (Derive.untypedControlAt control =<< Args.realStart args)
    -- Skip the first random number, since 'Code.withVariation' uses it,
    -- and the character shouldn't depend on the variation.
    rnd <- (!! 1) <$> Call.randoms
    if rnd < chance
        then Call.addAttributes characterAttr deriver
        else deriver
    where
    control = Controls.fromShared characterControl

{-
calibrateSine :: Instrument
calibrateSine = Instrument
    { name = "sine"
    , variations = VarDyns varDyns
    , tuning = Map.fromList [(Pitch 3 P1, 60)]
    , dynamicTweaks = mempty
    , articulations = Set.fromList [Open]
    }
    where
    varDyns Open _ = evenDyns 25
    varDyns _ _ = mempty

t0 = Drum.makeFileListWeighted (Prepare.baseDir </> "java/kenong/raw")
    ["Open", "MuteTight", "MuteLoose"]
    "kenongSamples"

renames :: IO ()
renames =
    -- Prepare.relink "data/sampler" "sine" "java/sine" $
    Prepare.relink "data" "im/calibrate/sine" "sampler/java/sine" $
        zip olds (allFilenames calibrateSine)
    where
    olds = map untxt ["60nn-" <> Num.zeroPad 3 dyn <> ".wav" | dyn <- dyns]
    -- pitch = Pitch 3 P1
    -- unparse = unparseFilenameVarDyn pitch Open
    dyns = [4, 8 .. 100]

    -- fnames = Maps.multimap $ zip (Unboxed.toList dyns)
    --     (map (unparseFilenameVarDyn pitch art) [1 .. Unboxed.length dyns])
-}

kenong :: Instrument
kenong = Instrument
    { name = "kenong"
    , level = defaultLevel
    , variations = VarDyns varDyns
    , tuning = Map.fromList $ zip (filter (not . is4) [Pitch 3 P2 ..])
        -- TODO copy pasted from Scale.Java, retune from samples
        [ 63.65 -- 32
        , 65    -- 33
        , 69.05 -- 35
        , 70.5  -- 36
        , 72.14 -- 37
        , 74.25 -- 41 1 approx
        ]
    , dynamicTweaks = mempty
    , articulations = Set.fromList [Open, Mute, MuteLoose]
    }
    where
    -- From 'normalize --no-adjust *', pick 'peak' numbers.
    varDyns = makeVarDyns
        [ (Pitch 3 P7,
            [ (Open,
                [ -36.6839
                , -31.3895
                , -30.0015
                , -24.4858
                , -18.1833
                , -19.8991
                , -18.0129
                , -15.8150
                , -10.2637
                , -10.2784
                , -11.2703
                , -7.5212
                , -5.3331
                , -5.0327
                , -1.3736
                , -2.4583
                , -0.9238
                , 0
                , 0
                ])
            , (MuteLoose,
                [ -49.4809
                , -44.9185
                , -41.0908
                , -39.0391
                , -34.4190
                , -30.7726
                , -27.6380
                , -30.5912
                , -18.4120
                , -12.0102
                , -10.1257
                , -6.5167
                , -5.5805
                , -2.4116
                , -0.7634
                , -0.0027
                , 0.0000
                ])
            , (Mute,
                [ -50.3090
                , -48.3705
                , -38.4874
                , -39.3042
                , -28.8344
                , -28.4965
                , -27.9170
                , -23.5516
                , -18.3966
                , -16.8538
                , -17.1638
                , -17.3493
                , -8.7410
                , -4.7008
                , -7.9078
                , -6.9082
                , -2.2821
                , -0.0029
                , -0.0003
                , 0.0000
                , 0.0000
                , 0.0000
                ])
            ])
        , (Pitch 4 P1,
            [])
        ]

-- | The top of the dyn range for each Dynamic.
dynamicTop :: Dynamic -> Util.Dyn
dynamicTop = \case
    PP -> 0.25
    MP -> 0.5
    -- 0.85 instead of 0.75 because FF samples are more extreme, and should be
    -- uncommon.
    MF -> 0.85
    FF -> 1

makePatch :: Instrument -> Patch.Patch
makePatch inst = (Patch.patch name)
    { Patch._dir = dir
    , Patch._convert = convert inst attributeMap
    , Patch._karyaPatch =
        ImInst.code #= code $
        ImInst.range (makeRange tuning) $
        ImInst.makePatch $
        (if hasCharacter then supportCharacter else id) $
        Lib.Bali.supportVariableMute $
        Util.patchPitchDynVar attributeMap
    , Patch._allFilenames = Set.fromList $ allFilenames inst
    }
    where
    dir = "java" </> untxt name
    -- TODO copy paste with Rambat
    code = Lib.Bali.zeroDurMuteTransform
            (if hasCharacter then addCharacter else const id) 0.65
        <> Util.thru dir (convert inst attributeMap)
        <> ImInst.postproc DUtil.withSymbolicPitch
    hasCharacter = Character `Set.member` articulations
    attributeMap = Common.attributeMap $
        filter ((`Set.member` articulations) . snd)
            [ (Attrs.mute <> Attrs.loose, MuteLoose)
            , (Attrs.mute, Mute)
            , (characterAttr, Character)
            , (mempty, Open)
            ]
    Instrument { name, tuning, articulations } = inst

-- * implementation

allFilenames :: Instrument -> [Sample.SamplePath]
allFilenames (Instrument { tuning, variations }) =
    [ fname
    | art <- Util.enumAll
    , pitch <- Map.keys tuning
    , dyn <- Util.enumAll
    , fname <- case variations of
        FixedDyns variationsOf _ -> toFilenames variationsOf art pitch dyn
        VarDyns varDyns -> toFilenamesVarDyn varDyns art pitch
    ]

makeRange :: Map Pitch a -> Scale.Range
makeRange tuning = Scale.Range (toPitch bottom) (toPitch top)
    where
    Just bottom = fst . fst <$> Map.minViewWithKey tuning
    Just top = fst . fst <$> Map.maxViewWithKey tuning

data Articulation = Open
    | Mute -- ^ If there is MuteLoose, this is MuteTight
    | MuteLoose
    | Character -- ^ peking have character
    deriving (Show, Eq, Ord, Enum, Bounded)

isMute :: Articulation -> Bool
isMute = \case
    Mute -> True
    MuteLoose -> True
    _ -> False

convert :: Instrument -> Common.AttributeMap Articulation -> Note.Note
    -> Patch.ConvertM Sample.Sample
convert inst attrMap note = do
    symPitch <- Util.symbolicPitch note
    (pitch, (noteNn, sampleNn)) <- tryRight $ findPitch tuning symPitch
    let notFound = "no sample for " <> showt (pitch, art)
    -- The gain brings the sample's peak to level at dyn 1.
    (fname, gain) <- tryJust notFound $ case variations of
        FixedDyns variationsOf peaks ->
            convertFixedDyn variationsOf peaks pitch art note
        VarDyns varDyns -> convertVarDyn varDyns pitch art note
    let dynVal = Note.initial0 Control.dynamic note * gain
            * AUtil.dbToDyn (level + Map.findWithDefault 0 fname dynamicTweaks)
    pure $ (Sample.make fname)
        { Sample.envelope = if
            | isMute art -> Signal.constant dynVal
            | otherwise -> Lib.Bali.variableMuteEnv dynVal note
        , Sample.ratios = Signal.constant $ Sample.pitchToRatio sampleNn noteNn
        }
    where
    Instrument { level, tuning, variations, dynamicTweaks } = inst
    art = Util.articulationDefault Open attrMap $ Note.attributes note

-- | Pick a sample, and the gain that brings the peak of its pitch and
-- Dynamic to 0dB.
convertFixedDyn :: VariationsOf -> Peaks -> Pitch -> Articulation -> Note.Note
    -> Maybe (Sample.SamplePath, Util.Dyn)
convertFixedDyn variationsOf peaks pitch art note = do
    fname <- Util.noteVariation fnames note
    peak <- peaks pitch dyn
    pure (fname, AUtil.dbToDyn (- peak))
    where
    (dyn, fnames) = findFilenames variationsOf art pitch $ fst $
        Util.findDynamic dynamicTop (Note.initial0 Control.dynamic note)

-- | Pick a sample, and the gain that brings its peak to 0dB.
convertVarDyn :: VarDyns -> Pitch -> Articulation -> Note.Note
    -> Maybe (Sample.SamplePath, Util.Dyn)
convertVarDyn varDyns pitch art note =
    second (1/) <$> Drum.pickDynWeighted varRange dynToSamples
        (Note.initial0 Control.dynamic note)
        (Note.initial0 Control.variation note)
    where
    -- It depends on the timbre variation over dynamics.  That actually
    -- changes, so I'd need a variable one of these, but too complicated.
    varRange = 0.1
    dynToSamples = Maps.getM art $ Maps.getM pitch varDyns

-- TODO similar to Rambat.findPitch, except no umbang/isep
findPitch :: Tuning -> Either Pitch.Note Pitch.NoteNumber
    -> Either Text (Pitch, (Pitch.NoteNumber, Pitch.NoteNumber))
findPitch tuning = either findSymPitch findNnPitch
    where
    findSymPitch (Pitch.Note pitch) = do
        pitch <- tryJust ("can't parse symbolic pitch: " <> pitch) $
            parsePitch pitch
        -- Symbolic pitch doesn't actually need the nn, but can at least check
        -- range.
        nn <- tryJust ("pitch out of range: " <> txt (showPitch pitch)) $
            Map.lookup pitch tuning
        pure (pitch, (nn, nn))
    findNnPitch nn = do
        (sampleNn, pitch) <- tryJust "no pitches" $
            Maps.lookupClosest nn nnToPitch
        pure (pitch, (nn, sampleNn))
    nnToPitch = Maps.invert tuning

-- | If 0 variations, choose from next dyn up.  Also return the Dynamic of
-- the samples, which may be higher than requested.
findFilenames :: VariationsOf -> Articulation -> Pitch -> Util.Dynamic
    -> (Util.Dynamic, [Sample.SamplePath])
findFilenames variation art pitch dyn = nonNull
    [ (dyn, toFilenames variation art pitch dyn)
    , if dyn < FF then findFilenames variation art pitch (succ dyn)
        else (dyn, [])
    , if art == Character then findFilenames variation Open pitch dyn
        else (dyn, [])
    ]
    where
    nonNull ((_, []) : xs) = nonNull xs
    nonNull (x : _) = x
    nonNull [] = (dyn, [])

-- | Find variation samples: {open,mute}/2{1..7}-{pp,mp,mf,ff}-v{1..n}
toFilenames :: VariationsOf -> Articulation -> Pitch -> Util.Dynamic
    -> [Sample.SamplePath]
toFilenames variationsOf art pitch dyn =
    map (unparseFilename pitch art dyn) [1 .. variationsOf art (pitch, dyn)]

unparseFilename :: Pitch -> Articulation -> Util.Dynamic -> Util.Variation
    -> Sample.SamplePath
unparseFilename pitch art dyn var =
    articulationDir art
        </> Lists.join "-"
            [showPitch pitch, Util.showLower dyn, Util.showVariation var]
        ++ Util.extension sampleFormat

toFilenamesVarDyn :: VarDyns -> Articulation -> Pitch -> [Sample.SamplePath]
toFilenamesVarDyn varDyns art pitch =
    concat $ Map.elems $ Maps.getM art $ Maps.getM pitch varDyns

unparseFilenameVarDyn :: Pitch -> Articulation -> Util.Variation
    -> Sample.SamplePath
unparseFilenameVarDyn pitch art var =
    articulationDir art
        </> Lists.join "-" [showPitch pitch, untxt $ Num.zeroPad 3 var]
        ++ Util.extension sampleFormat

articulationDir :: Articulation -> String
articulationDir = \case
    Mute -> "mute"
    MuteLoose -> "mute-loose"
    Open -> "open"
    Character -> "character"

-- * prepare

_relink :: String -> [FilePath] -> IO ()
_relink inst filenames =
    Prepare.relink (Prepare.baseDir </> "java" </> inst) "raw" "samples"
        =<< Prepare.renames (Prepare.baseDir </> "java" </> inst </> "raw")
            filenames

_pekingRelink :: IO ()
_pekingRelink = _relink "peking" (allFilenames peking)

_printIndices :: IO ()
_printIndices = Prepare.printIndices 2 $ allFilenames genderPanerus

-- * pitch

data Pitch = Pitch Pitch.Octave PitchClass
    deriving (Show, Eq, Ord)

instance Enum Pitch where
    toEnum i = Pitch oct (toEnum pc)
        where (oct, pc) = i `divMod` 7
    fromEnum (Pitch oct pc) = oct * 7 + fromEnum pc

data PitchClass = P1 | P2 | P3 | P4 | P5 | P6 | P7
    deriving (Show, Eq, Ord, Enum)

is4 :: Pitch -> Bool
is4 (Pitch _ P4) = True
is4 _ = False

toPitch :: Pitch -> Pitch.Pitch
toPitch (Pitch oct pc) = Pitch.pitch oct (fromEnum pc)

showPitch :: Pitch -> String
showPitch (Pitch oct pc) = show oct <> drop 1 (show pc)

parsePitch :: Text -> Maybe Pitch
parsePitch t = do
    [o, p] <- pure $ Text.unpack t
    oct <- Num.readDigit o
    guard $ Num.inRange 0 8 oct
    pc <- parsePitchClass =<< Num.readDigit p
    Just $ Pitch oct pc

parsePitchClass :: Int -> Maybe PitchClass
parsePitchClass = \case
    1 -> Just P1
    2 -> Just P2
    3 -> Just P3
    4 -> Just P4
    5 -> Just P5
    6 -> Just P6
    7 -> Just P7
    _ -> Nothing
