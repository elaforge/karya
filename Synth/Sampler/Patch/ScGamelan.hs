-- Copyright 2020 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Various samples from Sonic Couture's Balinese gamelan.
module Synth.Sampler.Patch.ScGamelan (patches) where
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified System.Directory as Directory
import           System.FilePath ((</>))
import qualified Text.Read as Read

import qualified Util.Lists as Lists
import qualified Util.Maps as Maps
import qualified Util.Num as Num
import qualified Util.Regex as Regex

import qualified Cmd.Instrument.Bali as Bali
import qualified Cmd.Instrument.CUtil as CUtil
import qualified Cmd.Instrument.ImInst as ImInst

import qualified Derive.Attrs as Attrs
import qualified Derive.EnvKey as EnvKey
import qualified Derive.Scale as Scale
import qualified Derive.Scale.BaliScales as BaliScales
import           Derive.Scale.BaliScales (Tuning(..))
import qualified Derive.Scale.Legong as Legong
import qualified Derive.ShowVal as ShowVal

import qualified Instrument.Common as Common
import qualified Perform.NN as NN
import qualified Perform.Pitch as Pitch
import qualified Synth.Sampler.Patch as Patch
import qualified Synth.Sampler.Patch.Lib.Bali as Lib.Bali
import qualified Synth.Sampler.Patch.Lib.Code as Code
import qualified Synth.Sampler.Patch.Lib.Drum as Drum
import qualified Synth.Sampler.Patch.Lib.Util as Util
import qualified Synth.Sampler.Sample as Sample
import qualified Synth.Shared.Config as Config
import qualified Synth.Shared.Control as Control
import qualified Synth.Shared.Note as Note
import qualified Synth.Shared.Signal as Signal

import           Global
import           Synth.Types


baseDir :: FilePath
baseDir = "sc-gamelan"

patches :: [Patch.Patch]
patches = concat
    [ [gongPatch]
    , [make False Ugal Umbang]
    , pair Jegog
    , pair Calung
    , pair Penyacah
    , pair Pemade
    , pair Kantilan
    ]
    -- : CUtil.simpleDrum Nothing kempliKajarNotes
    --     (scPatch "kempli")
    -- : reyongKs (rangedPatch Legong.reyongRange "reyong")
    -- : rangedPatch Legong.trompongRange "trompong"
    where
    pair inst = [pasang inst, make True inst Umbang, make True inst Isep]
    pasang inst = Patch.patchKarya (instName inst) $
        ImInst.dummy Bali.pasangMsg . setRange inst
        . uncurry ImInst.environ Bali.pasangThru
    make showTuning inst tuning =
        (Patch.patch $ instName inst
            <> if showTuning then "-" <> Util.showtLower tuning else "")
        { Patch._dir = dir
        , Patch._convert = convert inst tuning
        , Patch._karyaPatch = ImInst.code #= code inst tuning $
            setRange inst $ setTuning tuning $ ImInst.makePatch $
            -- Lib.Bali.supportVariableMute $
            Util.patchPitchDynVar attributeMap
        , Patch._allFilenames = allFilenames inst tuning
        }
        where
        dir = baseDir </> Util.showLower inst
        code inst tuning = Lib.Bali.zeroDurMute 0.65
            <> Util.thru dir (convert inst tuning)
            -- <> ImInst.postproc DUtil.withSymbolicPitch
    setTuning tuning = ImInst.environ EnvKey.tuning (ShowVal.showVal tuning)
    setRange = ImInst.range . instRange
    instName inst = "sc-" <> Util.showtLower inst

-- * instruments

instRange :: Instrument -> Scale.Range
instRange inst = BaliScales.instrumentRange $ case inst of
    Jegog -> Legong.jegog
    Calung -> Legong.calung
    Penyacah -> Legong.penyacah
    Ugal -> Legong.ugal
    Pemade -> Legong.pemade
    Kantilan -> Legong.kantilan

data Instrument = Jegog | Calung | Penyacah | Pemade | Kantilan | Ugal
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

data Articulation = Open | Mute
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | This is the scale degrees of the ensemble they sampled.
type PitchNum = Int

convert :: Instrument -> Tuning -> Note.Note -> Patch.ConvertM Sample.Sample
convert inst tuning note = do
    let art = Util.articulationDefault Open attributeMap $ Note.attributes note
    let noteDyn = Note.initial0 Control.dynamic note
    noteNn <- Util.initialPitch note
    let var = Note.initial0 Control.variation note
    (sampleNn, sampleDyn, fname) <-
        tryJust ("no sample for " <> showt (inst, tuning, art)) $
        toFilename inst tuning art noteNn noteDyn var
    -- Since the samples use max vel, sampleDyn > noteDyn.
    let vol = 1 - (sampleDyn - noteDyn) * dynScaleFactor
    pure $ (Sample.make fname)
        { Sample.envelope = Signal.fromPairs
            [ (Note.start note, vol), (Note.end note, vol)
            , (Note.end note + dampTime, 0)
            ]
        , Sample.ratios = Sample.pitchToRatioSignal sampleNn note
        }

dynScaleFactor :: Signal.Y
dynScaleFactor = 0.75

dampTime :: RealTime
dampTime = 0.15

attributeMap :: Common.AttributeMap Articulation
attributeMap = Common.attributeMap [(Attrs.mute, Mute), (mempty, Open)]

-- * filenames

type SampleMap =
    Map Instrument (Map Tuning (Map Articulation
        (Map Pitch.NoteNumber (Map Util.Variation
            (Map Util.Velocity FilePath)))))

allFilenames :: Instrument -> Tuning -> Set FilePath
allFilenames inst tuning =
    Set.fromList $ concatMap Map.elems $ concatMap Map.elems $
        concatMap Map.elems $ Map.elems arts
    where
    arts = fromMaybe mempty $
        Map.lookup tuning =<< Map.lookup inst sampleMap

toFilename :: Instrument -> Tuning -> Articulation -> Pitch.NoteNumber
    -> Signal.Y -> Signal.Y -> Maybe (Pitch.NoteNumber, Util.Dyn, FilePath)
toFilename inst tuning art nn dyn var = do
    pitchMap <- Map.lookup art =<< Map.lookup tuning
        =<< Map.lookup inst sampleMap
    (sampleNn, velToVars) <- Maps.lookupClosest nn pitchMap
    velToFile <- Util.pickVariation (Map.elems velToVars) var
    (sampleVel, fname) <- Map.lookupGE (Util.dynToVelocity dyn) velToFile
    pure (sampleNn, Num.normalize 0 127 (fromIntegral sampleVel), fname)

-- | Map the tuning in the samples to the actual pitches.  Derived by ear.
samplePitches :: Instrument -> Tuning -> Map PitchNum Pitch.NoteNumber
samplePitches = \case
    Jegog -> \case
        Umbang -> make [49.60, 50.85, 52.43, 55.12, 56.70, 57.88, 59.70]
        Isep   -> make [50.35, 51.52, 53.06, 55.70, 57.17, 58.35, 60.16]
    Calung -> \case
        Umbang -> make [61.91, 63.13, 64.70, 67.38, 68.94, 70.12, 71.96]
        Isep ->   make [62.33, 63.50, 65.06, 67.70, 69.21, 70.39, 72.17]
    Penyacah -> \case
        Umbang -> make [74.13, 75.31, 76.88, 79.57, 81.09, 82.29, 84.08]
        Isep ->   make [74.34, 75.50, 77.10, 79.73, 81.22, 82.41, 84.19]
    Pemade -> \case
        Umbang -> Map.fromAscList $ zip pitches
            [ 63.10, 64.70, 68.93, 70.10
            , 74.10, 75.33, 76.88, 79.55, 81.09, 82.28, 84.10
            , 86.22
            ]
        Isep -> Map.fromAscList $ zip pitches
            [ 63.52, 65.05, 69.21, 70.38
            , 74.34, 75.50, 77.08, 79.73, 81.20, 82.41, 84.19
            , 86.35
            ]
        where pitches = [2, 3, 5, 6, 11, 12, 13, 14, 15, 16, 17, 21]
    Kantilan -> \case
        Umbang -> Map.fromAscList $ zip pitches
            [ 75.35, 76.89, 81.09, 82.24, 86.22, 87.40, 89.00, 91.62, 93.13
            , 94.34, 96.11, 98.96
            ]
        Isep -> Map.fromAscList $ zip pitches
            [ 75.52, 77.10, 81.21, 82.40, 86.35, 87.49, 89.08, 91.72, 93.20
            , 94.41, 96.18, 99.02
            ]
        where
        pitches =
            [ 12, 13, 15, 16, 21, 22, 23, 24, 25
            , 26, 27, 32
            ]
    Ugal -> \case
        -- ugal is umbang, right?
        Umbang -> Map.fromAscList $ zip pitches
            [ 51.75, 53.15, 57.21, 58.38, 62.36, 63.53, 65.05, 67.65, 69.20
            , 70.38, 72.16, 74.35
            ]
        Isep -> mempty
        where
        pitches =
            [ 2, 3, 5, 6, 11, 12, 13, 14, 15
            , 16, 17, 21
            ]
    where
    make = Map.fromAscList . zip [1..]
    -- The pitches in here correspond only to the naming scheme in the files, I
    -- don't have to care what they are since I map them to absolute
    -- NoteNumbers.  TODO If I assume it's an arbitrary increasing number I
    -- shouldn't need to repeat them in here...

-- * generate sampleMap

-- Run to regenerate 'sampleMap' in this file.  It would be nice to put in
-- a separate module, but it uses types in here.
_writeSampleMap :: FilePath -> IO ()
_writeSampleMap fname = do
    smaps <- mapM getSampleMap [minBound ..]
    Text.IO.writeFile fname $ mconcat $
        "sampleMap :: SampleMap\n"
        : "sampleMap = "
        : map (<>"\n") (prettySampleMap (mconcat smaps))

prettySampleMap :: SampleMap -> [Text]
prettySampleMap =
    Util.prettyMap showt $ -- inst
    Util.prettyMap showt $ -- tuning
    Util.prettyMap showt $ -- articulation
    Util.prettyMap (showt . Pitch.nnToDouble) $ -- nn
    Util.prettyMap showt $ -- variation
    Util.prettyMap showt ((:[]) . showt) -- velocity, fnames

getSampleMap :: Instrument -> IO SampleMap
getSampleMap inst = do
    fnames <- Directory.listDirectory $
        Config.unsafeSamplerRoot </> baseDir </> Util.showLower inst
    pure $ Map.singleton inst $
        fmap (fmap (fmap (fmap Map.fromList))) $ -- velocity, fnames
        fmap (fmap (fmap Maps.multimap)) $ -- variation
        fmap (fmap Maps.multimap) $ -- nn
        fmap Maps.multimap $ -- articulation
        Maps.multimap $ -- tuning
        map shuffle $ Lists.keyOn parseFilename fnames
    where
    shuffle ((_, tuning, art, pitch, var, maxVel), fname) =
        case Map.lookup pitch (samplePitches inst tuning) of
            Just nn -> (tuning, (art, (nn, (var, (maxVel, fname)))))
            Nothing -> error $
                "no samplesPitches: " <> show (inst, tuning, pitch)

parseFilename :: FilePath
    -> (Instrument, Tuning, Articulation, PitchNum, Util.Variation,
        Util.Velocity)
parseFilename fname = fromMaybe (error $ "no parse: " <> show fname) $ do
    (_, [inst, typ, pitch, var, vel]) <-
        Lists.head $ Regex.groups regex (txt fname)
    pitch :: Int <- Read.readMaybe (untxt pitch)
    vel :: Int <- Read.readMaybe (untxt vel)
    let art = if "D" `Text.isSuffixOf` typ then Mute else Open
    let tuning
            | "Lo" `Text.isPrefixOf` typ = Umbang
            | "Hi" `Text.isPrefixOf` typ = Isep
            | otherwise = Umbang -- assume umbang for ugal
    inst <- Read.readMaybe (untxt inst)
    var <- case Text.dropWhile (=='X') var of
        "A" -> Just 0
        "B" -> Just 1
        "" -> Just 0
        _ -> Nothing
    pure (inst, tuning, art, pitch, var, vel)
    where
    -- Jegog-LoD-01-A109.flac
    -- Calung-Hi-01-A018.flac
    -- Kantilan-Hi-32-B100.flac
    -- Ugal-03-B015.flac
    -- UgalD-03-XA045.flac
    regex
        | "Ugal" `List.isPrefixOf` fname = ugal
        | otherwise = normal
    normal = Regex.compileUnsafe "^(\\w+)-(\\w+)-(\\d+)-([A-Z]+)(\\d+)\\.flac"
    ugal = Regex.compileUnsafe "^(Ugal)(D?)-(\\d+)-([A-Z]+)(\\d+)\\.flac"

-- * gong

gongPatch :: Patch.Patch
gongPatch = Drum.patch dir "sc-gong" gongStrokeMap gongConvertMap configOf
    where
    configOf (Just gong) = CUtil.callConfig
        { CUtil._naturalNn = Just $ gongNn gong
        , CUtil._transform = Code.withVariation
        }
    -- Drum.strokeMapTable shouldn't put Nothings in there.
    configOf Nothing = error "no gong for attrs!?"
    dir = baseDir </> gongsDir

gongStrokeMap :: Drum.StrokeMap Gong
gongStrokeMap = Drum.strokeMapSimple []
    [ ('z', "O", gong <> wadon, GongWadon, open)
    , ('x', "o", gong <> lanang, GongLanang, open)
    , ('q', "p", kempur, Kempur, open)
    , ('w', "m", kemong, Kemong, open)
    ]
    where open = ""

gongConvertMap :: Drum.ConvertMap Gong
gongConvertMap = Drum.convertMap
    { Drum.dynRange = (0.9, 1.1)
    , Drum.naturalNn = Just gongNn
    , Drum.getFilename = gongFilename
    , Drum.allFilenames = gongAllFilenames
    }

gongFilename :: Gong -> Signal.Y -> Signal.Y
    -> (Maybe FilePath, Maybe (Signal.Y, Signal.Y))
gongFilename gong dyn var =
    case Util.pickVariation (gongVariations dyn gong) var of
        Nothing -> (Nothing, Nothing)
        Just (fname, range) -> (Just fname, Just range)

gongsDir :: FilePath
gongsDir = "gongs"

gong :: Attrs.Attributes
gong = Attrs.attr "gong"

kemong :: Attrs.Attributes
kemong = Attrs.attr "kemong"

kempur :: Attrs.Attributes
kempur = Attrs.attr "kempur"

wadon :: Attrs.Attributes
wadon = Attrs.attr "wadon"

lanang :: Attrs.Attributes
lanang = Attrs.attr "lanang"

gongVariations :: Signal.Y -> Gong -> [(FilePath, (Signal.Y, Signal.Y))]
gongVariations dyn = map toDyn . select . gongSamples
    where
    toDyn ((low, high), fname) =
        (fname, (Util.velToDyn low, Util.velToDyn high))
    select = takeWhile ((<=vel) . fst . fst) . dropWhile ((<vel). snd . fst)
    vel = Util.dynToVel dyn

data Gong = GongWadon | GongLanang | Kempur | Kemong
    deriving (Eq, Ord, Show, Enum, Bounded)

gongNn :: Gong -> Pitch.NoteNumber
gongNn = \case
    GongWadon -> NN.as1 + 0.25
    GongLanang -> NN.b1 + 0.75
    Kempur -> NN.gs2 + 0.24
    Kemong -> NN.as3 - 0.09

-- ** filenames

-- | Generate 'gongSamples'.
_makeGongSamples :: IO ()
_makeGongSamples =
    mapM_ putStrLn . Drum.enumFunction "gongSamples" =<< makeGongList gongsDir

gongAllFilenames :: Set FilePath
gongAllFilenames = Util.assertLength 97 $ Set.fromList
    [fname | art <- Util.enumAll , (_, fname) <- gongSamples art]

makeGongList :: FilePath -> IO [(Gong, [((Int, Int), FilePath)])]
makeGongList inst = do
    fnames <- Directory.listDirectory $
        Config.unsafeSamplerRoot </> baseDir </> inst
    pure $ groupGongSamples $ Lists.keyOn parseGongFilename fnames

-- Gongs: $instName-{A,B,C}$maxVel.flac
parseGongFilename :: FilePath -> (String, Char, Int)
parseGongFilename fname = fromMaybe (error $ "no parse: " <> show fname) $
    case Lists.split (=='-') fname of
        [inst, rest] -> case Lists.split (=='.') rest of
            [var : maxVel, "flac"] -> (inst, var,) <$> Read.readMaybe maxVel
            _ -> Nothing
        _ -> Nothing

groupGongSamples :: [((String, Char, Int), FilePath)]
    -> [(Gong, [((Int, Int), FilePath)])]
groupGongSamples =
    map (fmap group) .  map (bimap parseGong Lists.groupFst)
        . Lists.groupFst . map shuffle
    where
    shuffle ((inst, var, maxVel), fname) = (inst, (var, (maxVel, fname)))
    group :: [(Char, [(Int, FilePath)])] -> [((Int, Int), FilePath)]
    group = Lists.sortOn (fst . fst) . concatMap (groupRanges . snd)

groupRanges :: [(Int, a)] -> [((Int, Int), a)]
groupRanges = go 0 . Lists.sortOn fst
    where
    go low ((high, a) : xs) = ((low, high), a) : go (high+1) xs
    go _ [] = []

parseGong :: String -> Gong
parseGong n = Map.findWithDefault (error $ "no gong: " <> show n) n toGong
    where
    toGong :: Map String Gong
    toGong = Map.fromList
        [ ("Gong Wadon", GongWadon)
        , ("Gong Lanang", GongLanang)
        , ("Kempur", Kempur)
        , ("Klentong", Kemong)
        ]

-- * generated

sampleMap :: SampleMap
sampleMap = Map.fromAscList
    [ (Jegog, Map.fromAscList
        [ (Umbang, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (49.6, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "Jegog-Lo-01-A31.flac")
                        , (48, "Jegog-Lo-01-A48.flac")
                        , (64, "Jegog-Lo-01-A64.flac")
                        , (81, "Jegog-Lo-01-A81.flac")
                        , (97, "Jegog-Lo-01-A97.flac")
                        , (113, "Jegog-Lo-01-A113.flac")
                        , (127, "Jegog-Lo-01-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (39, "Jegog-Lo-01-B39.flac")
                        , (57, "Jegog-Lo-01-B57.flac")
                        , (73, "Jegog-Lo-01-B73.flac")
                        , (89, "Jegog-Lo-01-B89.flac")
                        , (104, "Jegog-Lo-01-B104.flac")
                        , (117, "Jegog-Lo-01-B117.flac")
                        , (127, "Jegog-Lo-01-B127.flac")
                        ]
                    )
                    ]
                )
                , (50.85, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (44, "Jegog-Lo-02-A44.flac")
                        , (82, "Jegog-Lo-02-A82.flac")
                        , (101, "Jegog-Lo-02-A101.flac")
                        , (116, "Jegog-Lo-02-A116.flac")
                        , (127, "Jegog-Lo-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "Jegog-Lo-02-B26.flac")
                        , (60, "Jegog-Lo-02-B60.flac")
                        , (88, "Jegog-Lo-02-B88.flac")
                        , (111, "Jegog-Lo-02-B111.flac")
                        , (127, "Jegog-Lo-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (52.43, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Jegog-Lo-03-A18.flac")
                        , (38, "Jegog-Lo-03-A38.flac")
                        , (49, "Jegog-Lo-03-A49.flac")
                        , (68, "Jegog-Lo-03-A68.flac")
                        , (97, "Jegog-Lo-03-A97.flac")
                        , (117, "Jegog-Lo-03-A117.flac")
                        , (127, "Jegog-Lo-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Jegog-Lo-03-B31.flac")
                        , (48, "Jegog-Lo-03-B48.flac")
                        , (66, "Jegog-Lo-03-B66.flac")
                        , (93, "Jegog-Lo-03-B93.flac")
                        , (110, "Jegog-Lo-03-B110.flac")
                        , (127, "Jegog-Lo-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (55.12, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Jegog-Lo-04-A25.flac")
                        , (53, "Jegog-Lo-04-A53.flac")
                        , (84, "Jegog-Lo-04-A84.flac")
                        , (105, "Jegog-Lo-04-A105.flac")
                        , (118, "Jegog-Lo-04-A118.flac")
                        , (127, "Jegog-Lo-04-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (29, "Jegog-Lo-04-B29.flac")
                        , (57, "Jegog-Lo-04-B57.flac")
                        , (82, "Jegog-Lo-04-B82.flac")
                        , (103, "Jegog-Lo-04-B103.flac")
                        , (119, "Jegog-Lo-04-B119.flac")
                        , (127, "Jegog-Lo-04-B127.flac")
                        ]
                    )
                    ]
                )
                , (56.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Jegog-Lo-05-A25.flac")
                        , (50, "Jegog-Lo-05-A50.flac")
                        , (83, "Jegog-Lo-05-A83.flac")
                        , (104, "Jegog-Lo-05-A104.flac")
                        , (117, "Jegog-Lo-05-A117.flac")
                        , (127, "Jegog-Lo-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Jegog-Lo-05-B23.flac")
                        , (44, "Jegog-Lo-05-B44.flac")
                        , (77, "Jegog-Lo-05-B77.flac")
                        , (100, "Jegog-Lo-05-B100.flac")
                        , (116, "Jegog-Lo-05-B116.flac")
                        , (127, "Jegog-Lo-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (57.88, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (47, "Jegog-Lo-06-A47.flac")
                        , (78, "Jegog-Lo-06-A78.flac")
                        , (102, "Jegog-Lo-06-A102.flac")
                        , (119, "Jegog-Lo-06-A119.flac")
                        , (127, "Jegog-Lo-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Jegog-Lo-06-B24.flac")
                        , (57, "Jegog-Lo-06-B57.flac")
                        , (82, "Jegog-Lo-06-B82.flac")
                        , (107, "Jegog-Lo-06-B107.flac")
                        , (127, "Jegog-Lo-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (59.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (41, "Jegog-Lo-07-A41.flac")
                        , (64, "Jegog-Lo-07-A64.flac")
                        , (93, "Jegog-Lo-07-A93.flac")
                        , (116, "Jegog-Lo-07-A116.flac")
                        , (127, "Jegog-Lo-07-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (17, "Jegog-Lo-07-B17.flac")
                        , (41, "Jegog-Lo-07-B41.flac")
                        , (74, "Jegog-Lo-07-B74.flac")
                        , (109, "Jegog-Lo-07-B109.flac")
                        , (127, "Jegog-Lo-07-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (49.6, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Jegog-LoD-01-X18.flac")
                        , (36, "Jegog-LoD-01-X36.flac")
                        , (54, "Jegog-LoD-01-X54.flac")
                        , (72, "Jegog-LoD-01-X72.flac")
                        , (90, "Jegog-LoD-01-X90.flac")
                        , (108, "Jegog-LoD-01-X108.flac")
                        , (127, "Jegog-LoD-01-X127.flac")
                        ]
                    )
                    ]
                )
                , (50.85, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "Jegog-LoD-02-X31.flac")
                        , (57, "Jegog-LoD-02-X57.flac")
                        , (75, "Jegog-LoD-02-X75.flac")
                        , (88, "Jegog-LoD-02-X88.flac")
                        , (101, "Jegog-LoD-02-X101.flac")
                        , (114, "Jegog-LoD-02-X114.flac")
                        , (127, "Jegog-LoD-02-X127.flac")
                        ]
                    )
                    ]
                )
                , (52.43, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Jegog-LoD-03-X19.flac")
                        , (44, "Jegog-LoD-03-X44.flac")
                        , (60, "Jegog-LoD-03-X60.flac")
                        , (79, "Jegog-LoD-03-X79.flac")
                        , (95, "Jegog-LoD-03-X95.flac")
                        , (111, "Jegog-LoD-03-X111.flac")
                        , (127, "Jegog-LoD-03-X127.flac")
                        ]
                    )
                    ]
                )
                , (55.12, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Jegog-LoD-04-X15.flac")
                        , (31, "Jegog-LoD-04-X31.flac")
                        , (47, "Jegog-LoD-04-X47.flac")
                        , (63, "Jegog-LoD-04-X63.flac")
                        , (84, "Jegog-LoD-04-X84.flac")
                        , (108, "Jegog-LoD-04-X108.flac")
                        , (127, "Jegog-LoD-04-X127.flac")
                        ]
                    )
                    ]
                )
                , (56.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Jegog-LoD-05-X18.flac")
                        , (32, "Jegog-LoD-05-X32.flac")
                        , (50, "Jegog-LoD-05-X50.flac")
                        , (77, "Jegog-LoD-05-X77.flac")
                        , (104, "Jegog-LoD-05-X104.flac")
                        , (117, "Jegog-LoD-05-X117.flac")
                        , (127, "Jegog-LoD-05-X127.flac")
                        ]
                    )
                    ]
                )
                , (57.88, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (26, "Jegog-LoD-06-X26.flac")
                        , (52, "Jegog-LoD-06-X52.flac")
                        , (72, "Jegog-LoD-06-X72.flac")
                        , (90, "Jegog-LoD-06-X90.flac")
                        , (108, "Jegog-LoD-06-X108.flac")
                        , (127, "Jegog-LoD-06-X127.flac")
                        ]
                    )
                    ]
                )
                , (59.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (32, "Jegog-LoD-07-X32.flac")
                        , (60, "Jegog-LoD-07-X60.flac")
                        , (81, "Jegog-LoD-07-X81.flac")
                        , (92, "Jegog-LoD-07-X92.flac")
                        , (103, "Jegog-LoD-07-X103.flac")
                        , (115, "Jegog-LoD-07-X115.flac")
                        , (127, "Jegog-LoD-07-X127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        , (Isep, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (50.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (54, "Jegog-Hi-01-A54.flac")
                        , (78, "Jegog-Hi-01-A78.flac")
                        , (98, "Jegog-Hi-01-A98.flac")
                        , (109, "Jegog-Hi-01-A109.flac")
                        , (122, "Jegog-Hi-01-A122.flac")
                        , (127, "Jegog-Hi-01-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (47, "Jegog-Hi-01-B47.flac")
                        , (66, "Jegog-Hi-01-B66.flac")
                        , (84, "Jegog-Hi-01-B84.flac")
                        , (102, "Jegog-Hi-01-B102.flac")
                        , (112, "Jegog-Hi-01-B112.flac")
                        , (122, "Jegog-Hi-01-B122.flac")
                        , (127, "Jegog-Hi-01-B127.flac")
                        ]
                    )
                    ]
                )
                , (51.52, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (37, "Jegog-Hi-02-A37.flac")
                        , (64, "Jegog-Hi-02-A64.flac")
                        , (88, "Jegog-Hi-02-A88.flac")
                        , (109, "Jegog-Hi-02-A109.flac")
                        , (123, "Jegog-Hi-02-A123.flac")
                        , (127, "Jegog-Hi-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (65, "Jegog-Hi-02-B65.flac")
                        , (90, "Jegog-Hi-02-B90.flac")
                        , (113, "Jegog-Hi-02-B113.flac")
                        , (127, "Jegog-Hi-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (53.06, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (48, "Jegog-Hi-03-A48.flac")
                        , (71, "Jegog-Hi-03-A71.flac")
                        , (90, "Jegog-Hi-03-A90.flac")
                        , (111, "Jegog-Hi-03-A111.flac")
                        , (127, "Jegog-Hi-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (56, "Jegog-Hi-03-B56.flac")
                        , (78, "Jegog-Hi-03-B78.flac")
                        , (94, "Jegog-Hi-03-B94.flac")
                        , (109, "Jegog-Hi-03-B109.flac")
                        , (122, "Jegog-Hi-03-B122.flac")
                        , (127, "Jegog-Hi-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (55.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (54, "Jegog-Hi-04-A54.flac")
                        , (77, "Jegog-Hi-04-A77.flac")
                        , (102, "Jegog-Hi-04-A102.flac")
                        , (118, "Jegog-Hi-04-A118.flac")
                        , (127, "Jegog-Hi-04-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (34, "Jegog-Hi-04-B34.flac")
                        , (69, "Jegog-Hi-04-B69.flac")
                        , (98, "Jegog-Hi-04-B98.flac")
                        , (118, "Jegog-Hi-04-B118.flac")
                        , (127, "Jegog-Hi-04-B127.flac")
                        ]
                    )
                    ]
                )
                , (57.17, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (38, "Jegog-Hi-05-A38.flac")
                        , (55, "Jegog-Hi-05-A55.flac")
                        , (72, "Jegog-Hi-05-A72.flac")
                        , (84, "Jegog-Hi-05-A84.flac")
                        , (100, "Jegog-Hi-05-A100.flac")
                        , (115, "Jegog-Hi-05-A115.flac")
                        , (127, "Jegog-Hi-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (48, "Jegog-Hi-05-B48.flac")
                        , (69, "Jegog-Hi-05-B69.flac")
                        , (90, "Jegog-Hi-05-B90.flac")
                        , (112, "Jegog-Hi-05-B112.flac")
                        , (127, "Jegog-Hi-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (58.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (28, "Jegog-Hi-06-A28.flac")
                        , (39, "Jegog-Hi-06-A39.flac")
                        , (54, "Jegog-Hi-06-A54.flac")
                        , (72, "Jegog-Hi-06-A72.flac")
                        , (90, "Jegog-Hi-06-A90.flac")
                        , (108, "Jegog-Hi-06-A108.flac")
                        , (120, "Jegog-Hi-06-A120.flac")
                        , (127, "Jegog-Hi-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (34, "Jegog-Hi-06-B34.flac")
                        , (48, "Jegog-Hi-06-B48.flac")
                        , (63, "Jegog-Hi-06-B63.flac")
                        , (82, "Jegog-Hi-06-B82.flac")
                        , (99, "Jegog-Hi-06-B99.flac")
                        , (116, "Jegog-Hi-06-B116.flac")
                        , (127, "Jegog-Hi-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (60.16, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (42, "Jegog-Hi-07-A42.flac")
                        , (73, "Jegog-Hi-07-A73.flac")
                        , (99, "Jegog-Hi-07-A99.flac")
                        , (115, "Jegog-Hi-07-A115.flac")
                        , (127, "Jegog-Hi-07-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "Jegog-Hi-07-B26.flac")
                        , (46, "Jegog-Hi-07-B46.flac")
                        , (69, "Jegog-Hi-07-B69.flac")
                        , (95, "Jegog-Hi-07-B95.flac")
                        , (114, "Jegog-Hi-07-B114.flac")
                        , (127, "Jegog-Hi-07-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (50.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Jegog-HiD-01-X25.flac")
                        , (50, "Jegog-HiD-01-X50.flac")
                        , (76, "Jegog-HiD-01-X76.flac")
                        , (116, "Jegog-HiD-01-X116.flac")
                        , (127, "Jegog-HiD-01-X127.flac")
                        ]
                    )
                    ]
                )
                , (51.52, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Jegog-HiD-02-X25.flac")
                        , (43, "Jegog-HiD-02-X43.flac")
                        , (68, "Jegog-HiD-02-X68.flac")
                        , (116, "Jegog-HiD-02-X116.flac")
                        , (127, "Jegog-HiD-02-X127.flac")
                        ]
                    )
                    ]
                )
                , (53.06, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "Jegog-HiD-03-X31.flac")
                        , (47, "Jegog-HiD-03-X47.flac")
                        , (63, "Jegog-HiD-03-X63.flac")
                        , (79, "Jegog-HiD-03-X79.flac")
                        , (95, "Jegog-HiD-03-X95.flac")
                        , (116, "Jegog-HiD-03-X116.flac")
                        , (127, "Jegog-HiD-03-X127.flac")
                        ]
                    )
                    ]
                )
                , (55.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Jegog-HiD-04-X25.flac")
                        , (50, "Jegog-HiD-04-X50.flac")
                        , (76, "Jegog-HiD-04-X76.flac")
                        , (116, "Jegog-HiD-04-X116.flac")
                        , (127, "Jegog-HiD-04-X127.flac")
                        ]
                    )
                    ]
                )
                , (57.17, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Jegog-HiD-05-X25.flac")
                        , (50, "Jegog-HiD-05-X50.flac")
                        , (76, "Jegog-HiD-05-X76.flac")
                        , (115, "Jegog-HiD-05-X115.flac")
                        , (127, "Jegog-HiD-05-X127.flac")
                        ]
                    )
                    ]
                )
                , (58.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Jegog-HiD-06-X21.flac")
                        , (42, "Jegog-HiD-06-X42.flac")
                        , (64, "Jegog-HiD-06-X64.flac")
                        , (103, "Jegog-HiD-06-X103.flac")
                        , (120, "Jegog-HiD-06-X120.flac")
                        , (127, "Jegog-HiD-06-X127.flac")
                        ]
                    )
                    ]
                )
                , (60.16, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Jegog-HiD-07-X21.flac")
                        , (42, "Jegog-HiD-07-X42.flac")
                        , (63, "Jegog-HiD-07-X63.flac")
                        , (109, "Jegog-HiD-07-X109.flac")
                        , (121, "Jegog-HiD-07-X121.flac")
                        , (127, "Jegog-HiD-07-X127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        ]
    )
    , (Calung, Map.fromAscList
        [ (Umbang, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (61.91, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Calung-Lo-01-A021.flac")
                        , (38, "Calung-Lo-01-A038.flac")
                        , (57, "Calung-Lo-01-A057.flac")
                        , (78, "Calung-Lo-01-A078.flac")
                        , (96, "Calung-Lo-01-A096.flac")
                        , (114, "Calung-Lo-01-A114.flac")
                        , (127, "Calung-Lo-01-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (20, "Calung-Lo-01-B020.flac")
                        , (36, "Calung-Lo-01-B036.flac")
                        , (55, "Calung-Lo-01-B055.flac")
                        , (75, "Calung-Lo-01-B075.flac")
                        , (94, "Calung-Lo-01-B094.flac")
                        , (109, "Calung-Lo-01-B109.flac")
                        , (120, "Calung-Lo-01-B120.flac")
                        , (127, "Calung-Lo-01-B127.flac")
                        ]
                    )
                    ]
                )
                , (63.13, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Calung-Lo-02-A014.flac")
                        , (25, "Calung-Lo-02-A025.flac")
                        , (36, "Calung-Lo-02-A036.flac")
                        , (47, "Calung-Lo-02-A047.flac")
                        , (60, "Calung-Lo-02-A060.flac")
                        , (74, "Calung-Lo-02-A074.flac")
                        , (85, "Calung-Lo-02-A085.flac")
                        , (95, "Calung-Lo-02-A095.flac")
                        , (105, "Calung-Lo-02-A105.flac")
                        , (115, "Calung-Lo-02-A115.flac")
                        , (121, "Calung-Lo-02-A121.flac")
                        , (127, "Calung-Lo-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (9, "Calung-Lo-02-B009.flac")
                        , (20, "Calung-Lo-02-B020.flac")
                        , (31, "Calung-Lo-02-B031.flac")
                        , (42, "Calung-Lo-02-B042.flac")
                        , (54, "Calung-Lo-02-B054.flac")
                        , (65, "Calung-Lo-02-B065.flac")
                        , (81, "Calung-Lo-02-B081.flac")
                        , (100, "Calung-Lo-02-B100.flac")
                        , (112, "Calung-Lo-02-B112.flac")
                        , (121, "Calung-Lo-02-B121.flac")
                        , (127, "Calung-Lo-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (64.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Calung-Lo-03-A015.flac")
                        , (27, "Calung-Lo-03-A027.flac")
                        , (47, "Calung-Lo-03-A047.flac")
                        , (66, "Calung-Lo-03-A066.flac")
                        , (78, "Calung-Lo-03-A078.flac")
                        , (88, "Calung-Lo-03-A088.flac")
                        , (101, "Calung-Lo-03-A101.flac")
                        , (112, "Calung-Lo-03-A112.flac")
                        , (120, "Calung-Lo-03-A120.flac")
                        , (127, "Calung-Lo-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (25, "Calung-Lo-03-B025.flac")
                        , (49, "Calung-Lo-03-B049.flac")
                        , (71, "Calung-Lo-03-B071.flac")
                        , (85, "Calung-Lo-03-B085.flac")
                        , (103, "Calung-Lo-03-B103.flac")
                        , (120, "Calung-Lo-03-B120.flac")
                        , (127, "Calung-Lo-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (67.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (20, "Calung-Lo-04-A020.flac")
                        , (41, "Calung-Lo-04-A041.flac")
                        , (60, "Calung-Lo-04-A060.flac")
                        , (79, "Calung-Lo-04-A079.flac")
                        , (96, "Calung-Lo-04-A096.flac")
                        , (109, "Calung-Lo-04-A109.flac")
                        , (119, "Calung-Lo-04-A119.flac")
                        , (127, "Calung-Lo-04-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (33, "Calung-Lo-04-B033.flac")
                        , (52, "Calung-Lo-04-B052.flac")
                        , (70, "Calung-Lo-04-B070.flac")
                        , (88, "Calung-Lo-04-B088.flac")
                        , (105, "Calung-Lo-04-B105.flac")
                        , (118, "Calung-Lo-04-B118.flac")
                        , (127, "Calung-Lo-04-B127.flac")
                        ]
                    )
                    ]
                )
                , (68.94, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Calung-Lo-05-A016.flac")
                        , (34, "Calung-Lo-05-A034.flac")
                        , (53, "Calung-Lo-05-A053.flac")
                        , (70, "Calung-Lo-05-A070.flac")
                        , (85, "Calung-Lo-05-A085.flac")
                        , (97, "Calung-Lo-05-A097.flac")
                        , (109, "Calung-Lo-05-A109.flac")
                        , (119, "Calung-Lo-05-A119.flac")
                        , (127, "Calung-Lo-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Calung-Lo-05-B027.flac")
                        , (45, "Calung-Lo-05-B045.flac")
                        , (64, "Calung-Lo-05-B064.flac")
                        , (80, "Calung-Lo-05-B080.flac")
                        , (94, "Calung-Lo-05-B094.flac")
                        , (108, "Calung-Lo-05-B108.flac")
                        , (119, "Calung-Lo-05-B119.flac")
                        , (127, "Calung-Lo-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.12, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Calung-Lo-06-A021.flac")
                        , (40, "Calung-Lo-06-A040.flac")
                        , (58, "Calung-Lo-06-A058.flac")
                        , (73, "Calung-Lo-06-A073.flac")
                        , (87, "Calung-Lo-06-A087.flac")
                        , (100, "Calung-Lo-06-A100.flac")
                        , (110, "Calung-Lo-06-A110.flac")
                        , (119, "Calung-Lo-06-A119.flac")
                        , (127, "Calung-Lo-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (28, "Calung-Lo-06-B028.flac")
                        , (47, "Calung-Lo-06-B047.flac")
                        , (64, "Calung-Lo-06-B064.flac")
                        , (81, "Calung-Lo-06-B081.flac")
                        , (97, "Calung-Lo-06-B097.flac")
                        , (109, "Calung-Lo-06-B109.flac")
                        , (119, "Calung-Lo-06-B119.flac")
                        , (127, "Calung-Lo-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (71.96, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (11, "Calung-Lo-07-A011.flac")
                        , (29, "Calung-Lo-07-A029.flac")
                        , (49, "Calung-Lo-07-A049.flac")
                        , (67, "Calung-Lo-07-A067.flac")
                        , (83, "Calung-Lo-07-A083.flac")
                        , (98, "Calung-Lo-07-A098.flac")
                        , (109, "Calung-Lo-07-A109.flac")
                        , (119, "Calung-Lo-07-A119.flac")
                        , (127, "Calung-Lo-07-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (25, "Calung-Lo-07-B025.flac")
                        , (42, "Calung-Lo-07-B042.flac")
                        , (59, "Calung-Lo-07-B059.flac")
                        , (75, "Calung-Lo-07-B075.flac")
                        , (92, "Calung-Lo-07-B092.flac")
                        , (107, "Calung-Lo-07-B107.flac")
                        , (119, "Calung-Lo-07-B119.flac")
                        , (127, "Calung-Lo-07-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (61.91, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (22, "Calung-LoD-01-A022.flac")
                        , (36, "Calung-LoD-01-A036.flac")
                        , (51, "Calung-LoD-01-A051.flac")
                        , (67, "Calung-LoD-01-A067.flac")
                        , (82, "Calung-LoD-01-A082.flac")
                        , (95, "Calung-LoD-01-A095.flac")
                        , (108, "Calung-LoD-01-A108.flac")
                        , (118, "Calung-LoD-01-A118.flac")
                        , (127, "Calung-LoD-01-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (16, "Calung-LoD-01-B016.flac")
                        , (30, "Calung-LoD-01-B030.flac")
                        , (45, "Calung-LoD-01-B045.flac")
                        , (61, "Calung-LoD-01-B061.flac")
                        , (79, "Calung-LoD-01-B079.flac")
                        , (93, "Calung-LoD-01-B093.flac")
                        , (107, "Calung-LoD-01-B107.flac")
                        , (119, "Calung-LoD-01-B119.flac")
                        , (127, "Calung-LoD-01-B127.flac")
                        ]
                    )
                    ]
                )
                , (63.13, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Calung-LoD-02-A014.flac")
                        , (35, "Calung-LoD-02-A035.flac")
                        , (54, "Calung-LoD-02-A054.flac")
                        , (73, "Calung-LoD-02-A073.flac")
                        , (92, "Calung-LoD-02-A092.flac")
                        , (107, "Calung-LoD-02-A107.flac")
                        , (118, "Calung-LoD-02-A118.flac")
                        , (127, "Calung-LoD-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (25, "Calung-LoD-02-B025.flac")
                        , (42, "Calung-LoD-02-B042.flac")
                        , (62, "Calung-LoD-02-B062.flac")
                        , (82, "Calung-LoD-02-B082.flac")
                        , (103, "Calung-LoD-02-B103.flac")
                        , (119, "Calung-LoD-02-B119.flac")
                        , (127, "Calung-LoD-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (64.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Calung-LoD-03-A019.flac")
                        , (37, "Calung-LoD-03-A037.flac")
                        , (57, "Calung-LoD-03-A057.flac")
                        , (74, "Calung-LoD-03-A074.flac")
                        , (90, "Calung-LoD-03-A090.flac")
                        , (105, "Calung-LoD-03-A105.flac")
                        , (117, "Calung-LoD-03-A117.flac")
                        , (127, "Calung-LoD-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (17, "Calung-LoD-03-B017.flac")
                        , (35, "Calung-LoD-03-B035.flac")
                        , (52, "Calung-LoD-03-B052.flac")
                        , (69, "Calung-LoD-03-B069.flac")
                        , (85, "Calung-LoD-03-B085.flac")
                        , (101, "Calung-LoD-03-B101.flac")
                        , (117, "Calung-LoD-03-B117.flac")
                        , (127, "Calung-LoD-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (67.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Calung-LoD-04-A023.flac")
                        , (37, "Calung-LoD-04-A037.flac")
                        , (50, "Calung-LoD-04-A050.flac")
                        , (63, "Calung-LoD-04-A063.flac")
                        , (79, "Calung-LoD-04-A079.flac")
                        , (95, "Calung-LoD-04-A095.flac")
                        , (109, "Calung-LoD-04-A109.flac")
                        , (119, "Calung-LoD-04-A119.flac")
                        , (127, "Calung-LoD-04-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Calung-LoD-04-B019.flac")
                        , (34, "Calung-LoD-04-B034.flac")
                        , (49, "Calung-LoD-04-B049.flac")
                        , (63, "Calung-LoD-04-B063.flac")
                        , (77, "Calung-LoD-04-B077.flac")
                        , (93, "Calung-LoD-04-B093.flac")
                        , (107, "Calung-LoD-04-B107.flac")
                        , (119, "Calung-LoD-04-B119.flac")
                        , (127, "Calung-LoD-04-B127.flac")
                        ]
                    )
                    ]
                )
                , (68.94, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (35, "Calung-LoD-05-A035.flac")
                        , (56, "Calung-LoD-05-A056.flac")
                        , (75, "Calung-LoD-05-A075.flac")
                        , (93, "Calung-LoD-05-A093.flac")
                        , (108, "Calung-LoD-05-A108.flac")
                        , (118, "Calung-LoD-05-A118.flac")
                        , (127, "Calung-LoD-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Calung-LoD-05-B024.flac")
                        , (43, "Calung-LoD-05-B043.flac")
                        , (61, "Calung-LoD-05-B061.flac")
                        , (82, "Calung-LoD-05-B082.flac")
                        , (101, "Calung-LoD-05-B101.flac")
                        , (116, "Calung-LoD-05-B116.flac")
                        , (127, "Calung-LoD-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.12, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Calung-LoD-06-A019.flac")
                        , (37, "Calung-LoD-06-A037.flac")
                        , (58, "Calung-LoD-06-A058.flac")
                        , (77, "Calung-LoD-06-A077.flac")
                        , (94, "Calung-LoD-06-A094.flac")
                        , (109, "Calung-LoD-06-A109.flac")
                        , (119, "Calung-LoD-06-A119.flac")
                        , (127, "Calung-LoD-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Calung-LoD-06-B019.flac")
                        , (34, "Calung-LoD-06-B034.flac")
                        , (50, "Calung-LoD-06-B050.flac")
                        , (68, "Calung-LoD-06-B068.flac")
                        , (85, "Calung-LoD-06-B085.flac")
                        , (101, "Calung-LoD-06-B101.flac")
                        , (116, "Calung-LoD-06-B116.flac")
                        , (127, "Calung-LoD-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (71.96, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Calung-LoD-07-A018.flac")
                        , (34, "Calung-LoD-07-A034.flac")
                        , (50, "Calung-LoD-07-A050.flac")
                        , (65, "Calung-LoD-07-A065.flac")
                        , (79, "Calung-LoD-07-A079.flac")
                        , (95, "Calung-LoD-07-A095.flac")
                        , (109, "Calung-LoD-07-A109.flac")
                        , (119, "Calung-LoD-07-A119.flac")
                        , (127, "Calung-LoD-07-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (28, "Calung-LoD-07-B028.flac")
                        , (43, "Calung-LoD-07-B043.flac")
                        , (58, "Calung-LoD-07-B058.flac")
                        , (74, "Calung-LoD-07-B074.flac")
                        , (90, "Calung-LoD-07-B090.flac")
                        , (104, "Calung-LoD-07-B104.flac")
                        , (116, "Calung-LoD-07-B116.flac")
                        , (127, "Calung-LoD-07-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        , (Isep, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (62.33, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Calung-Hi-01-A018.flac")
                        , (27, "Calung-Hi-01-A027.flac")
                        , (38, "Calung-Hi-01-A038.flac")
                        , (47, "Calung-Hi-01-A047.flac")
                        , (56, "Calung-Hi-01-A056.flac")
                        , (64, "Calung-Hi-01-A064.flac")
                        , (74, "Calung-Hi-01-A074.flac")
                        , (83, "Calung-Hi-01-A083.flac")
                        , (94, "Calung-Hi-01-A094.flac")
                        , (106, "Calung-Hi-01-A106.flac")
                        , (115, "Calung-Hi-01-A115.flac")
                        , (121, "Calung-Hi-01-A121.flac")
                        , (127, "Calung-Hi-01-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Calung-Hi-01-B019.flac")
                        , (26, "Calung-Hi-01-B026.flac")
                        , (36, "Calung-Hi-01-B036.flac")
                        , (45, "Calung-Hi-01-B045.flac")
                        , (55, "Calung-Hi-01-B055.flac")
                        , (66, "Calung-Hi-01-B066.flac")
                        , (74, "Calung-Hi-01-B074.flac")
                        , (86, "Calung-Hi-01-B086.flac")
                        , (100, "Calung-Hi-01-B100.flac")
                        , (113, "Calung-Hi-01-B113.flac")
                        , (122, "Calung-Hi-01-B122.flac")
                        , (127, "Calung-Hi-01-B127.flac")
                        ]
                    )
                    ]
                )
                , (63.5, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Calung-Hi-02-A018.flac")
                        , (34, "Calung-Hi-02-A034.flac")
                        , (50, "Calung-Hi-02-A050.flac")
                        , (67, "Calung-Hi-02-A067.flac")
                        , (84, "Calung-Hi-02-A084.flac")
                        , (97, "Calung-Hi-02-A097.flac")
                        , (107, "Calung-Hi-02-A107.flac")
                        , (114, "Calung-Hi-02-A114.flac")
                        , (120, "Calung-Hi-02-A120.flac")
                        , (127, "Calung-Hi-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Calung-Hi-02-B019.flac")
                        , (35, "Calung-Hi-02-B035.flac")
                        , (49, "Calung-Hi-02-B049.flac")
                        , (66, "Calung-Hi-02-B066.flac")
                        , (82, "Calung-Hi-02-B082.flac")
                        , (98, "Calung-Hi-02-B098.flac")
                        , (108, "Calung-Hi-02-B108.flac")
                        , (115, "Calung-Hi-02-B115.flac")
                        , (121, "Calung-Hi-02-B121.flac")
                        , (127, "Calung-Hi-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (65.06, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Calung-Hi-03-A023.flac")
                        , (38, "Calung-Hi-03-A038.flac")
                        , (54, "Calung-Hi-03-A054.flac")
                        , (70, "Calung-Hi-03-A070.flac")
                        , (85, "Calung-Hi-03-A085.flac")
                        , (98, "Calung-Hi-03-A098.flac")
                        , (110, "Calung-Hi-03-A110.flac")
                        , (119, "Calung-Hi-03-A119.flac")
                        , (127, "Calung-Hi-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Calung-Hi-03-B019.flac")
                        , (33, "Calung-Hi-03-B033.flac")
                        , (47, "Calung-Hi-03-B047.flac")
                        , (63, "Calung-Hi-03-B063.flac")
                        , (79, "Calung-Hi-03-B079.flac")
                        , (94, "Calung-Hi-03-B094.flac")
                        , (106, "Calung-Hi-03-B106.flac")
                        , (117, "Calung-Hi-03-B117.flac")
                        , (127, "Calung-Hi-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (67.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (33, "Calung-Hi-04-A033.flac")
                        , (49, "Calung-Hi-04-A049.flac")
                        , (66, "Calung-Hi-04-A066.flac")
                        , (78, "Calung-Hi-04-A078.flac")
                        , (87, "Calung-Hi-04-A087.flac")
                        , (95, "Calung-Hi-04-A095.flac")
                        , (104, "Calung-Hi-04-A104.flac")
                        , (112, "Calung-Hi-04-A112.flac")
                        , (120, "Calung-Hi-04-A120.flac")
                        , (127, "Calung-Hi-04-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (20, "Calung-Hi-04-B020.flac")
                        , (38, "Calung-Hi-04-B038.flac")
                        , (59, "Calung-Hi-04-B059.flac")
                        , (77, "Calung-Hi-04-B077.flac")
                        , (86, "Calung-Hi-04-B086.flac")
                        , (93, "Calung-Hi-04-B093.flac")
                        , (103, "Calung-Hi-04-B103.flac")
                        , (114, "Calung-Hi-04-B114.flac")
                        , (127, "Calung-Hi-04-B127.flac")
                        ]
                    )
                    ]
                )
                , (69.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Calung-Hi-05-A018.flac")
                        , (30, "Calung-Hi-05-A030.flac")
                        , (44, "Calung-Hi-05-A044.flac")
                        , (56, "Calung-Hi-05-A056.flac")
                        , (70, "Calung-Hi-05-A070.flac")
                        , (84, "Calung-Hi-05-A084.flac")
                        , (96, "Calung-Hi-05-A096.flac")
                        , (106, "Calung-Hi-05-A106.flac")
                        , (114, "Calung-Hi-05-A114.flac")
                        , (121, "Calung-Hi-05-A121.flac")
                        , (127, "Calung-Hi-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "Calung-Hi-05-B021.flac")
                        , (36, "Calung-Hi-05-B036.flac")
                        , (51, "Calung-Hi-05-B051.flac")
                        , (66, "Calung-Hi-05-B066.flac")
                        , (80, "Calung-Hi-05-B080.flac")
                        , (92, "Calung-Hi-05-B092.flac")
                        , (103, "Calung-Hi-05-B103.flac")
                        , (111, "Calung-Hi-05-B111.flac")
                        , (119, "Calung-Hi-05-B119.flac")
                        , (127, "Calung-Hi-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.39, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Calung-Hi-06-A019.flac")
                        , (32, "Calung-Hi-06-A032.flac")
                        , (46, "Calung-Hi-06-A046.flac")
                        , (58, "Calung-Hi-06-A058.flac")
                        , (72, "Calung-Hi-06-A072.flac")
                        , (86, "Calung-Hi-06-A086.flac")
                        , (98, "Calung-Hi-06-A098.flac")
                        , (108, "Calung-Hi-06-A108.flac")
                        , (119, "Calung-Hi-06-A119.flac")
                        , (127, "Calung-Hi-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Calung-Hi-06-B024.flac")
                        , (37, "Calung-Hi-06-B037.flac")
                        , (51, "Calung-Hi-06-B051.flac")
                        , (65, "Calung-Hi-06-B065.flac")
                        , (79, "Calung-Hi-06-B079.flac")
                        , (95, "Calung-Hi-06-B095.flac")
                        , (108, "Calung-Hi-06-B108.flac")
                        , (118, "Calung-Hi-06-B118.flac")
                        , (127, "Calung-Hi-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (72.17, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (32, "Calung-Hi-07-A032.flac")
                        , (45, "Calung-Hi-07-A045.flac")
                        , (57, "Calung-Hi-07-A057.flac")
                        , (68, "Calung-Hi-07-A068.flac")
                        , (79, "Calung-Hi-07-A079.flac")
                        , (89, "Calung-Hi-07-A089.flac")
                        , (100, "Calung-Hi-07-A100.flac")
                        , (109, "Calung-Hi-07-A109.flac")
                        , (119, "Calung-Hi-07-A119.flac")
                        , (127, "Calung-Hi-07-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "Calung-Hi-07-B021.flac")
                        , (37, "Calung-Hi-07-B037.flac")
                        , (50, "Calung-Hi-07-B050.flac")
                        , (61, "Calung-Hi-07-B061.flac")
                        , (74, "Calung-Hi-07-B074.flac")
                        , (86, "Calung-Hi-07-B086.flac")
                        , (97, "Calung-Hi-07-B097.flac")
                        , (108, "Calung-Hi-07-B108.flac")
                        , (119, "Calung-Hi-07-B119.flac")
                        , (127, "Calung-Hi-07-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (62.33, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (33, "Calung-HiD-01-A033.flac")
                        , (49, "Calung-HiD-01-A049.flac")
                        , (63, "Calung-HiD-01-A063.flac")
                        , (74, "Calung-HiD-01-A074.flac")
                        , (88, "Calung-HiD-01-A088.flac")
                        , (104, "Calung-HiD-01-A104.flac")
                        , (118, "Calung-HiD-01-A118.flac")
                        , (127, "Calung-HiD-01-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (29, "Calung-HiD-01-B029.flac")
                        , (41, "Calung-HiD-01-B041.flac")
                        , (55, "Calung-HiD-01-B055.flac")
                        , (68, "Calung-HiD-01-B068.flac")
                        , (79, "Calung-HiD-01-B079.flac")
                        , (94, "Calung-HiD-01-B094.flac")
                        , (111, "Calung-HiD-01-B111.flac")
                        , (127, "Calung-HiD-01-B127.flac")
                        ]
                    )
                    ]
                )
                , (63.5, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (45, "Calung-HiD-02-A045.flac")
                        , (57, "Calung-HiD-02-A057.flac")
                        , (71, "Calung-HiD-02-A071.flac")
                        , (86, "Calung-HiD-02-A086.flac")
                        , (103, "Calung-HiD-02-A103.flac")
                        , (118, "Calung-HiD-02-A118.flac")
                        , (127, "Calung-HiD-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (47, "Calung-HiD-02-B047.flac")
                        , (63, "Calung-HiD-02-B063.flac")
                        , (82, "Calung-HiD-02-B082.flac")
                        , (101, "Calung-HiD-02-B101.flac")
                        , (117, "Calung-HiD-02-B117.flac")
                        , (127, "Calung-HiD-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (65.06, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (28, "Calung-HiD-03-A028.flac")
                        , (39, "Calung-HiD-03-A039.flac")
                        , (50, "Calung-HiD-03-A050.flac")
                        , (59, "Calung-HiD-03-A059.flac")
                        , (70, "Calung-HiD-03-A070.flac")
                        , (82, "Calung-HiD-03-A082.flac")
                        , (93, "Calung-HiD-03-A093.flac")
                        , (103, "Calung-HiD-03-A103.flac")
                        , (111, "Calung-HiD-03-A111.flac")
                        , (120, "Calung-HiD-03-A120.flac")
                        , (127, "Calung-HiD-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (34, "Calung-HiD-03-B034.flac")
                        , (45, "Calung-HiD-03-B045.flac")
                        , (53, "Calung-HiD-03-B053.flac")
                        , (63, "Calung-HiD-03-B063.flac")
                        , (75, "Calung-HiD-03-B075.flac")
                        , (87, "Calung-HiD-03-B087.flac")
                        , (98, "Calung-HiD-03-B098.flac")
                        , (107, "Calung-HiD-03-B107.flac")
                        , (114, "Calung-HiD-03-B114.flac")
                        , (120, "Calung-HiD-03-B120.flac")
                        , (127, "Calung-HiD-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (67.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (28, "Calung-HiD-04-A028.flac")
                        , (41, "Calung-HiD-04-A041.flac")
                        , (54, "Calung-HiD-04-A054.flac")
                        , (68, "Calung-HiD-04-A068.flac")
                        , (81, "Calung-HiD-04-A081.flac")
                        , (92, "Calung-HiD-04-A092.flac")
                        , (102, "Calung-HiD-04-A102.flac")
                        , (112, "Calung-HiD-04-A112.flac")
                        , (120, "Calung-HiD-04-A120.flac")
                        , (127, "Calung-HiD-04-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "Calung-HiD-04-B021.flac")
                        , (36, "Calung-HiD-04-B036.flac")
                        , (48, "Calung-HiD-04-B048.flac")
                        , (60, "Calung-HiD-04-B060.flac")
                        , (73, "Calung-HiD-04-B073.flac")
                        , (86, "Calung-HiD-04-B086.flac")
                        , (98, "Calung-HiD-04-B098.flac")
                        , (109, "Calung-HiD-04-B109.flac")
                        , (119, "Calung-HiD-04-B119.flac")
                        , (127, "Calung-HiD-04-B127.flac")
                        ]
                    )
                    ]
                )
                , (69.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (17, "Calung-HiD-05-A017.flac")
                        , (29, "Calung-HiD-05-A029.flac")
                        , (43, "Calung-HiD-05-A043.flac")
                        , (57, "Calung-HiD-05-A057.flac")
                        , (70, "Calung-HiD-05-A070.flac")
                        , (80, "Calung-HiD-05-A080.flac")
                        , (90, "Calung-HiD-05-A090.flac")
                        , (101, "Calung-HiD-05-A101.flac")
                        , (111, "Calung-HiD-05-A111.flac")
                        , (120, "Calung-HiD-05-A120.flac")
                        , (127, "Calung-HiD-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Calung-HiD-05-B027.flac")
                        , (41, "Calung-HiD-05-B041.flac")
                        , (57, "Calung-HiD-05-B057.flac")
                        , (75, "Calung-HiD-05-B075.flac")
                        , (89, "Calung-HiD-05-B089.flac")
                        , (99, "Calung-HiD-05-B099.flac")
                        , (110, "Calung-HiD-05-B110.flac")
                        , (120, "Calung-HiD-05-B120.flac")
                        , (127, "Calung-HiD-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.39, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (34, "Calung-HiD-06-A034.flac")
                        , (50, "Calung-HiD-06-A050.flac")
                        , (63, "Calung-HiD-06-A063.flac")
                        , (79, "Calung-HiD-06-A079.flac")
                        , (100, "Calung-HiD-06-A100.flac")
                        , (117, "Calung-HiD-06-A117.flac")
                        , (127, "Calung-HiD-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (33, "Calung-HiD-06-B033.flac")
                        , (50, "Calung-HiD-06-B050.flac")
                        , (65, "Calung-HiD-06-B065.flac")
                        , (88, "Calung-HiD-06-B088.flac")
                        , (108, "Calung-HiD-06-B108.flac")
                        , (120, "Calung-HiD-06-B120.flac")
                        , (127, "Calung-HiD-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (72.17, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (36, "Calung-HiD-07-A036.flac")
                        , (53, "Calung-HiD-07-A053.flac")
                        , (69, "Calung-HiD-07-A069.flac")
                        , (79, "Calung-HiD-07-A079.flac")
                        , (88, "Calung-HiD-07-A088.flac")
                        , (98, "Calung-HiD-07-A098.flac")
                        , (107, "Calung-HiD-07-A107.flac")
                        , (114, "Calung-HiD-07-A114.flac")
                        , (120, "Calung-HiD-07-A120.flac")
                        , (127, "Calung-HiD-07-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (37, "Calung-HiD-07-B037.flac")
                        , (56, "Calung-HiD-07-B056.flac")
                        , (73, "Calung-HiD-07-B073.flac")
                        , (84, "Calung-HiD-07-B084.flac")
                        , (94, "Calung-HiD-07-B094.flac")
                        , (103, "Calung-HiD-07-B103.flac")
                        , (112, "Calung-HiD-07-B112.flac")
                        , (120, "Calung-HiD-07-B120.flac")
                        , (127, "Calung-HiD-07-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        ]
    )
    , (Penyacah, Map.fromAscList
        [ (Umbang, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (74.13, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (37, "Penyacah-Lo-1-A037.flac")
                        , (59, "Penyacah-Lo-1-A059.flac")
                        , (77, "Penyacah-Lo-1-A077.flac")
                        , (94, "Penyacah-Lo-1-A094.flac")
                        , (108, "Penyacah-Lo-1-A108.flac")
                        , (119, "Penyacah-Lo-1-A119.flac")
                        , (127, "Penyacah-Lo-1-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (40, "Penyacah-Lo-1-B040.flac")
                        , (64, "Penyacah-Lo-1-B064.flac")
                        , (90, "Penyacah-Lo-1-B090.flac")
                        , (108, "Penyacah-Lo-1-B108.flac")
                        , (119, "Penyacah-Lo-1-B119.flac")
                        , (127, "Penyacah-Lo-1-B127.flac")
                        ]
                    )
                    ]
                )
                , (75.31, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (33, "Penyacah-Lo-2-A033.flac")
                        , (52, "Penyacah-Lo-2-A052.flac")
                        , (65, "Penyacah-Lo-2-A065.flac")
                        , (87, "Penyacah-Lo-2-A087.flac")
                        , (108, "Penyacah-Lo-2-A108.flac")
                        , (118, "Penyacah-Lo-2-A118.flac")
                        , (127, "Penyacah-Lo-2-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (30, "Penyacah-Lo-2-B030.flac")
                        , (54, "Penyacah-Lo-2-B054.flac")
                        , (74, "Penyacah-Lo-2-B074.flac")
                        , (91, "Penyacah-Lo-2-B091.flac")
                        , (106, "Penyacah-Lo-2-B106.flac")
                        , (118, "Penyacah-Lo-2-B118.flac")
                        , (127, "Penyacah-Lo-2-B127.flac")
                        ]
                    )
                    ]
                )
                , (76.88, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "Penyacah-Lo-3-A024.flac")
                        , (36, "Penyacah-Lo-3-A036.flac")
                        , (49, "Penyacah-Lo-3-A049.flac")
                        , (65, "Penyacah-Lo-3-A065.flac")
                        , (81, "Penyacah-Lo-3-A081.flac")
                        , (97, "Penyacah-Lo-3-A097.flac")
                        , (109, "Penyacah-Lo-3-A109.flac")
                        , (119, "Penyacah-Lo-3-A119.flac")
                        , (127, "Penyacah-Lo-3-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (30, "Penyacah-Lo-3-B030.flac")
                        , (54, "Penyacah-Lo-3-B054.flac")
                        , (76, "Penyacah-Lo-3-B076.flac")
                        , (95, "Penyacah-Lo-3-B095.flac")
                        , (110, "Penyacah-Lo-3-B110.flac")
                        , (120, "Penyacah-Lo-3-B120.flac")
                        , (127, "Penyacah-Lo-3-B127.flac")
                        ]
                    )
                    ]
                )
                , (79.57, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (30, "Penyacah-Lo-4-A030.flac")
                        , (49, "Penyacah-Lo-4-A049.flac")
                        , (64, "Penyacah-Lo-4-A064.flac")
                        , (76, "Penyacah-Lo-4-A076.flac")
                        , (89, "Penyacah-Lo-4-A089.flac")
                        , (101, "Penyacah-Lo-4-A101.flac")
                        , (112, "Penyacah-Lo-4-A112.flac")
                        , (121, "Penyacah-Lo-4-A121.flac")
                        , (127, "Penyacah-Lo-4-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Penyacah-Lo-4-B031.flac")
                        , (50, "Penyacah-Lo-4-B050.flac")
                        , (67, "Penyacah-Lo-4-B067.flac")
                        , (83, "Penyacah-Lo-4-B083.flac")
                        , (95, "Penyacah-Lo-4-B095.flac")
                        , (108, "Penyacah-Lo-4-B108.flac")
                        , (120, "Penyacah-Lo-4-B120.flac")
                        , (127, "Penyacah-Lo-4-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.09, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (22, "Penyacah-Lo-5-A022.flac")
                        , (37, "Penyacah-Lo-5-A037.flac")
                        , (52, "Penyacah-Lo-5-A052.flac")
                        , (65, "Penyacah-Lo-5-A065.flac")
                        , (77, "Penyacah-Lo-5-A077.flac")
                        , (88, "Penyacah-Lo-5-A088.flac")
                        , (99, "Penyacah-Lo-5-A099.flac")
                        , (111, "Penyacah-Lo-5-A111.flac")
                        , (120, "Penyacah-Lo-5-A120.flac")
                        , (127, "Penyacah-Lo-5-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (32, "Penyacah-Lo-5-B032.flac")
                        , (50, "Penyacah-Lo-5-B050.flac")
                        , (61, "Penyacah-Lo-5-B061.flac")
                        , (75, "Penyacah-Lo-5-B075.flac")
                        , (88, "Penyacah-Lo-5-B088.flac")
                        , (101, "Penyacah-Lo-5-B101.flac")
                        , (112, "Penyacah-Lo-5-B112.flac")
                        , (120, "Penyacah-Lo-5-B120.flac")
                        , (127, "Penyacah-Lo-5-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.29, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (45, "Penyacah-Lo-6-A045.flac")
                        , (64, "Penyacah-Lo-6-A064.flac")
                        , (77, "Penyacah-Lo-6-A077.flac")
                        , (89, "Penyacah-Lo-6-A089.flac")
                        , (102, "Penyacah-Lo-6-A102.flac")
                        , (112, "Penyacah-Lo-6-A112.flac")
                        , (120, "Penyacah-Lo-6-A120.flac")
                        , (127, "Penyacah-Lo-6-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Penyacah-Lo-6-B031.flac")
                        , (52, "Penyacah-Lo-6-B052.flac")
                        , (69, "Penyacah-Lo-6-B069.flac")
                        , (82, "Penyacah-Lo-6-B082.flac")
                        , (93, "Penyacah-Lo-6-B093.flac")
                        , (102, "Penyacah-Lo-6-B102.flac")
                        , (112, "Penyacah-Lo-6-B112.flac")
                        , (120, "Penyacah-Lo-6-B120.flac")
                        , (127, "Penyacah-Lo-6-B127.flac")
                        ]
                    )
                    ]
                )
                , (84.08, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Penyacah-Lo-7-A021.flac")
                        , (38, "Penyacah-Lo-7-A038.flac")
                        , (52, "Penyacah-Lo-7-A052.flac")
                        , (66, "Penyacah-Lo-7-A066.flac")
                        , (79, "Penyacah-Lo-7-A079.flac")
                        , (90, "Penyacah-Lo-7-A090.flac")
                        , (100, "Penyacah-Lo-7-A100.flac")
                        , (110, "Penyacah-Lo-7-A110.flac")
                        , (120, "Penyacah-Lo-7-A120.flac")
                        , (127, "Penyacah-Lo-7-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (30, "Penyacah-Lo-7-B030.flac")
                        , (45, "Penyacah-Lo-7-B045.flac")
                        , (58, "Penyacah-Lo-7-B058.flac")
                        , (70, "Penyacah-Lo-7-B070.flac")
                        , (85, "Penyacah-Lo-7-B085.flac")
                        , (99, "Penyacah-Lo-7-B099.flac")
                        , (110, "Penyacah-Lo-7-B110.flac")
                        , (120, "Penyacah-Lo-7-B120.flac")
                        , (127, "Penyacah-Lo-7-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (74.13, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (33, "Penyacah-LoD-1-A033.flac")
                        , (49, "Penyacah-LoD-1-A049.flac")
                        , (66, "Penyacah-LoD-1-A066.flac")
                        , (81, "Penyacah-LoD-1-A081.flac")
                        , (96, "Penyacah-LoD-1-A096.flac")
                        , (110, "Penyacah-LoD-1-A110.flac")
                        , (119, "Penyacah-LoD-1-A119.flac")
                        , (127, "Penyacah-LoD-1-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Penyacah-LoD-1-B024.flac")
                        , (44, "Penyacah-LoD-1-B044.flac")
                        , (63, "Penyacah-LoD-1-B063.flac")
                        , (79, "Penyacah-LoD-1-B079.flac")
                        , (96, "Penyacah-LoD-1-B096.flac")
                        , (109, "Penyacah-LoD-1-B109.flac")
                        , (119, "Penyacah-LoD-1-B119.flac")
                        , (127, "Penyacah-LoD-1-B127.flac")
                        ]
                    )
                    ]
                )
                , (75.31, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "Penyacah-LoD-2-A024.flac")
                        , (43, "Penyacah-LoD-2-A043.flac")
                        , (60, "Penyacah-LoD-2-A060.flac")
                        , (77, "Penyacah-LoD-2-A077.flac")
                        , (93, "Penyacah-LoD-2-A093.flac")
                        , (108, "Penyacah-LoD-2-A108.flac")
                        , (120, "Penyacah-LoD-2-A120.flac")
                        , (127, "Penyacah-LoD-2-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (38, "Penyacah-LoD-2-B038.flac")
                        , (56, "Penyacah-LoD-2-B056.flac")
                        , (75, "Penyacah-LoD-2-B075.flac")
                        , (92, "Penyacah-LoD-2-B092.flac")
                        , (106, "Penyacah-LoD-2-B106.flac")
                        , (118, "Penyacah-LoD-2-B118.flac")
                        , (127, "Penyacah-LoD-2-B127.flac")
                        ]
                    )
                    ]
                )
                , (76.88, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (30, "Penyacah-LoD-3-A030.flac")
                        , (52, "Penyacah-LoD-3-A052.flac")
                        , (70, "Penyacah-LoD-3-A070.flac")
                        , (89, "Penyacah-LoD-3-A089.flac")
                        , (107, "Penyacah-LoD-3-A107.flac")
                        , (119, "Penyacah-LoD-3-A119.flac")
                        , (127, "Penyacah-LoD-3-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (45, "Penyacah-LoD-3-B045.flac")
                        , (69, "Penyacah-LoD-3-B069.flac")
                        , (88, "Penyacah-LoD-3-B088.flac")
                        , (106, "Penyacah-LoD-3-B106.flac")
                        , (118, "Penyacah-LoD-3-B118.flac")
                        , (127, "Penyacah-LoD-3-B127.flac")
                        ]
                    )
                    ]
                )
                , (79.57, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (38, "Penyacah-LoD-4-A038.flac")
                        , (54, "Penyacah-LoD-4-A054.flac")
                        , (68, "Penyacah-LoD-4-A068.flac")
                        , (81, "Penyacah-LoD-4-A081.flac")
                        , (95, "Penyacah-LoD-4-A095.flac")
                        , (108, "Penyacah-LoD-4-A108.flac")
                        , (119, "Penyacah-LoD-4-A119.flac")
                        , (127, "Penyacah-LoD-4-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (32, "Penyacah-LoD-4-B032.flac")
                        , (46, "Penyacah-LoD-4-B046.flac")
                        , (61, "Penyacah-LoD-4-B061.flac")
                        , (73, "Penyacah-LoD-4-B073.flac")
                        , (84, "Penyacah-LoD-4-B084.flac")
                        , (96, "Penyacah-LoD-4-B096.flac")
                        , (108, "Penyacah-LoD-4-B108.flac")
                        , (119, "Penyacah-LoD-4-B119.flac")
                        , (127, "Penyacah-LoD-4-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.09, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (32, "Penyacah-LoD-5-A032.flac")
                        , (45, "Penyacah-LoD-5-A045.flac")
                        , (59, "Penyacah-LoD-5-A059.flac")
                        , (74, "Penyacah-LoD-5-A074.flac")
                        , (87, "Penyacah-LoD-5-A087.flac")
                        , (99, "Penyacah-LoD-5-A099.flac")
                        , (110, "Penyacah-LoD-5-A110.flac")
                        , (120, "Penyacah-LoD-5-A120.flac")
                        , (127, "Penyacah-LoD-5-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "Penyacah-LoD-5-B026.flac")
                        , (39, "Penyacah-LoD-5-B039.flac")
                        , (53, "Penyacah-LoD-5-B053.flac")
                        , (68, "Penyacah-LoD-5-B068.flac")
                        , (82, "Penyacah-LoD-5-B082.flac")
                        , (97, "Penyacah-LoD-5-B097.flac")
                        , (110, "Penyacah-LoD-5-B110.flac")
                        , (120, "Penyacah-LoD-5-B120.flac")
                        , (127, "Penyacah-LoD-5-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.29, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (41, "Penyacah-LoD-6-A041.flac")
                        , (56, "Penyacah-LoD-6-A056.flac")
                        , (70, "Penyacah-LoD-6-A070.flac")
                        , (86, "Penyacah-LoD-6-A086.flac")
                        , (99, "Penyacah-LoD-6-A099.flac")
                        , (110, "Penyacah-LoD-6-A110.flac")
                        , (119, "Penyacah-LoD-6-A119.flac")
                        , (127, "Penyacah-LoD-6-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (30, "Penyacah-LoD-6-B030.flac")
                        , (48, "Penyacah-LoD-6-B048.flac")
                        , (64, "Penyacah-LoD-6-B064.flac")
                        , (80, "Penyacah-LoD-6-B080.flac")
                        , (96, "Penyacah-LoD-6-B096.flac")
                        , (109, "Penyacah-LoD-6-B109.flac")
                        , (119, "Penyacah-LoD-6-B119.flac")
                        , (127, "Penyacah-LoD-6-B127.flac")
                        ]
                    )
                    ]
                )
                , (84.08, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (54, "Penyacah-LoD-7-A054.flac")
                        , (77, "Penyacah-LoD-7-A077.flac")
                        , (96, "Penyacah-LoD-7-A096.flac")
                        , (109, "Penyacah-LoD-7-A109.flac")
                        , (120, "Penyacah-LoD-7-A120.flac")
                        , (127, "Penyacah-LoD-7-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (38, "Penyacah-LoD-7-B038.flac")
                        , (63, "Penyacah-LoD-7-B063.flac")
                        , (85, "Penyacah-LoD-7-B085.flac")
                        , (104, "Penyacah-LoD-7-B104.flac")
                        , (120, "Penyacah-LoD-7-B120.flac")
                        , (127, "Penyacah-LoD-7-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        , (Isep, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (74.34, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (36, "Penyacah-Hi-1-A036.flac")
                        , (55, "Penyacah-Hi-1-A055.flac")
                        , (73, "Penyacah-Hi-1-A073.flac")
                        , (91, "Penyacah-Hi-1-A091.flac")
                        , (107, "Penyacah-Hi-1-A107.flac")
                        , (118, "Penyacah-Hi-1-A118.flac")
                        , (127, "Penyacah-Hi-1-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Penyacah-Hi-1-B024.flac")
                        , (42, "Penyacah-Hi-1-B042.flac")
                        , (60, "Penyacah-Hi-1-B060.flac")
                        , (77, "Penyacah-Hi-1-B077.flac")
                        , (94, "Penyacah-Hi-1-B094.flac")
                        , (109, "Penyacah-Hi-1-B109.flac")
                        , (121, "Penyacah-Hi-1-B121.flac")
                        , (127, "Penyacah-Hi-1-B127.flac")
                        ]
                    )
                    ]
                )
                , (75.5, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (50, "Penyacah-Hi-2-A050.flac")
                        , (72, "Penyacah-Hi-2-A072.flac")
                        , (91, "Penyacah-Hi-2-A091.flac")
                        , (107, "Penyacah-Hi-2-A107.flac")
                        , (119, "Penyacah-Hi-2-A119.flac")
                        , (127, "Penyacah-Hi-2-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (36, "Penyacah-Hi-2-B036.flac")
                        , (60, "Penyacah-Hi-2-B060.flac")
                        , (82, "Penyacah-Hi-2-B082.flac")
                        , (100, "Penyacah-Hi-2-B100.flac")
                        , (116, "Penyacah-Hi-2-B116.flac")
                        , (127, "Penyacah-Hi-2-B127.flac")
                        ]
                    )
                    ]
                )
                , (77.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "Penyacah-Hi-3-A024.flac")
                        , (45, "Penyacah-Hi-3-A045.flac")
                        , (69, "Penyacah-Hi-3-A069.flac")
                        , (90, "Penyacah-Hi-3-A090.flac")
                        , (105, "Penyacah-Hi-3-A105.flac")
                        , (117, "Penyacah-Hi-3-A117.flac")
                        , (127, "Penyacah-Hi-3-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (36, "Penyacah-Hi-3-B036.flac")
                        , (59, "Penyacah-Hi-3-B059.flac")
                        , (78, "Penyacah-Hi-3-B078.flac")
                        , (92, "Penyacah-Hi-3-B092.flac")
                        , (106, "Penyacah-Hi-3-B106.flac")
                        , (118, "Penyacah-Hi-3-B118.flac")
                        , (127, "Penyacah-Hi-3-B127.flac")
                        ]
                    )
                    ]
                )
                , (79.73, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Penyacah-Hi-4-A023.flac")
                        , (36, "Penyacah-Hi-4-A036.flac")
                        , (51, "Penyacah-Hi-4-A051.flac")
                        , (65, "Penyacah-Hi-4-A065.flac")
                        , (81, "Penyacah-Hi-4-A081.flac")
                        , (97, "Penyacah-Hi-4-A097.flac")
                        , (110, "Penyacah-Hi-4-A110.flac")
                        , (120, "Penyacah-Hi-4-A120.flac")
                        , (127, "Penyacah-Hi-4-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (14, "Penyacah-Hi-4-B014.flac")
                        , (27, "Penyacah-Hi-4-B027.flac")
                        , (41, "Penyacah-Hi-4-B041.flac")
                        , (57, "Penyacah-Hi-4-B057.flac")
                        , (73, "Penyacah-Hi-4-B073.flac")
                        , (87, "Penyacah-Hi-4-B087.flac")
                        , (100, "Penyacah-Hi-4-B100.flac")
                        , (112, "Penyacah-Hi-4-B112.flac")
                        , (121, "Penyacah-Hi-4-B121.flac")
                        , (127, "Penyacah-Hi-4-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.22, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Penyacah-Hi-5-A023.flac")
                        , (37, "Penyacah-Hi-5-A037.flac")
                        , (53, "Penyacah-Hi-5-A053.flac")
                        , (69, "Penyacah-Hi-5-A069.flac")
                        , (83, "Penyacah-Hi-5-A083.flac")
                        , (97, "Penyacah-Hi-5-A097.flac")
                        , (110, "Penyacah-Hi-5-A110.flac")
                        , (120, "Penyacah-Hi-5-A120.flac")
                        , (127, "Penyacah-Hi-5-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Penyacah-Hi-5-B031.flac")
                        , (46, "Penyacah-Hi-5-B046.flac")
                        , (64, "Penyacah-Hi-5-B064.flac")
                        , (81, "Penyacah-Hi-5-B081.flac")
                        , (94, "Penyacah-Hi-5-B094.flac")
                        , (105, "Penyacah-Hi-5-B105.flac")
                        , (114, "Penyacah-Hi-5-B114.flac")
                        , (120, "Penyacah-Hi-5-B120.flac")
                        , (127, "Penyacah-Hi-5-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.41, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (30, "Penyacah-Hi-6-A030.flac")
                        , (54, "Penyacah-Hi-6-A054.flac")
                        , (69, "Penyacah-Hi-6-A069.flac")
                        , (81, "Penyacah-Hi-6-A081.flac")
                        , (93, "Penyacah-Hi-6-A093.flac")
                        , (108, "Penyacah-Hi-6-A108.flac")
                        , (120, "Penyacah-Hi-6-A120.flac")
                        , (127, "Penyacah-Hi-6-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (39, "Penyacah-Hi-6-B039.flac")
                        , (55, "Penyacah-Hi-6-B055.flac")
                        , (69, "Penyacah-Hi-6-B069.flac")
                        , (81, "Penyacah-Hi-6-B081.flac")
                        , (93, "Penyacah-Hi-6-B093.flac")
                        , (107, "Penyacah-Hi-6-B107.flac")
                        , (119, "Penyacah-Hi-6-B119.flac")
                        , (127, "Penyacah-Hi-6-B127.flac")
                        ]
                    )
                    ]
                )
                , (84.19, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (27, "Penyacah-Hi-7-A027.flac")
                        , (43, "Penyacah-Hi-7-A043.flac")
                        , (59, "Penyacah-Hi-7-A059.flac")
                        , (76, "Penyacah-Hi-7-A076.flac")
                        , (90, "Penyacah-Hi-7-A090.flac")
                        , (100, "Penyacah-Hi-7-A100.flac")
                        , (111, "Penyacah-Hi-7-A111.flac")
                        , (119, "Penyacah-Hi-7-A119.flac")
                        , (127, "Penyacah-Hi-7-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (34, "Penyacah-Hi-7-B034.flac")
                        , (52, "Penyacah-Hi-7-B052.flac")
                        , (70, "Penyacah-Hi-7-B070.flac")
                        , (85, "Penyacah-Hi-7-B085.flac")
                        , (96, "Penyacah-Hi-7-B096.flac")
                        , (108, "Penyacah-Hi-7-B108.flac")
                        , (120, "Penyacah-Hi-7-B120.flac")
                        , (127, "Penyacah-Hi-7-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (74.34, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (29, "Penyacah-HiD-1-A029.flac")
                        , (54, "Penyacah-HiD-1-A054.flac")
                        , (70, "Penyacah-HiD-1-A070.flac")
                        , (83, "Penyacah-HiD-1-A083.flac")
                        , (96, "Penyacah-HiD-1-A096.flac")
                        , (109, "Penyacah-HiD-1-A109.flac")
                        , (119, "Penyacah-HiD-1-A119.flac")
                        , (127, "Penyacah-HiD-1-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (48, "Penyacah-HiD-1-B048.flac")
                        , (66, "Penyacah-HiD-1-B066.flac")
                        , (81, "Penyacah-HiD-1-B081.flac")
                        , (94, "Penyacah-HiD-1-B094.flac")
                        , (107, "Penyacah-HiD-1-B107.flac")
                        , (119, "Penyacah-HiD-1-B119.flac")
                        , (127, "Penyacah-HiD-1-B127.flac")
                        ]
                    )
                    ]
                )
                , (75.5, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Penyacah-HiD-2-A021.flac")
                        , (40, "Penyacah-HiD-2-A040.flac")
                        , (57, "Penyacah-HiD-2-A057.flac")
                        , (73, "Penyacah-HiD-2-A073.flac")
                        , (86, "Penyacah-HiD-2-A086.flac")
                        , (102, "Penyacah-HiD-2-A102.flac")
                        , (118, "Penyacah-HiD-2-A118.flac")
                        , (127, "Penyacah-HiD-2-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Penyacah-HiD-2-B027.flac")
                        , (47, "Penyacah-HiD-2-B047.flac")
                        , (65, "Penyacah-HiD-2-B065.flac")
                        , (79, "Penyacah-HiD-2-B079.flac")
                        , (93, "Penyacah-HiD-2-B093.flac")
                        , (108, "Penyacah-HiD-2-B108.flac")
                        , (119, "Penyacah-HiD-2-B119.flac")
                        , (127, "Penyacah-HiD-2-B127.flac")
                        ]
                    )
                    ]
                )
                , (77.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (26, "Penyacah-HiD-3-A026.flac")
                        , (56, "Penyacah-HiD-3-A056.flac")
                        , (71, "Penyacah-HiD-3-A071.flac")
                        , (85, "Penyacah-HiD-3-A085.flac")
                        , (98, "Penyacah-HiD-3-A098.flac")
                        , (110, "Penyacah-HiD-3-A110.flac")
                        , (119, "Penyacah-HiD-3-A119.flac")
                        , (127, "Penyacah-HiD-3-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (45, "Penyacah-HiD-3-B045.flac")
                        , (66, "Penyacah-HiD-3-B066.flac")
                        , (84, "Penyacah-HiD-3-B084.flac")
                        , (97, "Penyacah-HiD-3-B097.flac")
                        , (110, "Penyacah-HiD-3-B110.flac")
                        , (119, "Penyacah-HiD-3-B119.flac")
                        , (127, "Penyacah-HiD-3-B127.flac")
                        ]
                    )
                    ]
                )
                , (79.73, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Penyacah-HiD-4-A025.flac")
                        , (55, "Penyacah-HiD-4-A055.flac")
                        , (74, "Penyacah-HiD-4-A074.flac")
                        , (89, "Penyacah-HiD-4-A089.flac")
                        , (100, "Penyacah-HiD-4-A100.flac")
                        , (111, "Penyacah-HiD-4-A111.flac")
                        , (120, "Penyacah-HiD-4-A120.flac")
                        , (127, "Penyacah-HiD-4-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (48, "Penyacah-HiD-4-B048.flac")
                        , (66, "Penyacah-HiD-4-B066.flac")
                        , (83, "Penyacah-HiD-4-B083.flac")
                        , (99, "Penyacah-HiD-4-B099.flac")
                        , (110, "Penyacah-HiD-4-B110.flac")
                        , (119, "Penyacah-HiD-4-B119.flac")
                        , (127, "Penyacah-HiD-4-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.22, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "Penyacah-HiD-5-A024.flac")
                        , (40, "Penyacah-HiD-5-A040.flac")
                        , (53, "Penyacah-HiD-5-A053.flac")
                        , (65, "Penyacah-HiD-5-A065.flac")
                        , (77, "Penyacah-HiD-5-A077.flac")
                        , (92, "Penyacah-HiD-5-A092.flac")
                        , (107, "Penyacah-HiD-5-A107.flac")
                        , (118, "Penyacah-HiD-5-A118.flac")
                        , (127, "Penyacah-HiD-5-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (37, "Penyacah-HiD-5-B037.flac")
                        , (53, "Penyacah-HiD-5-B053.flac")
                        , (66, "Penyacah-HiD-5-B066.flac")
                        , (78, "Penyacah-HiD-5-B078.flac")
                        , (90, "Penyacah-HiD-5-B090.flac")
                        , (101, "Penyacah-HiD-5-B101.flac")
                        , (110, "Penyacah-HiD-5-B110.flac")
                        , (119, "Penyacah-HiD-5-B119.flac")
                        , (127, "Penyacah-HiD-5-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.41, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (40, "Penyacah-HiD-6-A040.flac")
                        , (65, "Penyacah-HiD-6-A065.flac")
                        , (88, "Penyacah-HiD-6-A088.flac")
                        , (103, "Penyacah-HiD-6-A103.flac")
                        , (117, "Penyacah-HiD-6-A117.flac")
                        , (127, "Penyacah-HiD-6-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (35, "Penyacah-HiD-6-B035.flac")
                        , (54, "Penyacah-HiD-6-B054.flac")
                        , (69, "Penyacah-HiD-6-B069.flac")
                        , (85, "Penyacah-HiD-6-B085.flac")
                        , (101, "Penyacah-HiD-6-B101.flac")
                        , (117, "Penyacah-HiD-6-B117.flac")
                        , (127, "Penyacah-HiD-6-B127.flac")
                        ]
                    )
                    ]
                )
                , (84.19, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "Penyacah-HiD-7-A031.flac")
                        , (42, "Penyacah-HiD-7-A042.flac")
                        , (58, "Penyacah-HiD-7-A058.flac")
                        , (74, "Penyacah-HiD-7-A074.flac")
                        , (85, "Penyacah-HiD-7-A085.flac")
                        , (94, "Penyacah-HiD-7-A094.flac")
                        , (103, "Penyacah-HiD-7-A103.flac")
                        , (112, "Penyacah-HiD-7-A112.flac")
                        , (120, "Penyacah-HiD-7-A120.flac")
                        , (127, "Penyacah-HiD-7-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Penyacah-HiD-7-B023.flac")
                        , (39, "Penyacah-HiD-7-B039.flac")
                        , (54, "Penyacah-HiD-7-B054.flac")
                        , (67, "Penyacah-HiD-7-B067.flac")
                        , (80, "Penyacah-HiD-7-B080.flac")
                        , (90, "Penyacah-HiD-7-B090.flac")
                        , (100, "Penyacah-HiD-7-B100.flac")
                        , (110, "Penyacah-HiD-7-B110.flac")
                        , (120, "Penyacah-HiD-7-B120.flac")
                        , (127, "Penyacah-HiD-7-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        ]
    )
    , (Pemade, Map.fromAscList
        [ (Umbang, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (63.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Pemade-Lo-02-A014.flac")
                        , (27, "Pemade-Lo-02-A027.flac")
                        , (43, "Pemade-Lo-02-A043.flac")
                        , (55, "Pemade-Lo-02-A055.flac")
                        , (67, "Pemade-Lo-02-A067.flac")
                        , (80, "Pemade-Lo-02-A080.flac")
                        , (94, "Pemade-Lo-02-A094.flac")
                        , (107, "Pemade-Lo-02-A107.flac")
                        , (119, "Pemade-Lo-02-A119.flac")
                        , (127, "Pemade-Lo-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (8, "Pemade-Lo-02-B008.flac")
                        , (20, "Pemade-Lo-02-B020.flac")
                        , (35, "Pemade-Lo-02-B035.flac")
                        , (50, "Pemade-Lo-02-B050.flac")
                        , (65, "Pemade-Lo-02-B065.flac")
                        , (79, "Pemade-Lo-02-B079.flac")
                        , (94, "Pemade-Lo-02-B094.flac")
                        , (106, "Pemade-Lo-02-B106.flac")
                        , (118, "Pemade-Lo-02-B118.flac")
                        , (127, "Pemade-Lo-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (64.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (13, "Pemade-Lo-03-A013.flac")
                        , (24, "Pemade-Lo-03-A024.flac")
                        , (34, "Pemade-Lo-03-A034.flac")
                        , (44, "Pemade-Lo-03-A044.flac")
                        , (54, "Pemade-Lo-03-A054.flac")
                        , (65, "Pemade-Lo-03-A065.flac")
                        , (77, "Pemade-Lo-03-A077.flac")
                        , (87, "Pemade-Lo-03-A087.flac")
                        , (100, "Pemade-Lo-03-A100.flac")
                        , (112, "Pemade-Lo-03-A112.flac")
                        , (121, "Pemade-Lo-03-A121.flac")
                        , (127, "Pemade-Lo-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (22, "Pemade-Lo-03-B022.flac")
                        , (45, "Pemade-Lo-03-B045.flac")
                        , (64, "Pemade-Lo-03-B064.flac")
                        , (82, "Pemade-Lo-03-B082.flac")
                        , (97, "Pemade-Lo-03-B097.flac")
                        , (110, "Pemade-Lo-03-B110.flac")
                        , (120, "Pemade-Lo-03-B120.flac")
                        , (127, "Pemade-Lo-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (68.93, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-Lo-05-A019.flac")
                        , (30, "Pemade-Lo-05-A030.flac")
                        , (41, "Pemade-Lo-05-A041.flac")
                        , (52, "Pemade-Lo-05-A052.flac")
                        , (63, "Pemade-Lo-05-A063.flac")
                        , (76, "Pemade-Lo-05-A076.flac")
                        , (93, "Pemade-Lo-05-A093.flac")
                        , (108, "Pemade-Lo-05-A108.flac")
                        , (119, "Pemade-Lo-05-A119.flac")
                        , (127, "Pemade-Lo-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Pemade-Lo-05-B019.flac")
                        , (30, "Pemade-Lo-05-B030.flac")
                        , (41, "Pemade-Lo-05-B041.flac")
                        , (57, "Pemade-Lo-05-B057.flac")
                        , (74, "Pemade-Lo-05-B074.flac")
                        , (86, "Pemade-Lo-05-B086.flac")
                        , (97, "Pemade-Lo-05-B097.flac")
                        , (108, "Pemade-Lo-05-B108.flac")
                        , (119, "Pemade-Lo-05-B119.flac")
                        , (127, "Pemade-Lo-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-Lo-06-A019.flac")
                        , (30, "Pemade-Lo-06-A030.flac")
                        , (41, "Pemade-Lo-06-A041.flac")
                        , (52, "Pemade-Lo-06-A052.flac")
                        , (63, "Pemade-Lo-06-A063.flac")
                        , (75, "Pemade-Lo-06-A075.flac")
                        , (90, "Pemade-Lo-06-A090.flac")
                        , (105, "Pemade-Lo-06-A105.flac")
                        , (119, "Pemade-Lo-06-A119.flac")
                        , (127, "Pemade-Lo-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Pemade-Lo-06-B019.flac")
                        , (30, "Pemade-Lo-06-B030.flac")
                        , (41, "Pemade-Lo-06-B041.flac")
                        , (52, "Pemade-Lo-06-B052.flac")
                        , (63, "Pemade-Lo-06-B063.flac")
                        , (76, "Pemade-Lo-06-B076.flac")
                        , (89, "Pemade-Lo-06-B089.flac")
                        , (105, "Pemade-Lo-06-B105.flac")
                        , (118, "Pemade-Lo-06-B118.flac")
                        , (127, "Pemade-Lo-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (74.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Pemade-Lo-11-A025.flac")
                        , (42, "Pemade-Lo-11-A042.flac")
                        , (58, "Pemade-Lo-11-A058.flac")
                        , (74, "Pemade-Lo-11-A074.flac")
                        , (92, "Pemade-Lo-11-A092.flac")
                        , (116, "Pemade-Lo-11-A116.flac")
                        , (127, "Pemade-Lo-11-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Pemade-Lo-11-B027.flac")
                        , (43, "Pemade-Lo-11-B043.flac")
                        , (59, "Pemade-Lo-11-B059.flac")
                        , (75, "Pemade-Lo-11-B075.flac")
                        , (91, "Pemade-Lo-11-B091.flac")
                        , (107, "Pemade-Lo-11-B107.flac")
                        , (119, "Pemade-Lo-11-B119.flac")
                        , (127, "Pemade-Lo-11-B127.flac")
                        ]
                    )
                    ]
                )
                , (75.33, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (13, "Pemade-Lo-12-A013.flac")
                        , (33, "Pemade-Lo-12-A033.flac")
                        , (54, "Pemade-Lo-12-A054.flac")
                        , (76, "Pemade-Lo-12-A076.flac")
                        , (96, "Pemade-Lo-12-A096.flac")
                        , (117, "Pemade-Lo-12-A117.flac")
                        , (127, "Pemade-Lo-12-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Pemade-Lo-12-B023.flac")
                        , (46, "Pemade-Lo-12-B046.flac")
                        , (68, "Pemade-Lo-12-B068.flac")
                        , (86, "Pemade-Lo-12-B086.flac")
                        , (102, "Pemade-Lo-12-B102.flac")
                        , (118, "Pemade-Lo-12-B118.flac")
                        , (127, "Pemade-Lo-12-B127.flac")
                        ]
                    )
                    ]
                )
                , (76.88, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-Lo-13-A019.flac")
                        , (37, "Pemade-Lo-13-A037.flac")
                        , (57, "Pemade-Lo-13-A057.flac")
                        , (78, "Pemade-Lo-13-A078.flac")
                        , (95, "Pemade-Lo-13-A095.flac")
                        , (109, "Pemade-Lo-13-A109.flac")
                        , (119, "Pemade-Lo-13-A119.flac")
                        , (127, "Pemade-Lo-13-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (13, "Pemade-Lo-13-B013.flac")
                        , (31, "Pemade-Lo-13-B031.flac")
                        , (51, "Pemade-Lo-13-B051.flac")
                        , (71, "Pemade-Lo-13-B071.flac")
                        , (88, "Pemade-Lo-13-B088.flac")
                        , (103, "Pemade-Lo-13-B103.flac")
                        , (118, "Pemade-Lo-13-B118.flac")
                        , (127, "Pemade-Lo-13-B127.flac")
                        ]
                    )
                    ]
                )
                , (79.55, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Pemade-Lo-14-A016.flac")
                        , (28, "Pemade-Lo-14-A028.flac")
                        , (41, "Pemade-Lo-14-A041.flac")
                        , (54, "Pemade-Lo-14-A054.flac")
                        , (68, "Pemade-Lo-14-A068.flac")
                        , (83, "Pemade-Lo-14-A083.flac")
                        , (95, "Pemade-Lo-14-A095.flac")
                        , (107, "Pemade-Lo-14-A107.flac")
                        , (119, "Pemade-Lo-14-A119.flac")
                        , (127, "Pemade-Lo-14-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (22, "Pemade-Lo-14-B022.flac")
                        , (35, "Pemade-Lo-14-B035.flac")
                        , (49, "Pemade-Lo-14-B049.flac")
                        , (63, "Pemade-Lo-14-B063.flac")
                        , (77, "Pemade-Lo-14-B077.flac")
                        , (91, "Pemade-Lo-14-B091.flac")
                        , (106, "Pemade-Lo-14-B106.flac")
                        , (119, "Pemade-Lo-14-B119.flac")
                        , (127, "Pemade-Lo-14-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.09, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (20, "Pemade-Lo-15-A020.flac")
                        , (39, "Pemade-Lo-15-A039.flac")
                        , (57, "Pemade-Lo-15-A057.flac")
                        , (74, "Pemade-Lo-15-A074.flac")
                        , (90, "Pemade-Lo-15-A090.flac")
                        , (105, "Pemade-Lo-15-A105.flac")
                        , (118, "Pemade-Lo-15-A118.flac")
                        , (127, "Pemade-Lo-15-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Pemade-Lo-15-B024.flac")
                        , (40, "Pemade-Lo-15-B040.flac")
                        , (58, "Pemade-Lo-15-B058.flac")
                        , (76, "Pemade-Lo-15-B076.flac")
                        , (93, "Pemade-Lo-15-B093.flac")
                        , (107, "Pemade-Lo-15-B107.flac")
                        , (119, "Pemade-Lo-15-B119.flac")
                        , (127, "Pemade-Lo-15-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.28, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Pemade-Lo-16-A016.flac")
                        , (32, "Pemade-Lo-16-A032.flac")
                        , (47, "Pemade-Lo-16-A047.flac")
                        , (62, "Pemade-Lo-16-A062.flac")
                        , (76, "Pemade-Lo-16-A076.flac")
                        , (90, "Pemade-Lo-16-A090.flac")
                        , (103, "Pemade-Lo-16-A103.flac")
                        , (112, "Pemade-Lo-16-A112.flac")
                        , (120, "Pemade-Lo-16-A120.flac")
                        , (127, "Pemade-Lo-16-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (9, "Pemade-Lo-16-B009.flac")
                        , (21, "Pemade-Lo-16-B021.flac")
                        , (33, "Pemade-Lo-16-B033.flac")
                        , (49, "Pemade-Lo-16-B049.flac")
                        , (63, "Pemade-Lo-16-B063.flac")
                        , (76, "Pemade-Lo-16-B076.flac")
                        , (91, "Pemade-Lo-16-B091.flac")
                        , (103, "Pemade-Lo-16-B103.flac")
                        , (117, "Pemade-Lo-16-B117.flac")
                        , (127, "Pemade-Lo-16-B127.flac")
                        ]
                    )
                    ]
                )
                , (84.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Pemade-Lo-17-A015.flac")
                        , (38, "Pemade-Lo-17-A038.flac")
                        , (62, "Pemade-Lo-17-A062.flac")
                        , (84, "Pemade-Lo-17-A084.flac")
                        , (101, "Pemade-Lo-17-A101.flac")
                        , (116, "Pemade-Lo-17-A116.flac")
                        , (127, "Pemade-Lo-17-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (19, "Pemade-Lo-17-B019.flac")
                        , (39, "Pemade-Lo-17-B039.flac")
                        , (60, "Pemade-Lo-17-B060.flac")
                        , (79, "Pemade-Lo-17-B079.flac")
                        , (95, "Pemade-Lo-17-B095.flac")
                        , (109, "Pemade-Lo-17-B109.flac")
                        , (120, "Pemade-Lo-17-B120.flac")
                        , (127, "Pemade-Lo-17-B127.flac")
                        ]
                    )
                    ]
                )
                , (86.22, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (17, "Pemade-Lo-21-A017.flac")
                        , (41, "Pemade-Lo-21-A041.flac")
                        , (59, "Pemade-Lo-21-A059.flac")
                        , (73, "Pemade-Lo-21-A073.flac")
                        , (88, "Pemade-Lo-21-A088.flac")
                        , (103, "Pemade-Lo-21-A103.flac")
                        , (116, "Pemade-Lo-21-A116.flac")
                        , (127, "Pemade-Lo-21-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (22, "Pemade-Lo-21-B022.flac")
                        , (41, "Pemade-Lo-21-B041.flac")
                        , (61, "Pemade-Lo-21-B061.flac")
                        , (79, "Pemade-Lo-21-B079.flac")
                        , (96, "Pemade-Lo-21-B096.flac")
                        , (109, "Pemade-Lo-21-B109.flac")
                        , (119, "Pemade-Lo-21-B119.flac")
                        , (127, "Pemade-Lo-21-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (63.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Pemade-LoD-02-XA023.flac")
                        , (50, "Pemade-LoD-02-XA050.flac")
                        , (76, "Pemade-LoD-02-XA076.flac")
                        , (100, "Pemade-LoD-02-XA100.flac")
                        , (117, "Pemade-LoD-02-XA117.flac")
                        , (127, "Pemade-LoD-02-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (37, "Pemade-LoD-02-XB037.flac")
                        , (60, "Pemade-LoD-02-XB060.flac")
                        , (80, "Pemade-LoD-02-XB080.flac")
                        , (99, "Pemade-LoD-02-XB099.flac")
                        , (115, "Pemade-LoD-02-XB115.flac")
                        , (127, "Pemade-LoD-02-XB127.flac")
                        ]
                    )
                    ]
                )
                , (64.7, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Pemade-LoD-03-XA016.flac")
                        , (38, "Pemade-LoD-03-XA038.flac")
                        , (59, "Pemade-LoD-03-XA059.flac")
                        , (83, "Pemade-LoD-03-XA083.flac")
                        , (107, "Pemade-LoD-03-XA107.flac")
                        , (127, "Pemade-LoD-03-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Pemade-LoD-03-XB024.flac")
                        , (44, "Pemade-LoD-03-XB044.flac")
                        , (63, "Pemade-LoD-03-XB063.flac")
                        , (82, "Pemade-LoD-03-XB082.flac")
                        , (101, "Pemade-LoD-03-XB101.flac")
                        , (117, "Pemade-LoD-03-XB117.flac")
                        , (127, "Pemade-LoD-03-XB127.flac")
                        ]
                    )
                    ]
                )
                , (68.93, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Pemade-LoD-05-XA014.flac")
                        , (34, "Pemade-LoD-05-XA034.flac")
                        , (53, "Pemade-LoD-05-XA053.flac")
                        , (74, "Pemade-LoD-05-XA074.flac")
                        , (95, "Pemade-LoD-05-XA095.flac")
                        , (114, "Pemade-LoD-05-XA114.flac")
                        , (127, "Pemade-LoD-05-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Pemade-LoD-05-XB023.flac")
                        , (41, "Pemade-LoD-05-XB041.flac")
                        , (59, "Pemade-LoD-05-XB059.flac")
                        , (80, "Pemade-LoD-05-XB080.flac")
                        , (104, "Pemade-LoD-05-XB104.flac")
                        , (119, "Pemade-LoD-05-XB119.flac")
                        , (127, "Pemade-LoD-05-XB127.flac")
                        ]
                    )
                    ]
                )
                , (70.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Pemade-LoD-06-XA016.flac")
                        , (35, "Pemade-LoD-06-XA035.flac")
                        , (56, "Pemade-LoD-06-XA056.flac")
                        , (79, "Pemade-LoD-06-XA079.flac")
                        , (102, "Pemade-LoD-06-XA102.flac")
                        , (118, "Pemade-LoD-06-XA118.flac")
                        , (127, "Pemade-LoD-06-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Pemade-LoD-06-XB023.flac")
                        , (41, "Pemade-LoD-06-XB041.flac")
                        , (59, "Pemade-LoD-06-XB059.flac")
                        , (77, "Pemade-LoD-06-XB077.flac")
                        , (95, "Pemade-LoD-06-XB095.flac")
                        , (113, "Pemade-LoD-06-XB113.flac")
                        , (127, "Pemade-LoD-06-XB127.flac")
                        ]
                    )
                    ]
                )
                , (74.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-LoD-11-XA019.flac")
                        , (47, "Pemade-LoD-11-XA047.flac")
                        , (72, "Pemade-LoD-11-XA072.flac")
                        , (97, "Pemade-LoD-11-XA097.flac")
                        , (116, "Pemade-LoD-11-XA116.flac")
                        , (127, "Pemade-LoD-11-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "Pemade-LoD-11-XB026.flac")
                        , (47, "Pemade-LoD-11-XB047.flac")
                        , (74, "Pemade-LoD-11-XB074.flac")
                        , (99, "Pemade-LoD-11-XB099.flac")
                        , (115, "Pemade-LoD-11-XB115.flac")
                        , (127, "Pemade-LoD-11-XB127.flac")
                        ]
                    )
                    ]
                )
                , (75.33, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-LoD-12-XA019.flac")
                        , (44, "Pemade-LoD-12-XA044.flac")
                        , (67, "Pemade-LoD-12-XA067.flac")
                        , (93, "Pemade-LoD-12-XA093.flac")
                        , (113, "Pemade-LoD-12-XA113.flac")
                        , (127, "Pemade-LoD-12-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Pemade-LoD-12-XB027.flac")
                        , (49, "Pemade-LoD-12-XB049.flac")
                        , (73, "Pemade-LoD-12-XB073.flac")
                        , (95, "Pemade-LoD-12-XB095.flac")
                        , (113, "Pemade-LoD-12-XB113.flac")
                        , (127, "Pemade-LoD-12-XB127.flac")
                        ]
                    )
                    ]
                )
                , (76.88, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (13, "Pemade-LoD-13-XA013.flac")
                        , (33, "Pemade-LoD-13-XA033.flac")
                        , (48, "Pemade-LoD-13-XA048.flac")
                        , (65, "Pemade-LoD-13-XA065.flac")
                        , (84, "Pemade-LoD-13-XA084.flac")
                        , (101, "Pemade-LoD-13-XA101.flac")
                        , (116, "Pemade-LoD-13-XA116.flac")
                        , (127, "Pemade-LoD-13-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Pemade-LoD-13-XB018.flac")
                        , (40, "Pemade-LoD-13-XB040.flac")
                        , (63, "Pemade-LoD-13-XB063.flac")
                        , (82, "Pemade-LoD-13-XB082.flac")
                        , (99, "Pemade-LoD-13-XB099.flac")
                        , (114, "Pemade-LoD-13-XB114.flac")
                        , (127, "Pemade-LoD-13-XB127.flac")
                        ]
                    )
                    ]
                )
                , (79.55, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (17, "Pemade-LoD-14-XA017.flac")
                        , (30, "Pemade-LoD-14-XA030.flac")
                        , (43, "Pemade-LoD-14-XA043.flac")
                        , (57, "Pemade-LoD-14-XA057.flac")
                        , (71, "Pemade-LoD-14-XA071.flac")
                        , (85, "Pemade-LoD-14-XA085.flac")
                        , (98, "Pemade-LoD-14-XA098.flac")
                        , (110, "Pemade-LoD-14-XA110.flac")
                        , (120, "Pemade-LoD-14-XA120.flac")
                        , (127, "Pemade-LoD-14-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (11, "Pemade-LoD-14-XB011.flac")
                        , (26, "Pemade-LoD-14-XB026.flac")
                        , (42, "Pemade-LoD-14-XB042.flac")
                        , (56, "Pemade-LoD-14-XB056.flac")
                        , (72, "Pemade-LoD-14-XB072.flac")
                        , (91, "Pemade-LoD-14-XB091.flac")
                        , (109, "Pemade-LoD-14-XB109.flac")
                        , (120, "Pemade-LoD-14-XB120.flac")
                        , (127, "Pemade-LoD-14-XB127.flac")
                        ]
                    )
                    ]
                )
                , (81.09, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Pemade-LoD-15-XA016.flac")
                        , (36, "Pemade-LoD-15-XA036.flac")
                        , (52, "Pemade-LoD-15-XA052.flac")
                        , (68, "Pemade-LoD-15-XA068.flac")
                        , (84, "Pemade-LoD-15-XA084.flac")
                        , (101, "Pemade-LoD-15-XA101.flac")
                        , (116, "Pemade-LoD-15-XA116.flac")
                        , (127, "Pemade-LoD-15-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Pemade-LoD-15-XB024.flac")
                        , (45, "Pemade-LoD-15-XB045.flac")
                        , (61, "Pemade-LoD-15-XB061.flac")
                        , (77, "Pemade-LoD-15-XB077.flac")
                        , (93, "Pemade-LoD-15-XB093.flac")
                        , (108, "Pemade-LoD-15-XB108.flac")
                        , (119, "Pemade-LoD-15-XB119.flac")
                        , (127, "Pemade-LoD-15-XB127.flac")
                        ]
                    )
                    ]
                )
                , (82.28, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Pemade-LoD-16-XA014.flac")
                        , (33, "Pemade-LoD-16-XA033.flac")
                        , (53, "Pemade-LoD-16-XA053.flac")
                        , (72, "Pemade-LoD-16-XA072.flac")
                        , (89, "Pemade-LoD-16-XA089.flac")
                        , (104, "Pemade-LoD-16-XA104.flac")
                        , (116, "Pemade-LoD-16-XA116.flac")
                        , (127, "Pemade-LoD-16-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Pemade-LoD-16-XB027.flac")
                        , (51, "Pemade-LoD-16-XB051.flac")
                        , (77, "Pemade-LoD-16-XB077.flac")
                        , (98, "Pemade-LoD-16-XB098.flac")
                        , (114, "Pemade-LoD-16-XB114.flac")
                        , (127, "Pemade-LoD-16-XB127.flac")
                        ]
                    )
                    ]
                )
                , (84.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "Pemade-LoD-17-XA031.flac")
                        , (49, "Pemade-LoD-17-XA049.flac")
                        , (68, "Pemade-LoD-17-XA068.flac")
                        , (85, "Pemade-LoD-17-XA085.flac")
                        , (102, "Pemade-LoD-17-XA102.flac")
                        , (117, "Pemade-LoD-17-XA117.flac")
                        , (127, "Pemade-LoD-17-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (43, "Pemade-LoD-17-XB043.flac")
                        , (61, "Pemade-LoD-17-XB061.flac")
                        , (81, "Pemade-LoD-17-XB081.flac")
                        , (100, "Pemade-LoD-17-XB100.flac")
                        , (116, "Pemade-LoD-17-XB116.flac")
                        , (127, "Pemade-LoD-17-XB127.flac")
                        ]
                    )
                    ]
                )
                , (86.22, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Pemade-LoD-21-XA021.flac")
                        , (39, "Pemade-LoD-21-XA039.flac")
                        , (57, "Pemade-LoD-21-XA057.flac")
                        , (74, "Pemade-LoD-21-XA074.flac")
                        , (93, "Pemade-LoD-21-XA093.flac")
                        , (109, "Pemade-LoD-21-XA109.flac")
                        , (119, "Pemade-LoD-21-XA119.flac")
                        , (127, "Pemade-LoD-21-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (12, "Pemade-LoD-21-XB012.flac")
                        , (33, "Pemade-LoD-21-XB033.flac")
                        , (52, "Pemade-LoD-21-XB052.flac")
                        , (70, "Pemade-LoD-21-XB070.flac")
                        , (90, "Pemade-LoD-21-XB090.flac")
                        , (107, "Pemade-LoD-21-XB107.flac")
                        , (118, "Pemade-LoD-21-XB118.flac")
                        , (127, "Pemade-LoD-21-XB127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        , (Isep, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (63.52, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (13, "Pemade-Hi-02-A013.flac")
                        , (22, "Pemade-Hi-02-A022.flac")
                        , (31, "Pemade-Hi-02-A031.flac")
                        , (41, "Pemade-Hi-02-A041.flac")
                        , (52, "Pemade-Hi-02-A052.flac")
                        , (64, "Pemade-Hi-02-A064.flac")
                        , (79, "Pemade-Hi-02-A079.flac")
                        , (98, "Pemade-Hi-02-A098.flac")
                        , (113, "Pemade-Hi-02-A113.flac")
                        , (121, "Pemade-Hi-02-A121.flac")
                        , (127, "Pemade-Hi-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Pemade-Hi-02-B018.flac")
                        , (28, "Pemade-Hi-02-B028.flac")
                        , (39, "Pemade-Hi-02-B039.flac")
                        , (52, "Pemade-Hi-02-B052.flac")
                        , (64, "Pemade-Hi-02-B064.flac")
                        , (76, "Pemade-Hi-02-B076.flac")
                        , (86, "Pemade-Hi-02-B086.flac")
                        , (97, "Pemade-Hi-02-B097.flac")
                        , (109, "Pemade-Hi-02-B109.flac")
                        , (119, "Pemade-Hi-02-B119.flac")
                        , (127, "Pemade-Hi-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (65.05, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Pemade-Hi-03-A021.flac")
                        , (39, "Pemade-Hi-03-A039.flac")
                        , (61, "Pemade-Hi-03-A061.flac")
                        , (82, "Pemade-Hi-03-A082.flac")
                        , (97, "Pemade-Hi-03-A097.flac")
                        , (109, "Pemade-Hi-03-A109.flac")
                        , (120, "Pemade-Hi-03-A120.flac")
                        , (127, "Pemade-Hi-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (12, "Pemade-Hi-03-B012.flac")
                        , (32, "Pemade-Hi-03-B032.flac")
                        , (55, "Pemade-Hi-03-B055.flac")
                        , (76, "Pemade-Hi-03-B076.flac")
                        , (87, "Pemade-Hi-03-B087.flac")
                        , (99, "Pemade-Hi-03-B099.flac")
                        , (116, "Pemade-Hi-03-B116.flac")
                        , (127, "Pemade-Hi-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (69.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-Hi-05-A019.flac")
                        , (41, "Pemade-Hi-05-A041.flac")
                        , (58, "Pemade-Hi-05-A058.flac")
                        , (75, "Pemade-Hi-05-A075.flac")
                        , (95, "Pemade-Hi-05-A095.flac")
                        , (115, "Pemade-Hi-05-A115.flac")
                        , (127, "Pemade-Hi-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (32, "Pemade-Hi-05-B032.flac")
                        , (65, "Pemade-Hi-05-B065.flac")
                        , (84, "Pemade-Hi-05-B084.flac")
                        , (102, "Pemade-Hi-05-B102.flac")
                        , (117, "Pemade-Hi-05-B117.flac")
                        , (127, "Pemade-Hi-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Pemade-Hi-06-A025.flac")
                        , (48, "Pemade-Hi-06-A048.flac")
                        , (70, "Pemade-Hi-06-A070.flac")
                        , (89, "Pemade-Hi-06-A089.flac")
                        , (102, "Pemade-Hi-06-A102.flac")
                        , (114, "Pemade-Hi-06-A114.flac")
                        , (127, "Pemade-Hi-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (14, "Pemade-Hi-06-B014.flac")
                        , (35, "Pemade-Hi-06-B035.flac")
                        , (59, "Pemade-Hi-06-B059.flac")
                        , (80, "Pemade-Hi-06-B080.flac")
                        , (99, "Pemade-Hi-06-B099.flac")
                        , (116, "Pemade-Hi-06-B116.flac")
                        , (127, "Pemade-Hi-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (74.34, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (20, "Pemade-Hi-11-A020.flac")
                        , (41, "Pemade-Hi-11-A041.flac")
                        , (59, "Pemade-Hi-11-A059.flac")
                        , (76, "Pemade-Hi-11-A076.flac")
                        , (92, "Pemade-Hi-11-A092.flac")
                        , (106, "Pemade-Hi-11-A106.flac")
                        , (118, "Pemade-Hi-11-A118.flac")
                        , (127, "Pemade-Hi-11-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (14, "Pemade-Hi-11-B014.flac")
                        , (34, "Pemade-Hi-11-B034.flac")
                        , (51, "Pemade-Hi-11-B051.flac")
                        , (67, "Pemade-Hi-11-B067.flac")
                        , (83, "Pemade-Hi-11-B083.flac")
                        , (99, "Pemade-Hi-11-B099.flac")
                        , (115, "Pemade-Hi-11-B115.flac")
                        , (127, "Pemade-Hi-11-B127.flac")
                        ]
                    )
                    ]
                )
                , (75.5, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Pemade-Hi-12-A016.flac")
                        , (37, "Pemade-Hi-12-A037.flac")
                        , (57, "Pemade-Hi-12-A057.flac")
                        , (75, "Pemade-Hi-12-A075.flac")
                        , (90, "Pemade-Hi-12-A090.flac")
                        , (105, "Pemade-Hi-12-A105.flac")
                        , (120, "Pemade-Hi-12-A120.flac")
                        , (127, "Pemade-Hi-12-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (20, "Pemade-Hi-12-B020.flac")
                        , (46, "Pemade-Hi-12-B046.flac")
                        , (67, "Pemade-Hi-12-B067.flac")
                        , (86, "Pemade-Hi-12-B086.flac")
                        , (105, "Pemade-Hi-12-B105.flac")
                        , (119, "Pemade-Hi-12-B119.flac")
                        , (127, "Pemade-Hi-12-B127.flac")
                        ]
                    )
                    ]
                )
                , (77.08, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (10, "Pemade-Hi-13-A010.flac")
                        , (25, "Pemade-Hi-13-A025.flac")
                        , (43, "Pemade-Hi-13-A043.flac")
                        , (60, "Pemade-Hi-13-A060.flac")
                        , (74, "Pemade-Hi-13-A074.flac")
                        , (89, "Pemade-Hi-13-A089.flac")
                        , (103, "Pemade-Hi-13-A103.flac")
                        , (117, "Pemade-Hi-13-A117.flac")
                        , (127, "Pemade-Hi-13-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (15, "Pemade-Hi-13-B015.flac")
                        , (28, "Pemade-Hi-13-B028.flac")
                        , (40, "Pemade-Hi-13-B040.flac")
                        , (51, "Pemade-Hi-13-B051.flac")
                        , (63, "Pemade-Hi-13-B063.flac")
                        , (76, "Pemade-Hi-13-B076.flac")
                        , (89, "Pemade-Hi-13-B089.flac")
                        , (104, "Pemade-Hi-13-B104.flac")
                        , (117, "Pemade-Hi-13-B117.flac")
                        , (127, "Pemade-Hi-13-B127.flac")
                        ]
                    )
                    ]
                )
                , (79.73, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Pemade-Hi-14-A015.flac")
                        , (35, "Pemade-Hi-14-A035.flac")
                        , (52, "Pemade-Hi-14-A052.flac")
                        , (70, "Pemade-Hi-14-A070.flac")
                        , (86, "Pemade-Hi-14-A086.flac")
                        , (100, "Pemade-Hi-14-A100.flac")
                        , (113, "Pemade-Hi-14-A113.flac")
                        , (121, "Pemade-Hi-14-A121.flac")
                        , (127, "Pemade-Hi-14-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (22, "Pemade-Hi-14-B022.flac")
                        , (43, "Pemade-Hi-14-B043.flac")
                        , (61, "Pemade-Hi-14-B061.flac")
                        , (77, "Pemade-Hi-14-B077.flac")
                        , (91, "Pemade-Hi-14-B091.flac")
                        , (104, "Pemade-Hi-14-B104.flac")
                        , (117, "Pemade-Hi-14-B117.flac")
                        , (127, "Pemade-Hi-14-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.2, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-Hi-15-A019.flac")
                        , (46, "Pemade-Hi-15-A046.flac")
                        , (74, "Pemade-Hi-15-A074.flac")
                        , (97, "Pemade-Hi-15-A097.flac")
                        , (114, "Pemade-Hi-15-A114.flac")
                        , (127, "Pemade-Hi-15-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (28, "Pemade-Hi-15-B028.flac")
                        , (63, "Pemade-Hi-15-B063.flac")
                        , (84, "Pemade-Hi-15-B084.flac")
                        , (102, "Pemade-Hi-15-B102.flac")
                        , (116, "Pemade-Hi-15-B116.flac")
                        , (127, "Pemade-Hi-15-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.41, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (17, "Pemade-Hi-16-A017.flac")
                        , (38, "Pemade-Hi-16-A038.flac")
                        , (54, "Pemade-Hi-16-A054.flac")
                        , (70, "Pemade-Hi-16-A070.flac")
                        , (86, "Pemade-Hi-16-A086.flac")
                        , (104, "Pemade-Hi-16-A104.flac")
                        , (119, "Pemade-Hi-16-A119.flac")
                        , (127, "Pemade-Hi-16-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Pemade-Hi-16-B024.flac")
                        , (46, "Pemade-Hi-16-B046.flac")
                        , (62, "Pemade-Hi-16-B062.flac")
                        , (78, "Pemade-Hi-16-B078.flac")
                        , (95, "Pemade-Hi-16-B095.flac")
                        , (109, "Pemade-Hi-16-B109.flac")
                        , (120, "Pemade-Hi-16-B120.flac")
                        , (127, "Pemade-Hi-16-B127.flac")
                        ]
                    )
                    ]
                )
                , (84.19, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (11, "Pemade-Hi-17-A011.flac")
                        , (26, "Pemade-Hi-17-A026.flac")
                        , (41, "Pemade-Hi-17-A041.flac")
                        , (56, "Pemade-Hi-17-A056.flac")
                        , (72, "Pemade-Hi-17-A072.flac")
                        , (99, "Pemade-Hi-17-A099.flac")
                        , (119, "Pemade-Hi-17-A119.flac")
                        , (127, "Pemade-Hi-17-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (10, "Pemade-Hi-17-B010.flac")
                        , (26, "Pemade-Hi-17-B026.flac")
                        , (48, "Pemade-Hi-17-B048.flac")
                        , (69, "Pemade-Hi-17-B069.flac")
                        , (85, "Pemade-Hi-17-B085.flac")
                        , (100, "Pemade-Hi-17-B100.flac")
                        , (115, "Pemade-Hi-17-B115.flac")
                        , (127, "Pemade-Hi-17-B127.flac")
                        ]
                    )
                    ]
                )
                , (86.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (13, "Pemade-Hi-21-A013.flac")
                        , (30, "Pemade-Hi-21-A030.flac")
                        , (45, "Pemade-Hi-21-A045.flac")
                        , (60, "Pemade-Hi-21-A060.flac")
                        , (75, "Pemade-Hi-21-A075.flac")
                        , (90, "Pemade-Hi-21-A090.flac")
                        , (105, "Pemade-Hi-21-A105.flac")
                        , (120, "Pemade-Hi-21-A120.flac")
                        , (127, "Pemade-Hi-21-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (16, "Pemade-Hi-21-B016.flac")
                        , (35, "Pemade-Hi-21-B035.flac")
                        , (52, "Pemade-Hi-21-B052.flac")
                        , (70, "Pemade-Hi-21-B070.flac")
                        , (87, "Pemade-Hi-21-B087.flac")
                        , (104, "Pemade-Hi-21-B104.flac")
                        , (120, "Pemade-Hi-21-B120.flac")
                        , (127, "Pemade-Hi-21-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (63.52, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (35, "Pemade-HiD-02-XA035.flac")
                        , (64, "Pemade-HiD-02-XA064.flac")
                        , (87, "Pemade-HiD-02-XA087.flac")
                        , (110, "Pemade-HiD-02-XA110.flac")
                        , (127, "Pemade-HiD-02-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (35, "Pemade-HiD-02-XB035.flac")
                        , (61, "Pemade-HiD-02-XB061.flac")
                        , (79, "Pemade-HiD-02-XB079.flac")
                        , (97, "Pemade-HiD-02-XB097.flac")
                        , (114, "Pemade-HiD-02-XB114.flac")
                        , (127, "Pemade-HiD-02-XB127.flac")
                        ]
                    )
                    ]
                )
                , (65.05, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-HiD-03-XA019.flac")
                        , (36, "Pemade-HiD-03-XA036.flac")
                        , (53, "Pemade-HiD-03-XA053.flac")
                        , (70, "Pemade-HiD-03-XA070.flac")
                        , (87, "Pemade-HiD-03-XA087.flac")
                        , (104, "Pemade-HiD-03-XA104.flac")
                        , (118, "Pemade-HiD-03-XA118.flac")
                        , (127, "Pemade-HiD-03-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Pemade-HiD-03-XB023.flac")
                        , (43, "Pemade-HiD-03-XB043.flac")
                        , (61, "Pemade-HiD-03-XB061.flac")
                        , (77, "Pemade-HiD-03-XB077.flac")
                        , (95, "Pemade-HiD-03-XB095.flac")
                        , (114, "Pemade-HiD-03-XB114.flac")
                        , (127, "Pemade-HiD-03-XB127.flac")
                        ]
                    )
                    ]
                )
                , (69.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Pemade-HiD-05-XA025.flac")
                        , (47, "Pemade-HiD-05-XA047.flac")
                        , (64, "Pemade-HiD-05-XA064.flac")
                        , (81, "Pemade-HiD-05-XA081.flac")
                        , (98, "Pemade-HiD-05-XA098.flac")
                        , (115, "Pemade-HiD-05-XA115.flac")
                        , (127, "Pemade-HiD-05-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (12, "Pemade-HiD-05-XB012.flac")
                        , (29, "Pemade-HiD-05-XB029.flac")
                        , (46, "Pemade-HiD-05-XB046.flac")
                        , (63, "Pemade-HiD-05-XB063.flac")
                        , (80, "Pemade-HiD-05-XB080.flac")
                        , (97, "Pemade-HiD-05-XB097.flac")
                        , (114, "Pemade-HiD-05-XB114.flac")
                        , (127, "Pemade-HiD-05-XB127.flac")
                        ]
                    )
                    ]
                )
                , (70.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (11, "Pemade-HiD-06-XA011.flac")
                        , (33, "Pemade-HiD-06-XA033.flac")
                        , (51, "Pemade-HiD-06-XA051.flac")
                        , (67, "Pemade-HiD-06-XA067.flac")
                        , (82, "Pemade-HiD-06-XA082.flac")
                        , (97, "Pemade-HiD-06-XA097.flac")
                        , (110, "Pemade-HiD-06-XA110.flac")
                        , (121, "Pemade-HiD-06-XA121.flac")
                        , (127, "Pemade-HiD-06-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (13, "Pemade-HiD-06-XB013.flac")
                        , (28, "Pemade-HiD-06-XB028.flac")
                        , (42, "Pemade-HiD-06-XB042.flac")
                        , (54, "Pemade-HiD-06-XB054.flac")
                        , (68, "Pemade-HiD-06-XB068.flac")
                        , (83, "Pemade-HiD-06-XB083.flac")
                        , (96, "Pemade-HiD-06-XB096.flac")
                        , (109, "Pemade-HiD-06-XB109.flac")
                        , (119, "Pemade-HiD-06-XB119.flac")
                        , (127, "Pemade-HiD-06-XB127.flac")
                        ]
                    )
                    ]
                )
                , (74.34, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Pemade-HiD-11-XA023.flac")
                        , (41, "Pemade-HiD-11-XA041.flac")
                        , (55, "Pemade-HiD-11-XA055.flac")
                        , (68, "Pemade-HiD-11-XA068.flac")
                        , (87, "Pemade-HiD-11-XA087.flac")
                        , (106, "Pemade-HiD-11-XA106.flac")
                        , (119, "Pemade-HiD-11-XA119.flac")
                        , (127, "Pemade-HiD-11-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (14, "Pemade-HiD-11-XB014.flac")
                        , (32, "Pemade-HiD-11-XB032.flac")
                        , (46, "Pemade-HiD-11-XB046.flac")
                        , (62, "Pemade-HiD-11-XB062.flac")
                        , (81, "Pemade-HiD-11-XB081.flac")
                        , (101, "Pemade-HiD-11-XB101.flac")
                        , (116, "Pemade-HiD-11-XB116.flac")
                        , (127, "Pemade-HiD-11-XB127.flac")
                        ]
                    )
                    ]
                )
                , (75.5, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (21, "Pemade-HiD-12-XA021.flac")
                        , (42, "Pemade-HiD-12-XA042.flac")
                        , (60, "Pemade-HiD-12-XA060.flac")
                        , (78, "Pemade-HiD-12-XA078.flac")
                        , (96, "Pemade-HiD-12-XA096.flac")
                        , (114, "Pemade-HiD-12-XA114.flac")
                        , (127, "Pemade-HiD-12-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Pemade-HiD-12-XB018.flac")
                        , (42, "Pemade-HiD-12-XB042.flac")
                        , (61, "Pemade-HiD-12-XB061.flac")
                        , (78, "Pemade-HiD-12-XB078.flac")
                        , (95, "Pemade-HiD-12-XB095.flac")
                        , (113, "Pemade-HiD-12-XB113.flac")
                        , (127, "Pemade-HiD-12-XB127.flac")
                        ]
                    )
                    ]
                )
                , (77.08, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Pemade-HiD-13-XA023.flac")
                        , (42, "Pemade-HiD-13-XA042.flac")
                        , (61, "Pemade-HiD-13-XA061.flac")
                        , (77, "Pemade-HiD-13-XA077.flac")
                        , (88, "Pemade-HiD-13-XA088.flac")
                        , (103, "Pemade-HiD-13-XA103.flac")
                        , (117, "Pemade-HiD-13-XA117.flac")
                        , (127, "Pemade-HiD-13-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Pemade-HiD-13-XB031.flac")
                        , (46, "Pemade-HiD-13-XB046.flac")
                        , (59, "Pemade-HiD-13-XB059.flac")
                        , (81, "Pemade-HiD-13-XB081.flac")
                        , (94, "Pemade-HiD-13-XB094.flac")
                        , (107, "Pemade-HiD-13-XB107.flac")
                        , (118, "Pemade-HiD-13-XB118.flac")
                        , (127, "Pemade-HiD-13-XB127.flac")
                        ]
                    )
                    ]
                )
                , (79.73, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (30, "Pemade-HiD-14-XA030.flac")
                        , (51, "Pemade-HiD-14-XA051.flac")
                        , (70, "Pemade-HiD-14-XA070.flac")
                        , (87, "Pemade-HiD-14-XA087.flac")
                        , (104, "Pemade-HiD-14-XA104.flac")
                        , (117, "Pemade-HiD-14-XA117.flac")
                        , (127, "Pemade-HiD-14-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (17, "Pemade-HiD-14-XB017.flac")
                        , (47, "Pemade-HiD-14-XB047.flac")
                        , (79, "Pemade-HiD-14-XB079.flac")
                        , (98, "Pemade-HiD-14-XB098.flac")
                        , (116, "Pemade-HiD-14-XB116.flac")
                        , (127, "Pemade-HiD-14-XB127.flac")
                        ]
                    )
                    ]
                )
                , (81.2, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Pemade-HiD-15-XA023.flac")
                        , (55, "Pemade-HiD-15-XA055.flac")
                        , (77, "Pemade-HiD-15-XA077.flac")
                        , (96, "Pemade-HiD-15-XA096.flac")
                        , (114, "Pemade-HiD-15-XA114.flac")
                        , (127, "Pemade-HiD-15-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Pemade-HiD-15-XB023.flac")
                        , (43, "Pemade-HiD-15-XB043.flac")
                        , (62, "Pemade-HiD-15-XB062.flac")
                        , (83, "Pemade-HiD-15-XB083.flac")
                        , (102, "Pemade-HiD-15-XB102.flac")
                        , (118, "Pemade-HiD-15-XB118.flac")
                        , (127, "Pemade-HiD-15-XB127.flac")
                        ]
                    )
                    ]
                )
                , (82.41, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (17, "Pemade-HiD-16-XA017.flac")
                        , (41, "Pemade-HiD-16-XA041.flac")
                        , (62, "Pemade-HiD-16-XA062.flac")
                        , (81, "Pemade-HiD-16-XA081.flac")
                        , (99, "Pemade-HiD-16-XA099.flac")
                        , (115, "Pemade-HiD-16-XA115.flac")
                        , (127, "Pemade-HiD-16-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (25, "Pemade-HiD-16-XB025.flac")
                        , (51, "Pemade-HiD-16-XB051.flac")
                        , (71, "Pemade-HiD-16-XB071.flac")
                        , (91, "Pemade-HiD-16-XB091.flac")
                        , (112, "Pemade-HiD-16-XB112.flac")
                        , (127, "Pemade-HiD-16-XB127.flac")
                        ]
                    )
                    ]
                )
                , (84.19, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Pemade-HiD-17-XA014.flac")
                        , (34, "Pemade-HiD-17-XA034.flac")
                        , (55, "Pemade-HiD-17-XA055.flac")
                        , (75, "Pemade-HiD-17-XA075.flac")
                        , (93, "Pemade-HiD-17-XA093.flac")
                        , (113, "Pemade-HiD-17-XA113.flac")
                        , (127, "Pemade-HiD-17-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Pemade-HiD-17-XB023.flac")
                        , (48, "Pemade-HiD-17-XB048.flac")
                        , (74, "Pemade-HiD-17-XB074.flac")
                        , (98, "Pemade-HiD-17-XB098.flac")
                        , (116, "Pemade-HiD-17-XB116.flac")
                        , (127, "Pemade-HiD-17-XB127.flac")
                        ]
                    )
                    ]
                )
                , (86.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Pemade-HiD-21-XA019.flac")
                        , (35, "Pemade-HiD-21-XA035.flac")
                        , (51, "Pemade-HiD-21-XA051.flac")
                        , (67, "Pemade-HiD-21-XA067.flac")
                        , (83, "Pemade-HiD-21-XA083.flac")
                        , (99, "Pemade-HiD-21-XA099.flac")
                        , (115, "Pemade-HiD-21-XA115.flac")
                        , (127, "Pemade-HiD-21-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "Pemade-HiD-21-XB024.flac")
                        , (42, "Pemade-HiD-21-XB042.flac")
                        , (59, "Pemade-HiD-21-XB059.flac")
                        , (75, "Pemade-HiD-21-XB075.flac")
                        , (92, "Pemade-HiD-21-XB092.flac")
                        , (107, "Pemade-HiD-21-XB107.flac")
                        , (119, "Pemade-HiD-21-XB119.flac")
                        , (127, "Pemade-HiD-21-XB127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        ]
    )
    , (Kantilan, Map.fromAscList
        [ (Umbang, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (75.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Kantilan-Lo-12-A015.flac")
                        , (36, "Kantilan-Lo-12-A036.flac")
                        , (57, "Kantilan-Lo-12-A057.flac")
                        , (80, "Kantilan-Lo-12-A080.flac")
                        , (103, "Kantilan-Lo-12-A103.flac")
                        , (118, "Kantilan-Lo-12-A118.flac")
                        , (127, "Kantilan-Lo-12-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (25, "Kantilan-Lo-12-B025.flac")
                        , (43, "Kantilan-Lo-12-B043.flac")
                        , (63, "Kantilan-Lo-12-B063.flac")
                        , (84, "Kantilan-Lo-12-B084.flac")
                        , (103, "Kantilan-Lo-12-B103.flac")
                        , (118, "Kantilan-Lo-12-B118.flac")
                        , (127, "Kantilan-Lo-12-B127.flac")
                        ]
                    )
                    ]
                )
                , (76.89, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (52, "Kantilan-Lo-13-A052.flac")
                        , (80, "Kantilan-Lo-13-A080.flac")
                        , (102, "Kantilan-Lo-13-A102.flac")
                        , (117, "Kantilan-Lo-13-A117.flac")
                        , (127, "Kantilan-Lo-13-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (39, "Kantilan-Lo-13-B039.flac")
                        , (67, "Kantilan-Lo-13-B067.flac")
                        , (92, "Kantilan-Lo-13-B092.flac")
                        , (112, "Kantilan-Lo-13-B112.flac")
                        , (127, "Kantilan-Lo-13-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.09, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "Kantilan-Lo-15-A024.flac")
                        , (54, "Kantilan-Lo-15-A054.flac")
                        , (76, "Kantilan-Lo-15-A076.flac")
                        , (97, "Kantilan-Lo-15-A097.flac")
                        , (115, "Kantilan-Lo-15-A115.flac")
                        , (127, "Kantilan-Lo-15-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (32, "Kantilan-Lo-15-B032.flac")
                        , (58, "Kantilan-Lo-15-B058.flac")
                        , (78, "Kantilan-Lo-15-B078.flac")
                        , (99, "Kantilan-Lo-15-B099.flac")
                        , (116, "Kantilan-Lo-15-B116.flac")
                        , (127, "Kantilan-Lo-15-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.24, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Kantilan-Lo-16-A018.flac")
                        , (43, "Kantilan-Lo-16-A043.flac")
                        , (67, "Kantilan-Lo-16-A067.flac")
                        , (92, "Kantilan-Lo-16-A092.flac")
                        , (114, "Kantilan-Lo-16-A114.flac")
                        , (127, "Kantilan-Lo-16-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Kantilan-Lo-16-B031.flac")
                        , (60, "Kantilan-Lo-16-B060.flac")
                        , (84, "Kantilan-Lo-16-B084.flac")
                        , (101, "Kantilan-Lo-16-B101.flac")
                        , (115, "Kantilan-Lo-16-B115.flac")
                        , (127, "Kantilan-Lo-16-B127.flac")
                        ]
                    )
                    ]
                )
                , (86.22, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Kantilan-Lo-21-A018.flac")
                        , (37, "Kantilan-Lo-21-A037.flac")
                        , (56, "Kantilan-Lo-21-A056.flac")
                        , (77, "Kantilan-Lo-21-A077.flac")
                        , (98, "Kantilan-Lo-21-A098.flac")
                        , (116, "Kantilan-Lo-21-A116.flac")
                        , (127, "Kantilan-Lo-21-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Kantilan-Lo-21-B023.flac")
                        , (41, "Kantilan-Lo-21-B041.flac")
                        , (62, "Kantilan-Lo-21-B062.flac")
                        , (83, "Kantilan-Lo-21-B083.flac")
                        , (100, "Kantilan-Lo-21-B100.flac")
                        , (114, "Kantilan-Lo-21-B114.flac")
                        , (127, "Kantilan-Lo-21-B127.flac")
                        ]
                    )
                    ]
                )
                , (87.4, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Kantilan-Lo-22-A019.flac")
                        , (46, "Kantilan-Lo-22-A046.flac")
                        , (72, "Kantilan-Lo-22-A072.flac")
                        , (95, "Kantilan-Lo-22-A095.flac")
                        , (114, "Kantilan-Lo-22-A114.flac")
                        , (127, "Kantilan-Lo-22-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "Kantilan-Lo-22-B026.flac")
                        , (50, "Kantilan-Lo-22-B050.flac")
                        , (75, "Kantilan-Lo-22-B075.flac")
                        , (97, "Kantilan-Lo-22-B097.flac")
                        , (114, "Kantilan-Lo-22-B114.flac")
                        , (127, "Kantilan-Lo-22-B127.flac")
                        ]
                    )
                    ]
                )
                , (89.0, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (22, "Kantilan-Lo-23-A022.flac")
                        , (49, "Kantilan-Lo-23-A049.flac")
                        , (72, "Kantilan-Lo-23-A072.flac")
                        , (94, "Kantilan-Lo-23-A094.flac")
                        , (113, "Kantilan-Lo-23-A113.flac")
                        , (127, "Kantilan-Lo-23-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (43, "Kantilan-Lo-23-B043.flac")
                        , (67, "Kantilan-Lo-23-B067.flac")
                        , (90, "Kantilan-Lo-23-B090.flac")
                        , (112, "Kantilan-Lo-23-B112.flac")
                        , (127, "Kantilan-Lo-23-B127.flac")
                        ]
                    )
                    ]
                )
                , (91.62, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (30, "Kantilan-Lo-24-A030.flac")
                        , (56, "Kantilan-Lo-24-A056.flac")
                        , (76, "Kantilan-Lo-24-A076.flac")
                        , (95, "Kantilan-Lo-24-A095.flac")
                        , (113, "Kantilan-Lo-24-A113.flac")
                        , (127, "Kantilan-Lo-24-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Kantilan-Lo-24-B018.flac")
                        , (43, "Kantilan-Lo-24-B043.flac")
                        , (70, "Kantilan-Lo-24-B070.flac")
                        , (94, "Kantilan-Lo-24-B094.flac")
                        , (112, "Kantilan-Lo-24-B112.flac")
                        , (127, "Kantilan-Lo-24-B127.flac")
                        ]
                    )
                    ]
                )
                , (93.13, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (32, "Kantilan-Lo-25-A032.flac")
                        , (55, "Kantilan-Lo-25-A055.flac")
                        , (78, "Kantilan-Lo-25-A078.flac")
                        , (97, "Kantilan-Lo-25-A097.flac")
                        , (114, "Kantilan-Lo-25-A114.flac")
                        , (127, "Kantilan-Lo-25-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Kantilan-Lo-25-B027.flac")
                        , (50, "Kantilan-Lo-25-B050.flac")
                        , (75, "Kantilan-Lo-25-B075.flac")
                        , (97, "Kantilan-Lo-25-B097.flac")
                        , (115, "Kantilan-Lo-25-B115.flac")
                        , (127, "Kantilan-Lo-25-B127.flac")
                        ]
                    )
                    ]
                )
                , (94.34, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (26, "Kantilan-Lo-26-A026.flac")
                        , (47, "Kantilan-Lo-26-A047.flac")
                        , (71, "Kantilan-Lo-26-A071.flac")
                        , (95, "Kantilan-Lo-26-A095.flac")
                        , (114, "Kantilan-Lo-26-A114.flac")
                        , (127, "Kantilan-Lo-26-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (22, "Kantilan-Lo-26-B022.flac")
                        , (46, "Kantilan-Lo-26-B046.flac")
                        , (68, "Kantilan-Lo-26-B068.flac")
                        , (92, "Kantilan-Lo-26-B092.flac")
                        , (113, "Kantilan-Lo-26-B113.flac")
                        , (127, "Kantilan-Lo-26-B127.flac")
                        ]
                    )
                    ]
                )
                , (96.11, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Kantilan-Lo-27-A019.flac")
                        , (44, "Kantilan-Lo-27-A044.flac")
                        , (61, "Kantilan-Lo-27-A061.flac")
                        , (80, "Kantilan-Lo-27-A080.flac")
                        , (98, "Kantilan-Lo-27-A098.flac")
                        , (114, "Kantilan-Lo-27-A114.flac")
                        , (127, "Kantilan-Lo-27-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "Kantilan-Lo-27-B023.flac")
                        , (44, "Kantilan-Lo-27-B044.flac")
                        , (65, "Kantilan-Lo-27-B065.flac")
                        , (90, "Kantilan-Lo-27-B090.flac")
                        , (113, "Kantilan-Lo-27-B113.flac")
                        , (127, "Kantilan-Lo-27-B127.flac")
                        ]
                    )
                    ]
                )
                , (98.96, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (32, "Kantilan-Lo-32-A032.flac")
                        , (53, "Kantilan-Lo-32-A053.flac")
                        , (73, "Kantilan-Lo-32-A073.flac")
                        , (95, "Kantilan-Lo-32-A095.flac")
                        , (114, "Kantilan-Lo-32-A114.flac")
                        , (127, "Kantilan-Lo-32-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (22, "Kantilan-Lo-32-B022.flac")
                        , (45, "Kantilan-Lo-32-B045.flac")
                        , (67, "Kantilan-Lo-32-B067.flac")
                        , (94, "Kantilan-Lo-32-B094.flac")
                        , (114, "Kantilan-Lo-32-B114.flac")
                        , (127, "Kantilan-Lo-32-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (75.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (16, "Kantilan-LoD-12-X016.flac")
                        , (25, "Kantilan-LoD-12-X025.flac")
                        , (33, "Kantilan-LoD-12-X033.flac")
                        , (42, "Kantilan-LoD-12-X042.flac")
                        , (50, "Kantilan-LoD-12-X050.flac")
                        , (59, "Kantilan-LoD-12-X059.flac")
                        , (67, "Kantilan-LoD-12-X067.flac")
                        , (76, "Kantilan-LoD-12-X076.flac")
                        , (84, "Kantilan-LoD-12-X084.flac")
                        , (93, "Kantilan-LoD-12-X093.flac")
                        , (101, "Kantilan-LoD-12-X101.flac")
                        , (110, "Kantilan-LoD-12-X110.flac")
                        , (118, "Kantilan-LoD-12-X118.flac")
                        , (127, "Kantilan-LoD-12-X127.flac")
                        ]
                    )
                    ]
                )
                , (76.89, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (11, "Kantilan-LoD-13-X011.flac")
                        , (23, "Kantilan-LoD-13-X023.flac")
                        , (34, "Kantilan-LoD-13-X034.flac")
                        , (46, "Kantilan-LoD-13-X046.flac")
                        , (57, "Kantilan-LoD-13-X057.flac")
                        , (69, "Kantilan-LoD-13-X069.flac")
                        , (80, "Kantilan-LoD-13-X080.flac")
                        , (92, "Kantilan-LoD-13-X092.flac")
                        , (103, "Kantilan-LoD-13-X103.flac")
                        , (115, "Kantilan-LoD-13-X115.flac")
                        , (127, "Kantilan-LoD-13-X127.flac")
                        ]
                    )
                    ]
                )
                , (81.09, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Kantilan-LoD-15-X009.flac")
                        , (19, "Kantilan-LoD-15-X019.flac")
                        , (29, "Kantilan-LoD-15-X029.flac")
                        , (39, "Kantilan-LoD-15-X039.flac")
                        , (48, "Kantilan-LoD-15-X048.flac")
                        , (58, "Kantilan-LoD-15-X058.flac")
                        , (68, "Kantilan-LoD-15-X068.flac")
                        , (78, "Kantilan-LoD-15-X078.flac")
                        , (87, "Kantilan-LoD-15-X087.flac")
                        , (97, "Kantilan-LoD-15-X097.flac")
                        , (107, "Kantilan-LoD-15-X107.flac")
                        , (117, "Kantilan-LoD-15-X117.flac")
                        , (127, "Kantilan-LoD-15-X127.flac")
                        ]
                    )
                    ]
                )
                , (82.24, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (7, "Kantilan-LoD-16-X007.flac")
                        , (15, "Kantilan-LoD-16-X015.flac")
                        , (23, "Kantilan-LoD-16-X023.flac")
                        , (31, "Kantilan-LoD-16-X031.flac")
                        , (39, "Kantilan-LoD-16-X039.flac")
                        , (47, "Kantilan-LoD-16-X047.flac")
                        , (55, "Kantilan-LoD-16-X055.flac")
                        , (63, "Kantilan-LoD-16-X063.flac")
                        , (71, "Kantilan-LoD-16-X071.flac")
                        , (79, "Kantilan-LoD-16-X079.flac")
                        , (87, "Kantilan-LoD-16-X087.flac")
                        , (95, "Kantilan-LoD-16-X095.flac")
                        , (103, "Kantilan-LoD-16-X103.flac")
                        , (111, "Kantilan-LoD-16-X111.flac")
                        , (119, "Kantilan-LoD-16-X119.flac")
                        , (127, "Kantilan-LoD-16-X127.flac")
                        ]
                    )
                    ]
                )
                , (86.22, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (10, "Kantilan-LoD-21-X010.flac")
                        , (21, "Kantilan-LoD-21-X021.flac")
                        , (31, "Kantilan-LoD-21-X031.flac")
                        , (42, "Kantilan-LoD-21-X042.flac")
                        , (52, "Kantilan-LoD-21-X052.flac")
                        , (63, "Kantilan-LoD-21-X063.flac")
                        , (74, "Kantilan-LoD-21-X074.flac")
                        , (84, "Kantilan-LoD-21-X084.flac")
                        , (95, "Kantilan-LoD-21-X095.flac")
                        , (105, "Kantilan-LoD-21-X105.flac")
                        , (116, "Kantilan-LoD-21-X116.flac")
                        , (127, "Kantilan-LoD-21-X127.flac")
                        ]
                    )
                    ]
                )
                , (87.4, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Kantilan-LoD-22-X009.flac")
                        , (19, "Kantilan-LoD-22-X019.flac")
                        , (29, "Kantilan-LoD-22-X029.flac")
                        , (39, "Kantilan-LoD-22-X039.flac")
                        , (48, "Kantilan-LoD-22-X048.flac")
                        , (58, "Kantilan-LoD-22-X058.flac")
                        , (68, "Kantilan-LoD-22-X068.flac")
                        , (78, "Kantilan-LoD-22-X078.flac")
                        , (87, "Kantilan-LoD-22-X087.flac")
                        , (97, "Kantilan-LoD-22-X097.flac")
                        , (107, "Kantilan-LoD-22-X107.flac")
                        , (117, "Kantilan-LoD-22-X117.flac")
                        , (127, "Kantilan-LoD-22-X127.flac")
                        ]
                    )
                    ]
                )
                , (89.0, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Kantilan-LoD-23-X009.flac")
                        , (19, "Kantilan-LoD-23-X019.flac")
                        , (29, "Kantilan-LoD-23-X029.flac")
                        , (39, "Kantilan-LoD-23-X039.flac")
                        , (48, "Kantilan-LoD-23-X048.flac")
                        , (58, "Kantilan-LoD-23-X058.flac")
                        , (68, "Kantilan-LoD-23-X068.flac")
                        , (78, "Kantilan-LoD-23-X078.flac")
                        , (87, "Kantilan-LoD-23-X087.flac")
                        , (97, "Kantilan-LoD-23-X097.flac")
                        , (107, "Kantilan-LoD-23-X107.flac")
                        , (117, "Kantilan-LoD-23-X117.flac")
                        , (127, "Kantilan-LoD-23-X127.flac")
                        ]
                    )
                    ]
                )
                , (91.62, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Kantilan-LoD-24-X009.flac")
                        , (19, "Kantilan-LoD-24-X019.flac")
                        , (29, "Kantilan-LoD-24-X029.flac")
                        , (39, "Kantilan-LoD-24-X039.flac")
                        , (48, "Kantilan-LoD-24-X048.flac")
                        , (58, "Kantilan-LoD-24-X058.flac")
                        , (68, "Kantilan-LoD-24-X068.flac")
                        , (78, "Kantilan-LoD-24-X078.flac")
                        , (87, "Kantilan-LoD-24-X087.flac")
                        , (97, "Kantilan-LoD-24-X097.flac")
                        , (107, "Kantilan-LoD-24-X107.flac")
                        , (117, "Kantilan-LoD-24-X117.flac")
                        , (127, "Kantilan-LoD-24-X127.flac")
                        ]
                    )
                    ]
                )
                , (93.13, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Kantilan-LoD-25-X009.flac")
                        , (19, "Kantilan-LoD-25-X019.flac")
                        , (29, "Kantilan-LoD-25-X029.flac")
                        , (39, "Kantilan-LoD-25-X039.flac")
                        , (48, "Kantilan-LoD-25-X048.flac")
                        , (58, "Kantilan-LoD-25-X058.flac")
                        , (68, "Kantilan-LoD-25-X068.flac")
                        , (78, "Kantilan-LoD-25-X078.flac")
                        , (87, "Kantilan-LoD-25-X087.flac")
                        , (97, "Kantilan-LoD-25-X097.flac")
                        , (107, "Kantilan-LoD-25-X107.flac")
                        , (117, "Kantilan-LoD-25-X117.flac")
                        , (127, "Kantilan-LoD-25-X127.flac")
                        ]
                    )
                    ]
                )
                , (94.34, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Kantilan-LoD-26-X009.flac")
                        , (19, "Kantilan-LoD-26-X019.flac")
                        , (29, "Kantilan-LoD-26-X029.flac")
                        , (39, "Kantilan-LoD-26-X039.flac")
                        , (48, "Kantilan-LoD-26-X048.flac")
                        , (58, "Kantilan-LoD-26-X058.flac")
                        , (68, "Kantilan-LoD-26-X068.flac")
                        , (78, "Kantilan-LoD-26-X078.flac")
                        , (87, "Kantilan-LoD-26-X087.flac")
                        , (97, "Kantilan-LoD-26-X097.flac")
                        , (107, "Kantilan-LoD-26-X107.flac")
                        , (117, "Kantilan-LoD-26-X117.flac")
                        , (127, "Kantilan-LoD-26-X127.flac")
                        ]
                    )
                    ]
                )
                , (96.11, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (10, "Kantilan-LoD-27-X010.flac")
                        , (21, "Kantilan-LoD-27-X021.flac")
                        , (31, "Kantilan-LoD-27-X031.flac")
                        , (42, "Kantilan-LoD-27-X042.flac")
                        , (52, "Kantilan-LoD-27-X052.flac")
                        , (63, "Kantilan-LoD-27-X063.flac")
                        , (74, "Kantilan-LoD-27-X074.flac")
                        , (84, "Kantilan-LoD-27-X084.flac")
                        , (95, "Kantilan-LoD-27-X095.flac")
                        , (105, "Kantilan-LoD-27-X105.flac")
                        , (116, "Kantilan-LoD-27-X116.flac")
                        , (127, "Kantilan-LoD-27-X127.flac")
                        ]
                    )
                    ]
                )
                , (98.96, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Kantilan-LoD-32-X018.flac")
                        , (27, "Kantilan-LoD-32-X027.flac")
                        , (36, "Kantilan-LoD-32-X036.flac")
                        , (45, "Kantilan-LoD-32-X045.flac")
                        , (54, "Kantilan-LoD-32-X054.flac")
                        , (63, "Kantilan-LoD-32-X063.flac")
                        , (72, "Kantilan-LoD-32-X072.flac")
                        , (81, "Kantilan-LoD-32-X081.flac")
                        , (90, "Kantilan-LoD-32-X090.flac")
                        , (99, "Kantilan-LoD-32-X099.flac")
                        , (108, "Kantilan-LoD-32-X108.flac")
                        , (117, "Kantilan-LoD-32-X117.flac")
                        , (127, "Kantilan-LoD-32-X127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        , (Isep, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (75.52, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (22, "Kantilan-Hi-12-A022.flac")
                        , (61, "Kantilan-Hi-12-A061.flac")
                        , (90, "Kantilan-Hi-12-A090.flac")
                        , (114, "Kantilan-Hi-12-A114.flac")
                        , (127, "Kantilan-Hi-12-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (40, "Kantilan-Hi-12-B040.flac")
                        , (58, "Kantilan-Hi-12-B058.flac")
                        , (74, "Kantilan-Hi-12-B074.flac")
                        , (89, "Kantilan-Hi-12-B089.flac")
                        , (104, "Kantilan-Hi-12-B104.flac")
                        , (117, "Kantilan-Hi-12-B117.flac")
                        , (127, "Kantilan-Hi-12-B127.flac")
                        ]
                    )
                    ]
                )
                , (77.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Kantilan-Hi-13-A018.flac")
                        , (41, "Kantilan-Hi-13-A041.flac")
                        , (60, "Kantilan-Hi-13-A060.flac")
                        , (80, "Kantilan-Hi-13-A080.flac")
                        , (99, "Kantilan-Hi-13-A099.flac")
                        , (116, "Kantilan-Hi-13-A116.flac")
                        , (127, "Kantilan-Hi-13-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (36, "Kantilan-Hi-13-B036.flac")
                        , (59, "Kantilan-Hi-13-B059.flac")
                        , (80, "Kantilan-Hi-13-B080.flac")
                        , (100, "Kantilan-Hi-13-B100.flac")
                        , (116, "Kantilan-Hi-13-B116.flac")
                        , (127, "Kantilan-Hi-13-B127.flac")
                        ]
                    )
                    ]
                )
                , (81.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (41, "Kantilan-Hi-15-A041.flac")
                        , (78, "Kantilan-Hi-15-A078.flac")
                        , (100, "Kantilan-Hi-15-A100.flac")
                        , (115, "Kantilan-Hi-15-A115.flac")
                        , (127, "Kantilan-Hi-15-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "Kantilan-Hi-15-B021.flac")
                        , (52, "Kantilan-Hi-15-B052.flac")
                        , (81, "Kantilan-Hi-15-B081.flac")
                        , (102, "Kantilan-Hi-15-B102.flac")
                        , (116, "Kantilan-Hi-15-B116.flac")
                        , (127, "Kantilan-Hi-15-B127.flac")
                        ]
                    )
                    ]
                )
                , (82.4, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Kantilan-Hi-16-A019.flac")
                        , (35, "Kantilan-Hi-16-A035.flac")
                        , (52, "Kantilan-Hi-16-A052.flac")
                        , (68, "Kantilan-Hi-16-A068.flac")
                        , (86, "Kantilan-Hi-16-A086.flac")
                        , (102, "Kantilan-Hi-16-A102.flac")
                        , (116, "Kantilan-Hi-16-A116.flac")
                        , (127, "Kantilan-Hi-16-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "Kantilan-Hi-16-B026.flac")
                        , (41, "Kantilan-Hi-16-B041.flac")
                        , (56, "Kantilan-Hi-16-B056.flac")
                        , (71, "Kantilan-Hi-16-B071.flac")
                        , (88, "Kantilan-Hi-16-B088.flac")
                        , (105, "Kantilan-Hi-16-B105.flac")
                        , (127, "Kantilan-Hi-16-B127.flac")
                        ]
                    )
                    ]
                )
                , (86.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (38, "Kantilan-Hi-21-A038.flac")
                        , (60, "Kantilan-Hi-21-A060.flac")
                        , (82, "Kantilan-Hi-21-A082.flac")
                        , (101, "Kantilan-Hi-21-A101.flac")
                        , (116, "Kantilan-Hi-21-A116.flac")
                        , (127, "Kantilan-Hi-21-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Kantilan-Hi-21-B018.flac")
                        , (43, "Kantilan-Hi-21-B043.flac")
                        , (63, "Kantilan-Hi-21-B063.flac")
                        , (83, "Kantilan-Hi-21-B083.flac")
                        , (101, "Kantilan-Hi-21-B101.flac")
                        , (116, "Kantilan-Hi-21-B116.flac")
                        , (127, "Kantilan-Hi-21-B127.flac")
                        ]
                    )
                    ]
                )
                , (87.49, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (22, "Kantilan-Hi-22-A022.flac")
                        , (44, "Kantilan-Hi-22-A044.flac")
                        , (63, "Kantilan-Hi-22-A063.flac")
                        , (82, "Kantilan-Hi-22-A082.flac")
                        , (100, "Kantilan-Hi-22-A100.flac")
                        , (116, "Kantilan-Hi-22-A116.flac")
                        , (127, "Kantilan-Hi-22-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (33, "Kantilan-Hi-22-B033.flac")
                        , (53, "Kantilan-Hi-22-B053.flac")
                        , (70, "Kantilan-Hi-22-B070.flac")
                        , (87, "Kantilan-Hi-22-B087.flac")
                        , (103, "Kantilan-Hi-22-B103.flac")
                        , (116, "Kantilan-Hi-22-B116.flac")
                        , (127, "Kantilan-Hi-22-B127.flac")
                        ]
                    )
                    ]
                )
                , (89.08, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (40, "Kantilan-Hi-23-A040.flac")
                        , (63, "Kantilan-Hi-23-A063.flac")
                        , (82, "Kantilan-Hi-23-A082.flac")
                        , (100, "Kantilan-Hi-23-A100.flac")
                        , (115, "Kantilan-Hi-23-A115.flac")
                        , (127, "Kantilan-Hi-23-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (32, "Kantilan-Hi-23-B032.flac")
                        , (63, "Kantilan-Hi-23-B063.flac")
                        , (87, "Kantilan-Hi-23-B087.flac")
                        , (106, "Kantilan-Hi-23-B106.flac")
                        , (127, "Kantilan-Hi-23-B127.flac")
                        ]
                    )
                    ]
                )
                , (91.72, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Kantilan-Hi-24-A018.flac")
                        , (44, "Kantilan-Hi-24-A044.flac")
                        , (65, "Kantilan-Hi-24-A065.flac")
                        , (83, "Kantilan-Hi-24-A083.flac")
                        , (97, "Kantilan-Hi-24-A097.flac")
                        , (113, "Kantilan-Hi-24-A113.flac")
                        , (127, "Kantilan-Hi-24-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (30, "Kantilan-Hi-24-B030.flac")
                        , (57, "Kantilan-Hi-24-B057.flac")
                        , (79, "Kantilan-Hi-24-B079.flac")
                        , (96, "Kantilan-Hi-24-B096.flac")
                        , (113, "Kantilan-Hi-24-B113.flac")
                        , (127, "Kantilan-Hi-24-B127.flac")
                        ]
                    )
                    ]
                )
                , (93.2, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Kantilan-Hi-25-A014.flac")
                        , (34, "Kantilan-Hi-25-A034.flac")
                        , (57, "Kantilan-Hi-25-A057.flac")
                        , (80, "Kantilan-Hi-25-A080.flac")
                        , (98, "Kantilan-Hi-25-A098.flac")
                        , (115, "Kantilan-Hi-25-A115.flac")
                        , (127, "Kantilan-Hi-25-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "Kantilan-Hi-25-B027.flac")
                        , (50, "Kantilan-Hi-25-B050.flac")
                        , (75, "Kantilan-Hi-25-B075.flac")
                        , (98, "Kantilan-Hi-25-B098.flac")
                        , (115, "Kantilan-Hi-25-B115.flac")
                        , (127, "Kantilan-Hi-25-B127.flac")
                        ]
                    )
                    ]
                )
                , (94.41, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Kantilan-Hi-26-A019.flac")
                        , (45, "Kantilan-Hi-26-A045.flac")
                        , (65, "Kantilan-Hi-26-A065.flac")
                        , (83, "Kantilan-Hi-26-A083.flac")
                        , (99, "Kantilan-Hi-26-A099.flac")
                        , (115, "Kantilan-Hi-26-A115.flac")
                        , (127, "Kantilan-Hi-26-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "Kantilan-Hi-26-B031.flac")
                        , (54, "Kantilan-Hi-26-B054.flac")
                        , (76, "Kantilan-Hi-26-B076.flac")
                        , (97, "Kantilan-Hi-26-B097.flac")
                        , (115, "Kantilan-Hi-26-B115.flac")
                        , (127, "Kantilan-Hi-26-B127.flac")
                        ]
                    )
                    ]
                )
                , (96.18, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (27, "Kantilan-Hi-27-A027.flac")
                        , (50, "Kantilan-Hi-27-A050.flac")
                        , (72, "Kantilan-Hi-27-A072.flac")
                        , (94, "Kantilan-Hi-27-A094.flac")
                        , (113, "Kantilan-Hi-27-A113.flac")
                        , (127, "Kantilan-Hi-27-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Kantilan-Hi-27-B018.flac")
                        , (43, "Kantilan-Hi-27-B043.flac")
                        , (64, "Kantilan-Hi-27-B064.flac")
                        , (88, "Kantilan-Hi-27-B088.flac")
                        , (111, "Kantilan-Hi-27-B111.flac")
                        , (127, "Kantilan-Hi-27-B127.flac")
                        ]
                    )
                    ]
                )
                , (99.02, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (29, "Kantilan-Hi-32-A029.flac")
                        , (48, "Kantilan-Hi-32-A048.flac")
                        , (66, "Kantilan-Hi-32-A066.flac")
                        , (84, "Kantilan-Hi-32-A084.flac")
                        , (101, "Kantilan-Hi-32-A101.flac")
                        , (115, "Kantilan-Hi-32-A115.flac")
                        , (127, "Kantilan-Hi-32-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Kantilan-Hi-32-B018.flac")
                        , (41, "Kantilan-Hi-32-B041.flac")
                        , (61, "Kantilan-Hi-32-B061.flac")
                        , (81, "Kantilan-Hi-32-B081.flac")
                        , (100, "Kantilan-Hi-32-B100.flac")
                        , (116, "Kantilan-Hi-32-B116.flac")
                        , (127, "Kantilan-Hi-32-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (75.52, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Kantilan-HiD-12-X023.flac")
                        , (34, "Kantilan-HiD-12-X034.flac")
                        , (46, "Kantilan-HiD-12-X046.flac")
                        , (57, "Kantilan-HiD-12-X057.flac")
                        , (69, "Kantilan-HiD-12-X069.flac")
                        , (86, "Kantilan-HiD-12-X086.flac")
                        , (103, "Kantilan-HiD-12-X103.flac")
                        , (115, "Kantilan-HiD-12-X115.flac")
                        , (127, "Kantilan-HiD-12-X127.flac")
                        ]
                    )
                    ]
                )
                , (77.1, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Kantilan-HiD-13-X015.flac")
                        , (25, "Kantilan-HiD-13-X025.flac")
                        , (35, "Kantilan-HiD-13-X035.flac")
                        , (48, "Kantilan-HiD-13-X048.flac")
                        , (58, "Kantilan-HiD-13-X058.flac")
                        , (68, "Kantilan-HiD-13-X068.flac")
                        , (78, "Kantilan-HiD-13-X078.flac")
                        , (87, "Kantilan-HiD-13-X087.flac")
                        , (97, "Kantilan-HiD-13-X097.flac")
                        , (107, "Kantilan-HiD-13-X107.flac")
                        , (117, "Kantilan-HiD-13-X117.flac")
                        , (127, "Kantilan-HiD-13-X127.flac")
                        ]
                    )
                    ]
                )
                , (81.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "Kantilan-HiD-15-X024.flac")
                        , (39, "Kantilan-HiD-15-X039.flac")
                        , (48, "Kantilan-HiD-15-X048.flac")
                        , (58, "Kantilan-HiD-15-X058.flac")
                        , (68, "Kantilan-HiD-15-X068.flac")
                        , (78, "Kantilan-HiD-15-X078.flac")
                        , (87, "Kantilan-HiD-15-X087.flac")
                        , (97, "Kantilan-HiD-15-X097.flac")
                        , (107, "Kantilan-HiD-15-X107.flac")
                        , (117, "Kantilan-HiD-15-X117.flac")
                        , (127, "Kantilan-HiD-15-X127.flac")
                        ]
                    )
                    ]
                )
                , (82.4, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Kantilan-HiD-16-X025.flac")
                        , (33, "Kantilan-HiD-16-X033.flac")
                        , (46, "Kantilan-HiD-16-X046.flac")
                        , (59, "Kantilan-HiD-16-X059.flac")
                        , (67, "Kantilan-HiD-16-X067.flac")
                        , (76, "Kantilan-HiD-16-X076.flac")
                        , (84, "Kantilan-HiD-16-X084.flac")
                        , (93, "Kantilan-HiD-16-X093.flac")
                        , (101, "Kantilan-HiD-16-X101.flac")
                        , (110, "Kantilan-HiD-16-X110.flac")
                        , (118, "Kantilan-HiD-16-X118.flac")
                        , (127, "Kantilan-HiD-16-X127.flac")
                        ]
                    )
                    ]
                )
                , (86.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (12, "Kantilan-HiD-21-X012.flac")
                        , (25, "Kantilan-HiD-21-X025.flac")
                        , (38, "Kantilan-HiD-21-X038.flac")
                        , (57, "Kantilan-HiD-21-X057.flac")
                        , (75, "Kantilan-HiD-21-X075.flac")
                        , (97, "Kantilan-HiD-21-X097.flac")
                        , (114, "Kantilan-HiD-21-X114.flac")
                        , (127, "Kantilan-HiD-21-X127.flac")
                        ]
                    )
                    ]
                )
                , (87.49, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (12, "Kantilan-HiD-22-X012.flac")
                        , (25, "Kantilan-HiD-22-X025.flac")
                        , (38, "Kantilan-HiD-22-X038.flac")
                        , (50, "Kantilan-HiD-22-X050.flac")
                        , (63, "Kantilan-HiD-22-X063.flac")
                        , (76, "Kantilan-HiD-22-X076.flac")
                        , (95, "Kantilan-HiD-22-X095.flac")
                        , (114, "Kantilan-HiD-22-X114.flac")
                        , (127, "Kantilan-HiD-22-X127.flac")
                        ]
                    )
                    ]
                )
                , (89.08, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (17, "Kantilan-HiD-23-X017.flac")
                        , (29, "Kantilan-HiD-23-X029.flac")
                        , (37, "Kantilan-HiD-23-X037.flac")
                        , (45, "Kantilan-HiD-23-X045.flac")
                        , (53, "Kantilan-HiD-23-X053.flac")
                        , (61, "Kantilan-HiD-23-X061.flac")
                        , (69, "Kantilan-HiD-23-X069.flac")
                        , (79, "Kantilan-HiD-23-X079.flac")
                        , (87, "Kantilan-HiD-23-X087.flac")
                        , (95, "Kantilan-HiD-23-X095.flac")
                        , (103, "Kantilan-HiD-23-X103.flac")
                        , (111, "Kantilan-HiD-23-X111.flac")
                        , (119, "Kantilan-HiD-23-X119.flac")
                        , (127, "Kantilan-HiD-23-X127.flac")
                        ]
                    )
                    ]
                )
                , (91.72, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (12, "Kantilan-HiD-24-X012.flac")
                        , (25, "Kantilan-HiD-24-X025.flac")
                        , (38, "Kantilan-HiD-24-X038.flac")
                        , (50, "Kantilan-HiD-24-X050.flac")
                        , (63, "Kantilan-HiD-24-X063.flac")
                        , (76, "Kantilan-HiD-24-X076.flac")
                        , (88, "Kantilan-HiD-24-X088.flac")
                        , (101, "Kantilan-HiD-24-X101.flac")
                        , (114, "Kantilan-HiD-24-X114.flac")
                        , (127, "Kantilan-HiD-24-X127.flac")
                        ]
                    )
                    ]
                )
                , (93.2, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Kantilan-HiD-25-X019.flac")
                        , (30, "Kantilan-HiD-25-X030.flac")
                        , (40, "Kantilan-HiD-25-X040.flac")
                        , (51, "Kantilan-HiD-25-X051.flac")
                        , (61, "Kantilan-HiD-25-X061.flac")
                        , (72, "Kantilan-HiD-25-X072.flac")
                        , (83, "Kantilan-HiD-25-X083.flac")
                        , (95, "Kantilan-HiD-25-X095.flac")
                        , (105, "Kantilan-HiD-25-X105.flac")
                        , (116, "Kantilan-HiD-25-X116.flac")
                        , (127, "Kantilan-HiD-25-X127.flac")
                        ]
                    )
                    ]
                )
                , (94.41, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Kantilan-HiD-26-X014.flac")
                        , (29, "Kantilan-HiD-26-X029.flac")
                        , (39, "Kantilan-HiD-26-X039.flac")
                        , (48, "Kantilan-HiD-26-X048.flac")
                        , (58, "Kantilan-HiD-26-X058.flac")
                        , (68, "Kantilan-HiD-26-X068.flac")
                        , (78, "Kantilan-HiD-26-X078.flac")
                        , (87, "Kantilan-HiD-26-X087.flac")
                        , (97, "Kantilan-HiD-26-X097.flac")
                        , (117, "Kantilan-HiD-26-X117.flac")
                        , (127, "Kantilan-HiD-26-X127.flac")
                        ]
                    )
                    ]
                )
                , (96.18, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (11, "Kantilan-HiD-27-X011.flac")
                        , (23, "Kantilan-HiD-27-X023.flac")
                        , (34, "Kantilan-HiD-27-X034.flac")
                        , (46, "Kantilan-HiD-27-X046.flac")
                        , (63, "Kantilan-HiD-27-X063.flac")
                        , (80, "Kantilan-HiD-27-X080.flac")
                        , (92, "Kantilan-HiD-27-X092.flac")
                        , (103, "Kantilan-HiD-27-X103.flac")
                        , (115, "Kantilan-HiD-27-X115.flac")
                        , (127, "Kantilan-HiD-27-X127.flac")
                        ]
                    )
                    ]
                )
                , (99.02, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (29, "Kantilan-HiD-32-X029.flac")
                        , (39, "Kantilan-HiD-32-X039.flac")
                        , (49, "Kantilan-HiD-32-X049.flac")
                        , (59, "Kantilan-HiD-32-X059.flac")
                        , (68, "Kantilan-HiD-32-X068.flac")
                        , (78, "Kantilan-HiD-32-X078.flac")
                        , (88, "Kantilan-HiD-32-X088.flac")
                        , (107, "Kantilan-HiD-32-X107.flac")
                        , (117, "Kantilan-HiD-32-X117.flac")
                        , (127, "Kantilan-HiD-32-X127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        ]
    )
    , (Ugal, Map.fromAscList
        [ (Umbang, Map.fromAscList
            [ (Open, Map.fromAscList
                [ (51.75, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (18, "Ugal-02-A018.flac")
                        , (32, "Ugal-02-A032.flac")
                        , (50, "Ugal-02-A050.flac")
                        , (68, "Ugal-02-A068.flac")
                        , (81, "Ugal-02-A081.flac")
                        , (96, "Ugal-02-A096.flac")
                        , (111, "Ugal-02-A111.flac")
                        , (121, "Ugal-02-A121.flac")
                        , (127, "Ugal-02-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (12, "Ugal-02-B012.flac")
                        , (31, "Ugal-02-B031.flac")
                        , (48, "Ugal-02-B048.flac")
                        , (65, "Ugal-02-B065.flac")
                        , (84, "Ugal-02-B084.flac")
                        , (98, "Ugal-02-B098.flac")
                        , (111, "Ugal-02-B111.flac")
                        , (121, "Ugal-02-B121.flac")
                        , (127, "Ugal-02-B127.flac")
                        ]
                    )
                    ]
                )
                , (53.15, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (14, "Ugal-03-A014.flac")
                        , (33, "Ugal-03-A033.flac")
                        , (53, "Ugal-03-A053.flac")
                        , (72, "Ugal-03-A072.flac")
                        , (86, "Ugal-03-A086.flac")
                        , (98, "Ugal-03-A098.flac")
                        , (111, "Ugal-03-A111.flac")
                        , (121, "Ugal-03-A121.flac")
                        , (127, "Ugal-03-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (15, "Ugal-03-B015.flac")
                        , (32, "Ugal-03-B032.flac")
                        , (46, "Ugal-03-B046.flac")
                        , (65, "Ugal-03-B065.flac")
                        , (85, "Ugal-03-B085.flac")
                        , (98, "Ugal-03-B098.flac")
                        , (110, "Ugal-03-B110.flac")
                        , (121, "Ugal-03-B121.flac")
                        , (127, "Ugal-03-B127.flac")
                        ]
                    )
                    ]
                )
                , (57.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (22, "Ugal-05-A022.flac")
                        , (38, "Ugal-05-A038.flac")
                        , (53, "Ugal-05-A053.flac")
                        , (68, "Ugal-05-A068.flac")
                        , (80, "Ugal-05-A080.flac")
                        , (93, "Ugal-05-A093.flac")
                        , (108, "Ugal-05-A108.flac")
                        , (120, "Ugal-05-A120.flac")
                        , (127, "Ugal-05-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (10, "Ugal-05-B010.flac")
                        , (23, "Ugal-05-B023.flac")
                        , (39, "Ugal-05-B039.flac")
                        , (54, "Ugal-05-B054.flac")
                        , (68, "Ugal-05-B068.flac")
                        , (81, "Ugal-05-B081.flac")
                        , (95, "Ugal-05-B095.flac")
                        , (109, "Ugal-05-B109.flac")
                        , (120, "Ugal-05-B120.flac")
                        , (127, "Ugal-05-B127.flac")
                        ]
                    )
                    ]
                )
                , (58.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (28, "Ugal-06-A028.flac")
                        , (46, "Ugal-06-A046.flac")
                        , (65, "Ugal-06-A065.flac")
                        , (81, "Ugal-06-A081.flac")
                        , (97, "Ugal-06-A097.flac")
                        , (111, "Ugal-06-A111.flac")
                        , (127, "Ugal-06-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (29, "Ugal-06-B029.flac")
                        , (46, "Ugal-06-B046.flac")
                        , (59, "Ugal-06-B059.flac")
                        , (73, "Ugal-06-B073.flac")
                        , (88, "Ugal-06-B088.flac")
                        , (102, "Ugal-06-B102.flac")
                        , (116, "Ugal-06-B116.flac")
                        , (127, "Ugal-06-B127.flac")
                        ]
                    )
                    ]
                )
                , (62.36, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (10, "Ugal-11-A010.flac")
                        , (23, "Ugal-11-A023.flac")
                        , (38, "Ugal-11-A038.flac")
                        , (54, "Ugal-11-A054.flac")
                        , (70, "Ugal-11-A070.flac")
                        , (85, "Ugal-11-A085.flac")
                        , (100, "Ugal-11-A100.flac")
                        , (116, "Ugal-11-A116.flac")
                        , (127, "Ugal-11-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (18, "Ugal-11-B018.flac")
                        , (33, "Ugal-11-B033.flac")
                        , (50, "Ugal-11-B050.flac")
                        , (71, "Ugal-11-B071.flac")
                        , (95, "Ugal-11-B095.flac")
                        , (108, "Ugal-11-B108.flac")
                        , (118, "Ugal-11-B118.flac")
                        , (127, "Ugal-11-B127.flac")
                        ]
                    )
                    ]
                )
                , (63.53, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "Ugal-12-A023.flac")
                        , (50, "Ugal-12-A050.flac")
                        , (71, "Ugal-12-A071.flac")
                        , (90, "Ugal-12-A090.flac")
                        , (104, "Ugal-12-A104.flac")
                        , (117, "Ugal-12-A117.flac")
                        , (127, "Ugal-12-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "Ugal-12-B021.flac")
                        , (49, "Ugal-12-B049.flac")
                        , (69, "Ugal-12-B069.flac")
                        , (88, "Ugal-12-B088.flac")
                        , (104, "Ugal-12-B104.flac")
                        , (116, "Ugal-12-B116.flac")
                        , (127, "Ugal-12-B127.flac")
                        ]
                    )
                    ]
                )
                , (65.05, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (13, "Ugal-13-A013.flac")
                        , (31, "Ugal-13-A031.flac")
                        , (46, "Ugal-13-A046.flac")
                        , (61, "Ugal-13-A061.flac")
                        , (82, "Ugal-13-A082.flac")
                        , (99, "Ugal-13-A099.flac")
                        , (114, "Ugal-13-A114.flac")
                        , (127, "Ugal-13-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (16, "Ugal-13-B016.flac")
                        , (37, "Ugal-13-B037.flac")
                        , (53, "Ugal-13-B053.flac")
                        , (71, "Ugal-13-B071.flac")
                        , (91, "Ugal-13-B091.flac")
                        , (108, "Ugal-13-B108.flac")
                        , (121, "Ugal-13-B121.flac")
                        , (127, "Ugal-13-B127.flac")
                        ]
                    )
                    ]
                )
                , (67.65, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (25, "Ugal-14-A025.flac")
                        , (39, "Ugal-14-A039.flac")
                        , (53, "Ugal-14-A053.flac")
                        , (69, "Ugal-14-A069.flac")
                        , (87, "Ugal-14-A087.flac")
                        , (102, "Ugal-14-A102.flac")
                        , (116, "Ugal-14-A116.flac")
                        , (127, "Ugal-14-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (17, "Ugal-14-B017.flac")
                        , (31, "Ugal-14-B031.flac")
                        , (46, "Ugal-14-B046.flac")
                        , (62, "Ugal-14-B062.flac")
                        , (79, "Ugal-14-B079.flac")
                        , (93, "Ugal-14-B093.flac")
                        , (106, "Ugal-14-B106.flac")
                        , (118, "Ugal-14-B118.flac")
                        , (127, "Ugal-14-B127.flac")
                        ]
                    )
                    ]
                )
                , (69.2, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Ugal-15-A015.flac")
                        , (27, "Ugal-15-A027.flac")
                        , (53, "Ugal-15-A053.flac")
                        , (68, "Ugal-15-A068.flac")
                        , (81, "Ugal-15-A081.flac")
                        , (92, "Ugal-15-A092.flac")
                        , (107, "Ugal-15-A107.flac")
                        , (119, "Ugal-15-A119.flac")
                        , (127, "Ugal-15-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (29, "Ugal-15-B029.flac")
                        , (46, "Ugal-15-B046.flac")
                        , (64, "Ugal-15-B064.flac")
                        , (78, "Ugal-15-B078.flac")
                        , (93, "Ugal-15-B093.flac")
                        , (108, "Ugal-15-B108.flac")
                        , (120, "Ugal-15-B120.flac")
                        , (127, "Ugal-15-B127.flac")
                        ]
                    )
                    ]
                )
                , (70.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "Ugal-16-A019.flac")
                        , (35, "Ugal-16-A035.flac")
                        , (51, "Ugal-16-A051.flac")
                        , (67, "Ugal-16-A067.flac")
                        , (83, "Ugal-16-A083.flac")
                        , (99, "Ugal-16-A099.flac")
                        , (115, "Ugal-16-A115.flac")
                        , (127, "Ugal-16-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (25, "Ugal-16-B025.flac")
                        , (42, "Ugal-16-B042.flac")
                        , (59, "Ugal-16-B059.flac")
                        , (76, "Ugal-16-B076.flac")
                        , (92, "Ugal-16-B092.flac")
                        , (110, "Ugal-16-B110.flac")
                        , (127, "Ugal-16-B127.flac")
                        ]
                    )
                    ]
                )
                , (72.16, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (9, "Ugal-17-A009.flac")
                        , (23, "Ugal-17-A023.flac")
                        , (36, "Ugal-17-A036.flac")
                        , (47, "Ugal-17-A047.flac")
                        , (58, "Ugal-17-A058.flac")
                        , (69, "Ugal-17-A069.flac")
                        , (80, "Ugal-17-A080.flac")
                        , (91, "Ugal-17-A091.flac")
                        , (102, "Ugal-17-A102.flac")
                        , (116, "Ugal-17-A116.flac")
                        , (127, "Ugal-17-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (10, "Ugal-17-B010.flac")
                        , (25, "Ugal-17-B025.flac")
                        , (39, "Ugal-17-B039.flac")
                        , (52, "Ugal-17-B052.flac")
                        , (65, "Ugal-17-B065.flac")
                        , (76, "Ugal-17-B076.flac")
                        , (87, "Ugal-17-B087.flac")
                        , (98, "Ugal-17-B098.flac")
                        , (109, "Ugal-17-B109.flac")
                        , (119, "Ugal-17-B119.flac")
                        , (127, "Ugal-17-B127.flac")
                        ]
                    )
                    ]
                )
                , (74.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (15, "Ugal-21-A015.flac")
                        , (29, "Ugal-21-A029.flac")
                        , (42, "Ugal-21-A042.flac")
                        , (53, "Ugal-21-A053.flac")
                        , (65, "Ugal-21-A065.flac")
                        , (80, "Ugal-21-A080.flac")
                        , (94, "Ugal-21-A094.flac")
                        , (106, "Ugal-21-A106.flac")
                        , (119, "Ugal-21-A119.flac")
                        , (127, "Ugal-21-A127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (8, "Ugal-21-B008.flac")
                        , (22, "Ugal-21-B022.flac")
                        , (35, "Ugal-21-B035.flac")
                        , (49, "Ugal-21-B049.flac")
                        , (63, "Ugal-21-B063.flac")
                        , (78, "Ugal-21-B078.flac")
                        , (92, "Ugal-21-B092.flac")
                        , (102, "Ugal-21-B102.flac")
                        , (116, "Ugal-21-B116.flac")
                        , (127, "Ugal-21-B127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            , (Mute, Map.fromAscList
                [ (51.75, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (42, "UgalD-02-XA042.flac")
                        , (58, "UgalD-02-XA058.flac")
                        , (74, "UgalD-02-XA074.flac")
                        , (90, "UgalD-02-XA090.flac")
                        , (106, "UgalD-02-XA106.flac")
                        , (119, "UgalD-02-XA119.flac")
                        , (127, "UgalD-02-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (35, "UgalD-02-XB035.flac")
                        , (51, "UgalD-02-XB051.flac")
                        , (68, "UgalD-02-XB068.flac")
                        , (86, "UgalD-02-XB086.flac")
                        , (103, "UgalD-02-XB103.flac")
                        , (117, "UgalD-02-XB117.flac")
                        , (127, "UgalD-02-XB127.flac")
                        ]
                    )
                    ]
                )
                , (53.15, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (33, "UgalD-03-XA033.flac")
                        , (45, "UgalD-03-XA045.flac")
                        , (57, "UgalD-03-XA057.flac")
                        , (69, "UgalD-03-XA069.flac")
                        , (81, "UgalD-03-XA081.flac")
                        , (93, "UgalD-03-XA093.flac")
                        , (105, "UgalD-03-XA105.flac")
                        , (117, "UgalD-03-XA117.flac")
                        , (127, "UgalD-03-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (27, "UgalD-03-XB027.flac")
                        , (39, "UgalD-03-XB039.flac")
                        , (51, "UgalD-03-XB051.flac")
                        , (63, "UgalD-03-XB063.flac")
                        , (75, "UgalD-03-XB075.flac")
                        , (88, "UgalD-03-XB088.flac")
                        , (103, "UgalD-03-XB103.flac")
                        , (118, "UgalD-03-XB118.flac")
                        , (127, "UgalD-03-XB127.flac")
                        ]
                    )
                    ]
                )
                , (57.21, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "UgalD-05-XA031.flac")
                        , (47, "UgalD-05-XA047.flac")
                        , (61, "UgalD-05-XA061.flac")
                        , (75, "UgalD-05-XA075.flac")
                        , (90, "UgalD-05-XA090.flac")
                        , (104, "UgalD-05-XA104.flac")
                        , (118, "UgalD-05-XA118.flac")
                        , (127, "UgalD-05-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (34, "UgalD-05-XB034.flac")
                        , (46, "UgalD-05-XB046.flac")
                        , (59, "UgalD-05-XB059.flac")
                        , (72, "UgalD-05-XB072.flac")
                        , (86, "UgalD-05-XB086.flac")
                        , (103, "UgalD-05-XB103.flac")
                        , (117, "UgalD-05-XB117.flac")
                        , (127, "UgalD-05-XB127.flac")
                        ]
                    )
                    ]
                )
                , (58.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (30, "UgalD-06-XA030.flac")
                        , (43, "UgalD-06-XA043.flac")
                        , (55, "UgalD-06-XA055.flac")
                        , (67, "UgalD-06-XA067.flac")
                        , (80, "UgalD-06-XA080.flac")
                        , (93, "UgalD-06-XA093.flac")
                        , (106, "UgalD-06-XA106.flac")
                        , (118, "UgalD-06-XA118.flac")
                        , (127, "UgalD-06-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "UgalD-06-XB021.flac")
                        , (33, "UgalD-06-XB033.flac")
                        , (45, "UgalD-06-XB045.flac")
                        , (57, "UgalD-06-XB057.flac")
                        , (69, "UgalD-06-XB069.flac")
                        , (81, "UgalD-06-XB081.flac")
                        , (93, "UgalD-06-XB093.flac")
                        , (105, "UgalD-06-XB105.flac")
                        , (117, "UgalD-06-XB117.flac")
                        , (127, "UgalD-06-XB127.flac")
                        ]
                    )
                    ]
                )
                , (62.36, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "UgalD-11-XA031.flac")
                        , (43, "UgalD-11-XA043.flac")
                        , (55, "UgalD-11-XA055.flac")
                        , (67, "UgalD-11-XA067.flac")
                        , (80, "UgalD-11-XA080.flac")
                        , (93, "UgalD-11-XA093.flac")
                        , (106, "UgalD-11-XA106.flac")
                        , (118, "UgalD-11-XA118.flac")
                        , (127, "UgalD-11-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (21, "UgalD-11-XB021.flac")
                        , (33, "UgalD-11-XB033.flac")
                        , (45, "UgalD-11-XB045.flac")
                        , (57, "UgalD-11-XB057.flac")
                        , (69, "UgalD-11-XB069.flac")
                        , (81, "UgalD-11-XB081.flac")
                        , (93, "UgalD-11-XB093.flac")
                        , (105, "UgalD-11-XB105.flac")
                        , (117, "UgalD-11-XB117.flac")
                        , (127, "UgalD-11-XB127.flac")
                        ]
                    )
                    ]
                )
                , (63.53, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (24, "UgalD-12-XA024.flac")
                        , (36, "UgalD-12-XA036.flac")
                        , (48, "UgalD-12-XA048.flac")
                        , (61, "UgalD-12-XA061.flac")
                        , (73, "UgalD-12-XA073.flac")
                        , (84, "UgalD-12-XA084.flac")
                        , (96, "UgalD-12-XA096.flac")
                        , (109, "UgalD-12-XA109.flac")
                        , (119, "UgalD-12-XA119.flac")
                        , (127, "UgalD-12-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (30, "UgalD-12-XB030.flac")
                        , (42, "UgalD-12-XB042.flac")
                        , (54, "UgalD-12-XB054.flac")
                        , (66, "UgalD-12-XB066.flac")
                        , (78, "UgalD-12-XB078.flac")
                        , (91, "UgalD-12-XB091.flac")
                        , (105, "UgalD-12-XB105.flac")
                        , (118, "UgalD-12-XB118.flac")
                        , (127, "UgalD-12-XB127.flac")
                        ]
                    )
                    ]
                )
                , (65.05, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (29, "UgalD-13-XA029.flac")
                        , (40, "UgalD-13-XA040.flac")
                        , (51, "UgalD-13-XA051.flac")
                        , (65, "UgalD-13-XA065.flac")
                        , (77, "UgalD-13-XA077.flac")
                        , (87, "UgalD-13-XA087.flac")
                        , (98, "UgalD-13-XA098.flac")
                        , (110, "UgalD-13-XA110.flac")
                        , (119, "UgalD-13-XA119.flac")
                        , (127, "UgalD-13-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (29, "UgalD-13-XB029.flac")
                        , (42, "UgalD-13-XB042.flac")
                        , (53, "UgalD-13-XB053.flac")
                        , (65, "UgalD-13-XB065.flac")
                        , (78, "UgalD-13-XB078.flac")
                        , (90, "UgalD-13-XB090.flac")
                        , (100, "UgalD-13-XB100.flac")
                        , (110, "UgalD-13-XB110.flac")
                        , (120, "UgalD-13-XB120.flac")
                        , (127, "UgalD-13-XB127.flac")
                        ]
                    )
                    ]
                )
                , (67.65, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (19, "UgalD-14-XA019.flac")
                        , (34, "UgalD-14-XA034.flac")
                        , (49, "UgalD-14-XA049.flac")
                        , (63, "UgalD-14-XA063.flac")
                        , (74, "UgalD-14-XA074.flac")
                        , (86, "UgalD-14-XA086.flac")
                        , (98, "UgalD-14-XA098.flac")
                        , (109, "UgalD-14-XA109.flac")
                        , (119, "UgalD-14-XA119.flac")
                        , (127, "UgalD-14-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (31, "UgalD-14-XB031.flac")
                        , (47, "UgalD-14-XB047.flac")
                        , (60, "UgalD-14-XB060.flac")
                        , (71, "UgalD-14-XB071.flac")
                        , (82, "UgalD-14-XB082.flac")
                        , (94, "UgalD-14-XB094.flac")
                        , (106, "UgalD-14-XB106.flac")
                        , (118, "UgalD-14-XB118.flac")
                        , (127, "UgalD-14-XB127.flac")
                        ]
                    )
                    ]
                )
                , (69.2, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (31, "UgalD-15-XA031.flac")
                        , (46, "UgalD-15-XA046.flac")
                        , (58, "UgalD-15-XA058.flac")
                        , (71, "UgalD-15-XA071.flac")
                        , (84, "UgalD-15-XA084.flac")
                        , (97, "UgalD-15-XA097.flac")
                        , (110, "UgalD-15-XA110.flac")
                        , (120, "UgalD-15-XA120.flac")
                        , (127, "UgalD-15-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (24, "UgalD-15-XB024.flac")
                        , (41, "UgalD-15-XB041.flac")
                        , (54, "UgalD-15-XB054.flac")
                        , (68, "UgalD-15-XB068.flac")
                        , (80, "UgalD-15-XB080.flac")
                        , (92, "UgalD-15-XB092.flac")
                        , (106, "UgalD-15-XB106.flac")
                        , (117, "UgalD-15-XB117.flac")
                        , (127, "UgalD-15-XB127.flac")
                        ]
                    )
                    ]
                )
                , (70.38, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (33, "UgalD-16-XA033.flac")
                        , (50, "UgalD-16-XA050.flac")
                        , (63, "UgalD-16-XA063.flac")
                        , (76, "UgalD-16-XA076.flac")
                        , (89, "UgalD-16-XA089.flac")
                        , (99, "UgalD-16-XA099.flac")
                        , (109, "UgalD-16-XA109.flac")
                        , (119, "UgalD-16-XA119.flac")
                        , (127, "UgalD-16-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (29, "UgalD-16-XB029.flac")
                        , (47, "UgalD-16-XB047.flac")
                        , (63, "UgalD-16-XB063.flac")
                        , (74, "UgalD-16-XB074.flac")
                        , (85, "UgalD-16-XB085.flac")
                        , (97, "UgalD-16-XB097.flac")
                        , (109, "UgalD-16-XB109.flac")
                        , (120, "UgalD-16-XB120.flac")
                        , (127, "UgalD-16-XB127.flac")
                        ]
                    )
                    ]
                )
                , (72.16, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (26, "UgalD-17-XA026.flac")
                        , (40, "UgalD-17-XA040.flac")
                        , (54, "UgalD-17-XA054.flac")
                        , (67, "UgalD-17-XA067.flac")
                        , (80, "UgalD-17-XA080.flac")
                        , (90, "UgalD-17-XA090.flac")
                        , (103, "UgalD-17-XA103.flac")
                        , (113, "UgalD-17-XA113.flac")
                        , (121, "UgalD-17-XA121.flac")
                        , (127, "UgalD-17-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (23, "UgalD-17-XB023.flac")
                        , (34, "UgalD-17-XB034.flac")
                        , (47, "UgalD-17-XB047.flac")
                        , (60, "UgalD-17-XB060.flac")
                        , (73, "UgalD-17-XB073.flac")
                        , (85, "UgalD-17-XB085.flac")
                        , (98, "UgalD-17-XB098.flac")
                        , (109, "UgalD-17-XB109.flac")
                        , (119, "UgalD-17-XB119.flac")
                        , (127, "UgalD-17-XB127.flac")
                        ]
                    )
                    ]
                )
                , (74.35, Map.fromAscList
                    [ (0, Map.fromAscList
                        [ (23, "UgalD-21-XA023.flac")
                        , (31, "UgalD-21-XA031.flac")
                        , (38, "UgalD-21-XA038.flac")
                        , (48, "UgalD-21-XA048.flac")
                        , (60, "UgalD-21-XA060.flac")
                        , (71, "UgalD-21-XA071.flac")
                        , (83, "UgalD-21-XA083.flac")
                        , (95, "UgalD-21-XA095.flac")
                        , (105, "UgalD-21-XA105.flac")
                        , (111, "UgalD-21-XA111.flac")
                        , (116, "UgalD-21-XA116.flac")
                        , (122, "UgalD-21-XA122.flac")
                        , (127, "UgalD-21-XA127.flac")
                        ]
                    )
                    , (1, Map.fromAscList
                        [ (26, "UgalD-21-XB026.flac")
                        , (37, "UgalD-21-XB037.flac")
                        , (48, "UgalD-21-XB048.flac")
                        , (59, "UgalD-21-XB059.flac")
                        , (66, "UgalD-21-XB066.flac")
                        , (75, "UgalD-21-XB075.flac")
                        , (88, "UgalD-21-XB088.flac")
                        , (98, "UgalD-21-XB098.flac")
                        , (109, "UgalD-21-XB109.flac")
                        , (119, "UgalD-21-XB119.flac")
                        , (127, "UgalD-21-XB127.flac")
                        ]
                    )
                    ]
                )
                ]
            )
            ]
        )
        ]
    )
    ]

gongSamples :: Gong -> [((Util.Velocity, Util.Velocity), FilePath)]
gongSamples = \case
    GongLanang ->
        [ ((0, 20), "Gong Lanang-A020.flac")
        , ((0, 20), "Gong Lanang-B020.flac")
        , ((0, 34), "Gong Lanang-C034.flac")
        , ((21, 34), "Gong Lanang-A034.flac")
        , ((21, 36), "Gong Lanang-B036.flac")
        , ((35, 50), "Gong Lanang-A050.flac")
        , ((35, 50), "Gong Lanang-C050.flac")
        , ((37, 52), "Gong Lanang-B052.flac")
        , ((51, 70), "Gong Lanang-A070.flac")
        , ((51, 71), "Gong Lanang-C071.flac")
        , ((53, 68), "Gong Lanang-B068.flac")
        , ((69, 89), "Gong Lanang-B089.flac")
        , ((71, 87), "Gong Lanang-A087.flac")
        , ((72, 88), "Gong Lanang-C088.flac")
        , ((88, 103), "Gong Lanang-A103.flac")
        , ((89, 102), "Gong Lanang-C102.flac")
        , ((90, 106), "Gong Lanang-B106.flac")
        , ((103, 117), "Gong Lanang-C117.flac")
        , ((104, 117), "Gong Lanang-A117.flac")
        , ((107, 118), "Gong Lanang-B118.flac")
        , ((118, 127), "Gong Lanang-A127.flac")
        , ((118, 127), "Gong Lanang-C127.flac")
        , ((119, 127), "Gong Lanang-B127.flac")
        ]
    GongWadon ->
        [ ((0, 26), "Gong Wadon-A026.flac")
        , ((0, 27), "Gong Wadon-B027.flac")
        , ((0, 26), "Gong Wadon-C026.flac")
        , ((27, 38), "Gong Wadon-A038.flac")
        , ((27, 38), "Gong Wadon-C038.flac")
        , ((28, 42), "Gong Wadon-B042.flac")
        , ((39, 47), "Gong Wadon-A047.flac")
        , ((39, 48), "Gong Wadon-C048.flac")
        , ((43, 55), "Gong Wadon-B055.flac")
        , ((48, 58), "Gong Wadon-A058.flac")
        , ((49, 56), "Gong Wadon-C056.flac")
        , ((56, 65), "Gong Wadon-B065.flac")
        , ((57, 67), "Gong Wadon-C067.flac")
        , ((59, 67), "Gong Wadon-A067.flac")
        , ((66, 77), "Gong Wadon-B077.flac")
        , ((68, 77), "Gong Wadon-A077.flac")
        , ((68, 77), "Gong Wadon-C077.flac")
        , ((78, 87), "Gong Wadon-A087.flac")
        , ((78, 86), "Gong Wadon-B086.flac")
        , ((78, 87), "Gong Wadon-C087.flac")
        , ((87, 96), "Gong Wadon-B096.flac")
        , ((88, 98), "Gong Wadon-A098.flac")
        , ((88, 97), "Gong Wadon-C097.flac")
        , ((97, 107), "Gong Wadon-B107.flac")
        , ((98, 107), "Gong Wadon-C107.flac")
        , ((99, 108), "Gong Wadon-A108.flac")
        , ((108, 115), "Gong Wadon-B115.flac")
        , ((108, 116), "Gong Wadon-C116.flac")
        , ((109, 117), "Gong Wadon-A117.flac")
        , ((116, 122), "Gong Wadon-B122.flac")
        , ((117, 122), "Gong Wadon-C122.flac")
        , ((118, 123), "Gong Wadon-A123.flac")
        , ((123, 127), "Gong Wadon-B127.flac")
        , ((123, 127), "Gong Wadon-C127.flac")
        , ((124, 127), "Gong Wadon-A127.flac")
        ]
    Kempur ->
        [ ((0, 36), "Kempur-A036.flac")
        , ((0, 36), "Kempur-B036.flac")
        , ((0, 36), "Kempur-C036.flac")
        , ((37, 55), "Kempur-A055.flac")
        , ((37, 54), "Kempur-B054.flac")
        , ((37, 58), "Kempur-C058.flac")
        , ((55, 68), "Kempur-B068.flac")
        , ((56, 72), "Kempur-A072.flac")
        , ((59, 72), "Kempur-C072.flac")
        , ((69, 81), "Kempur-B081.flac")
        , ((73, 89), "Kempur-A089.flac")
        , ((73, 82), "Kempur-C082.flac")
        , ((82, 94), "Kempur-B094.flac")
        , ((83, 94), "Kempur-C094.flac")
        , ((90, 106), "Kempur-A106.flac")
        , ((95, 106), "Kempur-B106.flac")
        , ((95, 108), "Kempur-C108.flac")
        , ((107, 119), "Kempur-A119.flac")
        , ((107, 118), "Kempur-B118.flac")
        , ((109, 119), "Kempur-C119.flac")
        , ((119, 127), "Kempur-B127.flac")
        , ((120, 127), "Kempur-A127.flac")
        , ((120, 127), "Kempur-C127.flac")
        ]
    Kemong ->
        [ ((0, 15), "Klentong-A015.flac")
        , ((0, 27), "Klentong-B027.flac")
        , ((0, 18), "Klentong-C018.flac")
        , ((16, 39), "Klentong-A039.flac")
        , ((19, 46), "Klentong-C046.flac")
        , ((28, 54), "Klentong-B054.flac")
        , ((40, 63), "Klentong-A063.flac")
        , ((47, 70), "Klentong-C070.flac")
        , ((55, 77), "Klentong-B077.flac")
        , ((64, 87), "Klentong-A087.flac")
        , ((71, 94), "Klentong-C094.flac")
        , ((78, 102), "Klentong-B102.flac")
        , ((88, 111), "Klentong-A111.flac")
        , ((95, 127), "Klentong-C127.flac")
        , ((103, 127), "Klentong-B127.flac")
        , ((112, 127), "Klentong-A127.flac")
        ]
