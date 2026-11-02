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
patches =
    [ gongPatch
    , make Jegog Umbang
    , make Jegog Isep
    , make Calung Umbang
    , make Calung Isep
    ]
    -- CUtil.simpleDrum CUtil.MidiThru Nothing gongStrokes (scPatch "gong")
    -- : CUtil.simpleDrum CUtil.MidiThru Nothing kempliKajarNotes
    --     (scPatch "kempli")
    -- : reyongKs (rangedPatch Legong.reyongRange "reyong")
    -- : rangedPatch Legong.trompongRange "trompong"
    -- : concat
    -- [ pasang True (rangeOf Legong.jegog) "jegog"
    -- , pasang True (rangeOf Legong.calung) "calung"
    -- , pasang True (rangeOf Legong.penyacah) "penyacah"
    -- , tunggal False Legong.ugalRange "ugal"
    -- , pasang False (rangeOf Legong.pemade) "pemade"
    -- , pasang False (rangeOf Legong.kantilan) "kantilan"
    -- ]
    where
    make inst tuning =
        (Patch.patch $ "sc-" <> txt instS <> "-" <> Util.showtLower tuning)
        { Patch._dir = dir
        , Patch._convert = convert inst tuning
        , Patch._karyaPatch = ImInst.code #= code inst tuning $
            ImInst.range (instRange inst) $ setTuning tuning $
            ImInst.makePatch $
            -- Lib.Bali.supportVariableMute $
            Util.patchPitchDynVar attributeMap
        , Patch._allFilenames = allFilenames inst tuning
        }
        where
        instS = Util.showLower inst
        -- data/sampler/sc-gamelan/jegog
        dir = baseDir </> instS
        code inst tuning = Lib.Bali.zeroDurMute 0.65
            <> Util.thru dir (convert inst tuning)
            -- <> ImInst.postproc DUtil.withSymbolicPitch
    setTuning tuning = ImInst.environ EnvKey.tuning (ShowVal.showVal tuning)

-- * instruments

instRange :: Instrument -> Scale.Range
instRange inst = BaliScales.instrumentRange $ case inst of
    Jegog -> Legong.jegog
    Calung -> Legong.calung
    Ugal -> Legong.ugal
    Pemade -> Legong.pemade
    Kantilan -> Legong.kantilan

data Instrument = Jegog | Calung | Pemade | Kantilan | Ugal
    deriving (Eq, Ord, Show, Read)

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
    (sampleNn, sampleDyn, fname) <- tryJust "no sample" $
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
    arts = fromMaybe mempty $ Map.lookup tuning =<< Map.lookup inst sampleMap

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
    Pemade -> \case
        Umbang -> mempty
        Isep -> mempty
    Kantilan -> \case
        Umbang -> mempty
        Isep -> mempty
    Ugal -> \case
        Umbang -> mempty
        Isep -> mempty
    where
    make = Map.fromAscList . zip [1..]

-- * generate sampleMap

_makeSampleMap :: Instrument -> IO ()
_makeSampleMap inst = do
    smap <- getSampleMap inst
    putStrLn "sampleMap :: SampleMap"
    putStr "sampleMap = "
    mapM_ Text.IO.putStrLn $ prettySampleMap smap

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
gongConvertMap = Drum.ConvertMap
    { dynRange = (0.9, 1.1)
    , naturalNn = Just gongNn
    , muteTime = Nothing
    , getFilename = gongFilename
    , allFilenames = gongAllFilenames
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
