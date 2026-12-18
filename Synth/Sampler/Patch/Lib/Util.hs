-- Copyright 2018 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | General utilities for sampler patches.
module Synth.Sampler.Patch.Lib.Util where
import qualified Control.Monad.Except as Except
import qualified Data.Char as Char
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified GHC.Stack as Stack

import qualified Util.Lists as Lists
import qualified Util.Maps as Maps
import qualified Util.Num as Num

import qualified Cmd.Instrument.ImInst as ImInst
import qualified Derive.Attrs as Attrs
import qualified Instrument.Common as Common
import qualified Perform.Im.Patch as Im.Patch
import qualified Perform.Pitch as Pitch
import qualified Perform.RealTime as RealTime
import qualified Synth.Lib.AUtil as AUtil
import qualified Synth.Sampler.Patch as Patch
import qualified Synth.Sampler.Sample as Sample
import qualified Synth.Shared.Control as Control
import qualified Synth.Shared.Note as Note
import qualified Synth.Shared.Signal as Signal
import qualified Synth.Shared.Thru as Thru

import           Global
import           Synth.Types


data SampleFormat = Wav | Flac deriving (Eq, Show)

extension :: SampleFormat -> String
extension = \case
    Wav -> ".wav"
    Flac -> ".flac"

-- * im patch

-- | Patch with standard controls.
patchPitchDynVar :: Common.AttributeMap a -> Im.Patch.Patch
patchPitchDynVar attributeMap = Im.Patch.patch
    { Im.Patch.patchControls = mconcat
        [ Control.supportPitch
        , Control.supportDyn
        , Control.supportVariation
        ]
    , Im.Patch.patchAttributeMap = const () <$> attributeMap
    }

-- * preprocess

nextsBy :: Eq key => (a -> key) -> [a] -> [(a, [a])]
nextsBy key xs = zipWith extract xs (drop 1 (List.tails xs))
    where extract x xs = (x, filter ((== key x) . key) xs)

nexts :: [a] -> [(a, [a])]
nexts xs = zip xs (drop 1 (List.tails xs))


-- * convert

-- ** pitch

symbolicPitch :: Except.MonadError Text m => Note.Note
    -> m (Either Pitch.Note Pitch.NoteNumber)
symbolicPitch note
    | Text.null (Note.element note) = Right <$> initialPitch note
    | otherwise = pure $ Left $ Pitch.Note $ Note.element note

initialPitch :: Except.MonadError Text m => Note.Note -> m Pitch.NoteNumber
initialPitch = tryJust "no pitch" . Note.initialPitch

-- | Find a value (presumably a FileName) and pitch ratio for a simple patch
-- with a static NoteNumber mapping.
findPitchRatio :: Map Pitch.NoteNumber a -> Pitch.NoteNumber -> (a, Signal.Y)
findPitchRatio nnToSample nn = (fname, Sample.pitchToRatio sampleNn nn)
    where
    (sampleNn, fname) = fromMaybe (error "findPitch: empty nnToSample") $
        Maps.lookupClosest nn nnToSample

-- ** articulation

articulation :: Except.MonadError Text m => Common.AttributeMap a
    -> Attrs.Attributes -> m a
articulation attributeMap attrs =
    maybe (Except.throwError msg) (pure . snd) $
        Common.lookupAttributes attrs attributeMap
    where
    msg = "attributes not found: " <> pretty attrs
        <> ", remember unsupported ones are filtered out"

articulationDefault :: a -> Common.AttributeMap a -> Attrs.Attributes -> a
articulationDefault deflt attributeMap  =
    maybe deflt snd . (`Common.lookupAttributes` attributeMap)

-- ** dynamic

-- | This is Sample.envelope units, which are 'Control.dynamic' units: the
-- amplitude is the square, so 0 is silence and 1 is 0dB.
type Dyn = Signal.Y

-- | Relative dB change.  Apply it by multiplying by 'AUtil.dbToDyn'.
type Db = Double

-- | MIDI velocity, 0-127.
type Velocity = Int

dynToVelocity :: Dyn -> Velocity
dynToVelocity = round . Num.clamp 0 127 . Num.scale 0 127

-- | Standard dynamic ranges.
data Dynamic = PP | MP | MF | FF
    deriving (Eq, Ord, Show, Read, Bounded, Enum)
instance Pretty Dynamic where pretty = showt

-- | Get patch-specific dyn category, and note dynamic.  The Db range
-- is scaled linearly from things at the bottom of the dyn to the top.
dynamic :: (Bounded dyn, Enum dyn)
    => (dyn -> (Dyn, (Db, Db))) -- ^ (upperBound, (lowDb, highDb))
    -> Note.Note -> (dyn, Dyn)
dynamic dynVal note = (dyn, AUtil.dbToDyn (Num.scale low high delta))
    where
    -- delta=0 means dyn at bottom of range
    (dyn, delta) = findDynamic (fst . dynVal) noteDyn
    (low, high) = snd $ dynVal dyn
    noteDyn = Note.initial0 Control.dynamic note

-- | Get patch-specific dyn category, and note dynamic.  This is for normalized
-- samples, and assuming a MIDI-esque 1-127 velocity.  Since the samples are
-- normalized, the note dynamic is just the dyn.
dynamicMidi :: (Bounded dyn, Enum dyn) => (dyn -> (x, Int))
    -- ^ Velocity range at this dyn.  Unused lower bound is for compatibility.
    -> Note.Note -> (dyn, Signal.Y)
dynamicMidi dynToRange note =
    (fst $ findDynamic (velToDyn . snd . dynToRange) dyn, dyn)
    where dyn = Note.initial0 Control.dynamic note

-- | Convert to (Dynamic, DistanceFromPrevDynamic)
findDynamic :: (Bounded dyn, Enum dyn) => (dyn -> Signal.Y)
    -> Signal.Y -> (dyn, Signal.Y)
findDynamic dynToRange dyn = find 0 dyn rangeDynamics
    where
    find low val ((high, dyn) : rest)
        | null rest || val < high = (dyn, Num.normalize low high val)
        | otherwise = find high val rest
    find _ _ [] = error "empty rangeDynamics"
    rangeDynamics = Lists.keyOn dynToRange enumAll

type Variation = Int

showVariation :: Variation -> String
showVariation v = 'v' : show v

variation :: Variation -> Note.Note -> Variation
variation variations = pick . Note.initial0 Control.variation
    where pick var = round (var * fromIntegral (variations - 1))

-- | Pick from static variations assuming normalized 'Control.variation'.
noteVariation :: [a] -> Note.Note -> Maybe a
noteVariation [] = const Nothing
noteVariation as = pickVariation as . Note.initial0 Control.variation

-- | Pick from a list based on a normalized 0-1.  Nothing for empty list.
-- TODO It would be better to pass a NonEmpty, but these lists tend to come
-- from sample lists, which are generated, and a bit annoying to change to
-- (:|).
pickVariation :: [a] -> Double -> Maybe a
pickVariation as var =
    Lists.at as (round (Num.clamp 0 1 var * fromIntegral (length as - 1)))

pickVariationNE :: NonEmpty a -> Double -> a
pickVariationNE as var = NonEmpty.toList as
    !! round (Num.clamp 0 1 var * fromIntegral (length as - 1))

-- | Scale dynamic for non-normalized samples, recorded with few dynamic
-- levels.  Since each sample already has its own dynamic level, if I do no
-- scaling, then there will be noticeable bumps as the dynamic thresholds
-- are crossed.  So I scale the dynamics of each one by an adjustment to smooth
-- the bumps.  But the result will be more bumpy if each sample covers a
-- different width of dynamic range, so I also scale the adjustment by
-- that width.
--
-- TODO I think it doesn't actually work though, I need to adjust manually
-- per-sample.
dynamicAutoScale :: (Signal.Y, Signal.Y) -> Signal.Y -> Signal.Y
dynamicAutoScale (low, high) dyn =
    -- bias the position toward the middle of the dyn range, depending on
    -- the dynamic width allocated to the sample.
    Num.scale 0.5 pos (high - low)
    where
    -- dyn should be in the (low, high) range already.
    pos = Num.normalize low high dyn

dynToVel :: Signal.Y -> Int
dynToVel = Num.clamp 1 127 . round . (*127)

velToDyn :: Int -> Signal.Y
velToDyn = (/127) . fromIntegral

-- ** envelope

-- | Get the dynamic signal and impose a release on it.
dynEnvelope :: RealTime -> Note.Note -> Signal.Signal
dynEnvelope releaseTime note =
    dynEnvelopeSig releaseTime (Note.start note) (Note.end note)
        (Map.findWithDefault mempty Control.dynamic (Note.controls note))

dynEnvelopeSig :: RealTime -> RealTime -> RealTime -> Signal.Signal
    -> Signal.Signal
dynEnvelopeSig releaseTime start end dyn =
    env <> Signal.fromPairs
        ((end, Signal.at env end) : release end releaseTime (Signal.at env end))
    where
    env = Signal.dropBefore start $ Signal.clipAfter end dyn

-- | Simple sustain-release envelope.
sustainRelease :: Dyn -> RealTime -> Note.Note -> Signal.Signal
sustainRelease dyn releaseTime note = Signal.fromPairs $
    (Note.start note, dyn) : (Note.end note, dyn)
    : release (Note.end note) releaseTime dyn

-- | Simple release envelope.
triggerRelease :: Dyn -> RealTime -> Note.Note -> Signal.Signal
triggerRelease dyn releaseTime note = Signal.fromPairs $
    (Note.start note, dyn) : release (Note.start note) releaseTime dyn

-- | Fall from the given dyn to silence at a constant rate in dB, the way
-- a damped note does.  Since amplitude is dyn squared, a straight line to 0
-- would keep most of the level until near the end, so this approximates the
-- curve with several segments.  It falls to -96dB, and then to 0.
release :: RealTime -> RealTime -> Dyn -> [(RealTime, Dyn)]
release start dur dyn =
    [ (start + dur * RealTime.seconds frac, dyn * AUtil.dbToDyn (fall * frac))
    | i <- [1 .. segments - 1]
    , let frac = fromIntegral i / fromIntegral segments
    ] ++ [(start + dur, 0)]
    where
    fall = min 0 (-96 - 40 * logBase 10 dyn)
    segments = 8 :: Int

-- * thru

thru :: FilePath -> (Note.Note -> Patch.ConvertM Sample.Sample)
    -> ImInst.Code
thru sampleDir convert = ImInst.thru $ thruFunction sampleDir convert

thruFunction :: FilePath -> (Note.Note -> Patch.ConvertM Sample.Sample)
    -> Thru.ImThru
thruFunction sampleDir convert = fmap Thru.Plays . mapM note
    where
    note (Thru.Note pitch velocity attrs offset) = do
        (sample, _logs) <- Patch.runConvert $ convert $ (Note.note "" "" 0 1)
            { Note.attributes = attrs
            , Note.controls = Map.fromList
                [ (Control.pitch, Signal.constant (Pitch.nnToDouble pitch))
                , (Control.dynamic, Signal.constant velocity)
                , (Control.sampleStartOffset,
                    Signal.constant (fromIntegral offset))
                ]
            }
        pure $ Sample.toThru sampleDir sample

-- * generated source

-- | Dumb little recursive map pretty printer.
prettyMap :: (k -> Text) -> (a -> [Text]) -> Map k a -> [Text]
prettyMap key val m =
    ("Map.fromAscList" :) $
        map (indent<>) $ concat $ list $ map fmt1 (Map.toAscList m)
    where
    indent = "    "
    fmt1 (k, v) = case val v of
        [x] -> [prefix <> x <> ")"]
        x : xs -> prefix <> x : xs ++ [")"]
        [] -> []
        where prefix = "(" <> key k <> ", "
    list :: [[Text]] -> [[Text]]
    list = (++ [["]"]])
        . Lists.mapHeadTail (Lists.mapHead ("[ "<>)) (Lists.mapHead (", "<>))

-- * util

requireMap :: (Ord k, Show k) => Text -> Map k a -> k -> Patch.ConvertM a
requireMap name m k =
    tryJust ("no " <> name <> ": " <> showt k) $ Map.lookup k m

enumAll :: (Enum a, Bounded a) => [a]
enumAll = [minBound .. maxBound]

findBelow :: Ord k => (a -> k) -> k -> [a] -> a
findBelow _ _ [] = error "empty list"
findBelow key val (x:xs) = go x xs
    where
    go x0 (x:xs)
        | val < key x = x0
        | otherwise = go x xs
    go x0 [] = x0

showLower :: Show a => a -> String
showLower = map Char.toLower . show

showtLower :: Show a => a -> Text
showtLower = txt . showLower

assertLength :: (Stack.HasCallStack, Foldable t) => Int -> t a -> t a
assertLength len xs
    | length xs == len = xs
    | otherwise = error $ "expected length " <> show len <> ", but was "
        <> show (length xs)
