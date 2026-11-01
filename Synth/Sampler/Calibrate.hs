-- Copyright 2019 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Synth.Sampler.Calibrate (
    By(..)
    , sequence
    , renderSequence
    , renderStarts
) where
import           Prelude hiding (sequence)
import qualified Control.Monad.Trans.Resource as Resource
import qualified Data.Map as Map
import qualified System.Directory as Directory
import qualified System.FilePath as FilePath
import           System.FilePath ((</>))

import qualified Util.Audio.Audio as Audio
import qualified Util.Audio.File as Audio.File
import qualified Util.Audio.Resample as Resample
import qualified Util.Lists as Lists

import qualified Derive.Attrs as Attrs
import qualified Derive.ScoreT as ScoreT
import qualified Perform.Pitch as Pitch
import qualified Perform.RealTime as RealTime
import qualified Synth.Lib.AUtil as AUtil
import qualified Synth.Sampler.Patch.Lib.Util as Util
import qualified Synth.Sampler.RenderSample as RenderSample
import qualified Synth.Sampler.Sample as Sample
import qualified Synth.Shared.Config as Config
import qualified Synth.Shared.Control as Control
import qualified Synth.Shared.Note as Note
import qualified Synth.Shared.Signal as Signal

import           Synth.Types


-- * render

-- create notes with an even dyn spread

data By = Attr | Pitch | Dyn | Var
    deriving (Show, Eq, Ord, Enum, Bounded)

sequence :: ScoreT.Instrument -> By -> Note.PatchName -> RealTime
    -> [Attrs.Attributes] -> [Either Note.Element Pitch.NoteNumber]
    -> Int -> Int -> [Note.Note]
sequence inst by patch dur attrs pitches variations dynamics =
    zipWith setStart (Lists.range_ 0 dur) $ case by of
        -- Basic order is [attr, pitch, dyn, var] but the comparison axis
        -- goes to the end.  The order is in perceptual "size" but is somewhat
        -- arbitrary.
        Attr ->
            [ make pitch dyn var attr
            | pitch <- pitches
            , var <- vars
            , dyn <- dyns
            , attr <- attrs
            ]
        Dyn ->
            [ make pitch dyn var attr
            | attr <- attrs
            , pitch <- pitches
            , var <- vars
            , dyn <- dyns
            ]
        Pitch ->
            [ make pitch dyn var attr
            | attr <- attrs
            , dyn <- dyns
            , var <- vars
            , pitch <- pitches
            ]
        Var ->
            [ make pitch dyn var attr
            | attr <- attrs
            , pitch <- pitches
            , dyn <- dyns
            , var <- vars
            ]
    where
    vars = range variations
    dyns = if dynamics <= 1 then [1] else range dynamics
    setStart start note = note { Note.start = start }
    make elementPitch dyn var attr = (Note.note patch inst 0 dur)
        { Note.element = either id (const "") elementPitch
        , Note.attributes = attr
        , Note.duration = dur
        , Note.controls = Map.fromList $
            [ (Control.dynamic, Signal.constant dyn)
            , (Control.variation, Signal.constant var)
            ] ++ case elementPitch of
                Left _ -> []
                Right nn ->
                    [(Control.pitch, Signal.constant (Pitch.nnToDouble nn))]
        }

range :: Int -> [Double]
range elts
    | elts <= 1 = [0]
    | otherwise = Lists.range 0 1 (1 / (fromIntegral elts - 1))

renderSequence :: FilePath -> RealTime -> [(Sample.SamplePath, Util.Dyn)]
    -> IO ()
renderSequence outWav dur fnameDyns = renderDirect outWav Nothing samples
    where
    samples = zip (Lists.range_ 0 dur) (map makeSample fnameDyns)
    makeSample (fname, dyn) = (Sample.make fname)
        { Sample.envelope =
            Signal.fromPairs [(0, dyn), (dur - decay, dyn), (dur, 0)]
        }
    decay = 0.15

renderStarts :: FilePath -> FilePath -> [Sample.Sample] -> IO ()
renderStarts sampleDir outDir samples = do
    putStrLn $ "==> " <> filename
    exist <- mapM (Directory.doesFileExist . (sampleDir</>) . Sample.filename)
        samples
    if all id exist
        then renderDirect filename (Just 1) $
            map ((0,) . Sample.modifyFilename (sampleDir</>)) samples
        else putStrLn "*** missing"
    where
    filename = outDir </> replace '/' '-'
        (FilePath.dropExtension (Sample.filename (head samples))) ++ ".wav"
    replace a b = map (\c -> if c == a then b else c)

renderDirect :: FilePath -> Maybe Audio.Seconds -> [(RealTime, Sample.Sample)]
    -> IO ()
renderDirect filename dur samples = do
    audios <- mapM render samples
    putStrLn $ "renderDirect to " <> filename
    Resource.runResourceT $
        Audio.File.write AUtil.outputFormat filename $
        maybe id Audio.takeS dur $ Audio.mix audios
    where
    render (offset, sample) =
        (Audio.takeS (RealTime.toSeconds offset) Audio.silence <>) <$>
            RenderSample.render config 0 sample
    config = Resample.Config
        { _quality = Resample.SincFastest
        , _state = Nothing
        , _notifyState = const $ pure ()
        , _blockSize = Config.chunkSize
        , _now = 0
        , _name = filename
        }
