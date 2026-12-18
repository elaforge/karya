-- Copyright 2016 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Im-specific controls.  Generally they are per-instrument, but like
-- "Derive.Controls", it's useful to have a standard vocabulary.
module Synth.Shared.Control where
import qualified Data.Map as Map
import qualified Data.String as String

import qualified Util.Serialize as Serialize

import           Global


-- | Unlike 'Derive.ScoreT.Control', pitch is just another control.
newtype Control = Control Text
    deriving (Eq, Ord, Show, String.IsString, Serialize.Serialize)

instance Pretty Control where pretty (Control c) = c

-- | Bundle standard controls with documentation.
-- TODO declare name and doc together?
type Supported = Map Control Text

support :: Control -> Text -> Supported
support = Map.singleton

{- | This should come from 'Derive.Controls.dynamic'.

    The point is to act like a linear perceptual loudness, where 0 is silent
    and 1 is the patch's full level, and multiplying any dyn by 0.5 halves the
    loudness.

    This winds up being simply squaring the dyn and multiplying it directly
    with the audio signal.  Claude says:

        It's Stevens' power law: perceived loudness grows roughly as sound
        pressure to the power 0.6. With amplitude = dyn², loudness ∝ (dyn²)^0.6
        = dyn^1.2, which is close to linear in dyn. A truly linear mapping
        would be amplitude = dyn^1.67, but the square is the usual
        approximation and matches MIDI velocity curves. So "multiplying dyn by
        0.5 halves the loudness" is approximately true: 0.5 is -12 dB, and half
        as loud is usually put at about -10 dB.

    This is roughly how MIDI synthesizers interpret velocity, see Dannenberg,
    "The Interpretation of MIDI Velocity" (ICMC 2006), so dyn means about the
    same for both backends.

    - Scaling is multiplication.  A fade is dyn times a 1 to 0 signal, and a
    quieter part is dyn times a constant, and both mean the same thing at any
    starting level, since multiplying dyn adds dB.

    - The conversion is applied to each audio sample after the signal is
    interpolated, see 'Synth.Lib.AUtil.dynToLinear'.  For nonlinear
    transformations like this, we have to do them per-sample, since signals are
    in linear line segments they can accept only constant scaling or addition.

    Implications:

    - dyn and dB: 0.5 is -12dB, 0.25 is -24dB, 0.1 is -40dB, 0.01 is -80dB.  So
    the audible range is mostly above 0.1, and the bottom end is compressed.

    - A relative change in dB is multiplication by 'Synth.Lib.AUtil.dbToDyn',
    not addition.

    - Shapes that are straight in dB, such as a natural exponential decay, are
    curves in dyn, so they need several segments.  See
    'Synth.Sampler.Patch.Lib.Util.release'.

    - dyn only describes level relative to whatever dyn 1 is.  That depends on
    the instrument: for faust it's up to each dsp, for samples it depends on
    how the patch treats their recorded levels.  See Synth/Sampler/README.md.
-}
dynamic :: Control
dynamic = "dyn" -- TODO unify with Controls.dynamic

supportDyn :: Supported
supportDyn = support dynamic
    "Dynamic signal.  Amplitude is dyn squared, so 0 is silence and 1 is 0dB."

-- | This is similar to 'dynamic', but this always maps to physical volume,
-- for the case where an instrument distinguishes between dynamic level and
-- volume level.  The score-level equivalent is 'Derive.Controls.vol' which
-- corresponds to MIDI cc7 in the MIDI backend.
volume :: Control
volume = "vol"

-- | -1 means pan left, 1 means pan right.  Unlike other controls, the range is
-- -1 to 1 instead of 0 to 1.  This is so adding signals is the same as adding
-- pan, and a 0 signal has no effect.
pan :: Control
pan = "pan"

-- | Pitch in NoteNumbers.
pitch :: Control
pitch = "pitch"

supportPitch :: Supported
supportPitch = support pitch "Pitch signal."

-- | Used by some synths to mark note start and end times.  This should be used
-- internally, not exposed.
gate :: Control
gate = "gate"

variation :: Control
variation = "variation"

supportVariation :: Supported
supportVariation = support
    variation "Random integer, to choose between variant samples."

-- | Amount of mutedness, for instruments that support variable amount of mute.
mute :: Control
mute = "mute"

sampleStartOffset :: Control
sampleStartOffset = "sample-start-offset"

supportSampleStartOffset :: Supported
supportSampleStartOffset = support
    sampleStartOffset "Sample start offset, in frames."

-- | Inflict time stretch on the sample.
sampleTimeStretch :: Control
sampleTimeStretch = "sample-time-stretch"

supportSampleTimeStretch :: Supported
supportSampleTimeStretch = support
    sampleTimeStretch "Time stretch ratio."

samplePitchShift :: Control
samplePitchShift = "sample-pitch-shift"

supportSamplePitchShift :: Supported
supportSamplePitchShift = support
    samplePitchShift "Pitch shift, in NN. This does not change speed!"

pitchOffset :: Control
pitchOffset = "pitch-offset"

supportPitchOffset :: Supported
supportPitchOffset = support pitchOffset
    "Pitch shift, in NN. This might change speed."
