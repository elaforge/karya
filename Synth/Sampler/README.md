# defining patches

At the bottom each patch is a set of samples.

The conversion is driven by the 'Synth.Sampler.Patch.Patch' record, and the
important part of it is the convert function, which actually selects concrete
'Synth.Sampler.Sample.Sample' to play.

There is also an 'allFilenames' field, which is used by tests to verify that
all the samples that 'convert' may emit actually exist.

And there is 'karyaPatch', which is the score level definition.

Each patch is different, but there are util functions and conventions.

## convert

The format of `convert` is ad-hoc, because every sample set has a different
naming scheme, and every instrument has a different set of parameters, be they
pitches, dynamics, articulations, and variations.

There are drum-like patches, which tend to have many different exclusive
articulations (strokes) and minimal pitches, and then pitched instrument
patches, which tend to have few articulations.

The first thing `convert` does is extract the relevant parameters from the
Note.  There are utility functions for this.  Assuming a local `Articulation`
type, and a `AttributeMap` to map it to score attributes, something like
`Util.articulationDefault` and `Note.attributes`.

Then it has to find a sample.  The easier direction is to generate a filename
and assume it exists, which is what I try to do when I made the samples myself,
but most sample sets are not consistent enough for this.

So the other direction is to parse the filenames, categorize by parameter,
and make a Map or function.  Since this is slow and wasteful to do on every
single note, I do some simple generated code hacks, basically functions that
will take a Map and emit Haskell code which I then paste at the bottom of the
file.  This is also important for verification via `allFilenames`.

Variations are equivalent samples randomly varied.  Since the sampler (and
score) must deterministic to cache, we can put real randomness in the sampler.
Instead what we do is advertise that we supporte the `variation` control
in 'Perform.Im.Patch.patchControls'.  Then the instrument has to actually emit
it, which means its null note call should be wrapped in 'Call.withVariation'.
This then becomes an index into the list of sample variations.

Symbolic pitch is an alternative to an arbitrary pitch signal in controls.
This is for instruments that may have their own interpretation of a symbolic
pitch name, and would just directly select the sample.  Otherwise you'd have
to emit the exact NoteNumber that the sample is tuned to.

Since samples are quantized by pitch and dynamic (aka velocity), we have
to interpolate.  Pitch is easy, but we need to know the exact NoteNumber of
each sample (trivial for 12TET), and then pitch the closest one, and apply
the ratio of the difference, since the resampler works by relative ratios
rather than absolute pitch.

Dynamic is more difficult because it's perceptual.  If the sample creator has
created velocity ranges, they've already made a decision about it, but how much
to interpolate to make a smooth curve is subjective.  It comes down to a
scaling factor, which is how much the dynamic should descend based on the
difference between the sample's inherent dynamic and the desired dynamic.

# dynamics

The dyn control is meant to use "dyn units", as documented in
'Synth.Shared.Control.dynamic'.

The end goal is to get a smooth and musically useful curve over dyn 0 to 1,
which is indeterminate firstly because samples already have a recorded loudness
level with them, which we don't know automatically, and secondly because
dynamic range is actually instrument dependent.

So each patch has to decide how a note's dyn relates to the recorded level of
its samples.  The decision depends on whether the samples are normalized, and I
have used several strategies over the years:

- Treat the samples as normalized, and use dyn as is.  So dyn 1 is the sample's
own level, and dyn only chooses the sample layer for timbre.  This is
'Drum.convert' (Kajar, KendangBali, LittleGong, Mridangam, CengCeng, the
ScGamelan gongs), 'Util.dynamicMidi' (Rambat, Reyong, Wayang), Sample, and
Break.  Drums may also scale by a per-articulation 'Drum.dynAdjust', and Rambat
has tweaks per pitch and dynamic.  If the samples are not actually normalized,
then the recorded level difference between layers is counted twice, once by the
recording and once by dyn.

- Relative to the top of the sample's layer: the envelope is dyn divided by the
dyn at the top of the layer.  So within a layer the level follows dyn, and at
the top of each layer the sample plays at its recorded level.  This is for
sample libraries with velocity layers recorded at their natural levels, and is
ScGamelan's pitched instruments and Zheng.  There's a jump at each layer
boundary, of however much the recorded difference differs from what dyn says.

- Measured peaks: the Java patches.  Each layer's average peak in dBFS is
measured, and the envelope brings it to the instrument's level at dyn 1, by
default -6dBFS.  So the level follows dyn across layers, as far as peak level
means loudness.  Ear corrections go in the per-sample `dynamicTweaks`, and in
the measured numbers themselves.  The kenong measures each sample's peak, and
picks samples by how close their peak is to the note's dyn, with
'Drum.pickDynWeighted'.

So the same dyn may be quite different loudness on different patches.  The
first strategy depends on normalization making samples the same loudness,
which it only does approximately: peak level is misled by a sharp attack,
and softly struck samples have less high frequency.  At one point I tried
normalizing samples to be all "maximum" volume, and it led to even more
jagged loudness curves.  'Util.dynamicAutoScale' was an attempt to smooth
layers automatically, and its TODO says it doesn't work.

Probably the best thing to do is start with some objective loudness measure,
like say LUFS over the first few hundred ms, then calibrate by ear.  I'd
like all sampler patches to do it the same way.

# calibrate

Since I have found no way to reliably calibrate perceptual loudness, I do it
manually.  `sampler-im calibrate-by` creates an audio file with a smooth
dynamic sequence, parameterized by optional things like variations, attrs,
pitches (which should probably be the underlying sample sets pitches).  I
import it into a DAW and listen to see if it sounds smooth, and if not, adjust
the scaling factor.

Of course the samples will also be inconsistent, and each pitch and
articulation will be inconsistent.  In the end the only way is to just use them,
and when you discover some sample pops out alarmingly, apply a specific fix.
In those cases, I sometimes have a map of exceptions that can tweak individual
samples or pitches.

# drums

Because drum strokes rely heavily on dynamic levels, my technique for sampling
is to try to record a smoothly increasing set of samples.  Then they are all
normalized, which in theory should create all the same perceptual loudness
but of course doesn't really.  Then I can choose one based on dynamic, and
scale it by dyn as well, which is the first strategy under dynamics.

Since this removes variations in favor of many dynamic splits, I recover
variation with 'Drum.variableDynamic', which will borrow samples from a
range of neighbor dynamics.

Note this all depends on normalization creating perceptually same loudness
samples, which is not really true, so it's not ideal.  But it's a lot less
work than hand-tuning each individual sample.
