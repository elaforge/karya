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
created velocity ranges, they've already made a decision about it, but
how much to interpolate to make a smooth curve is subjective.  It comes down
to a scaling factor, which is how much the dynamic should descend based on
the difference between the sample's inherent dynamic and the desired dynamic.

At one point I tried to automate this by normalizing the samples to be all
"maximum" volume, but it turns out perceptual loudness is not this simple
and it led to even more jagged loudness curves.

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
scale it as well

Since this removes variations in favor of many dynamic splits, I recover
variation with 'Drum.variableDynamic', which will borrow samples from a
range of neighbor dynamics.

Note this all depends on normalization creating perceptually same loudness
samples, which is not really true, so it's not ideal.  But it's a lot less
work than hand-tuning each individual sample.
