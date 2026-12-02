# thru

The thru subsystem is responsible for producing preview sounds on demand
for notes.  It's like a mini-derivation of a single note expression.
That then produces Score.Events which go through a mini-perform
conversion.

For MIDI, it can reuse Perform.Midi, but for historical and performance reasons
for pitched instruments, it reimplements tuning and channel allocation itself.
However, for e.g. percussion which depends on attributes, it does a mini-derive
and perform in 'Cmd.Instrument.CUtil.exprThru' which is attached directly to
the Cmd that inserts the stroke.

For im, while MIDI is fundamentally realtime, im is offline.  So the im
strategy is to ask `play_cache` to play a sample that should be close enough
to the note.

For `sampler-im`, each patch exports the logic it uses to choose samples, and
simply reinvokes that.

For `faust-im`, the `render-preview` command makes samples for representative
pitches.  The thru then picks the closest pitch and sends that to play_cache.
`render-preview` can be run on startup by `bin/run-seq`, but it's slow so
I have it turned off.  TODO it should be done on-demand.  TODO it should also
preview on a few other dimensions, like velocity and attrs if relevant.

## pitched vs unpitched

Pitched instruments are most interesting along the pitch dimension, while
unpitched ones (percussion) often have no pitch but vary along attributes.
Because pitch is universal and is configured separately by the scale, it goes
through kbd entry and turns into 'Cmd.InputNote.Input's.  They are then emitted
as (typically) "" default notes with a separate pitch track.

Drums are ad-hoc and each instrument overrides kbd entry with its own mapping,
which directly emits the call expression for it, and no pitch track.

# mechanics

See 'Cmd.MidiThru' for details.

## instrument code

Only im instruments have thru in their code: 'Cmd.Cmd.instImThru', which is
a 'Synth.Shared.Thru.ImThru', set by 'ImInst.thru'.  It gets 'Thru.Note's and
picks preview samples for them:

- For sampler, 'Synth.Sampler.Patch.Lib.Util.thruFunction' runs the patch's
sample convert.

- For faust, 'Synth.Faust.PatchDb.thruFunction' picks the closest preview sample
and resamples it to the pitch.

MIDI and OSC have no thru in their code, since 'Cmd.MidiThru' handles them
directly.  Dummies have none either, they use 'Derive.EnvKey.thruTransformer'.

## pitched

In NoteEntry.cmdsWithInput, msgToInputs gets kbd or midi msg and re-emits as
'Cmd.InputNote.Input'.

InputNote then goes to 'Cmd.MidiThru.cmdThru', and 'Cmd.MidiThru.forInstrument'
dispatches on the instrument:

- im with 'Cmd.Cmd.instImThru': 'Cmd.MidiThru.imThru' derives a "" note at the
insertion point with the input's pitch and velocity, so the instrument's tuning
applies, and passes the events to 'Cmd.MidiThru.imEventsThru'.  NoteOff becomes
'Synth.Shared.Thru.Stop'.  im doesn't support multiple notes, so NoteId is
dropped.

- dummy: 'Cmd.MidiThru.dummyThru', below.

- MIDI and OSC: convert the input to a NoteNumber with the scale, and send it
to 'Cmd.MidiThru.backendThru'.  MIDI effectively reimplements derive and
perform to get to Midi.Messages, with channel allocation in
'Cmd.Cmd.WriteDeviceState'.  This is perhaps not necessary, but there are some
nice optimizations, e.g.  the 12TET scale can simply pass the pitch through.
It also means NoteOff, PitchChange, and Control can go to the right channel by
NoteId.

### dummies

A dummy instrument has no backend, so it uses the
'Derive.EnvKey.thruTransformer' environ val, which is a transformer that
realizes the dummy's note to instruments that do have a backend.  E.g. pasang
instruments set it to `unison`.  Since it's environ, a score can override it
per instrument or per track.  If it's not set, a dummy has no thru.

- NoteOn derives a "" note with the transformer.  Each realized note gets its
own NoteId via 'InputNote.offsetNoteId', and goes to 'Cmd.MidiThru.backendThru'
like a MIDI or OSC input, or to the im instrument's 'Cmd.Cmd.instImThru'.

- The realized notes are remembered in 'Cmd.Cmd.wdevThruNotes', since NoteOff
and Control can't be derived.  TODO This hackery is only needed for MIDI since
im has a single global note off, but if `play_cache` supports chords for thru
some day, maybe im will need it too.

## unpitched

Instead of NoteEntry, a key binding winds up in
'Cmd.Instrument.CUtil.insertExpr', which inserts the note and calls
'Cmd.Instrument.CUtil.exprThru'.  That derives the expr at the insertion point,
and passes the events to 'Cmd.MidiThru.imEventsThru' and
'Cmd.MidiThru.midiEventsThru', which dispatch on each event's instrument:

- im with 'Cmd.Cmd.instImThru': events are converted to
'Synth.Shared.Thru.Note' and passed to it.

- MIDI: all MIDI events are performed together with 'Perf.perform'.  On key
down it emits the NoteOns, and on key up it derives and performs again, and
emits the NoteOffs.

- Others, e.g. unrealized dummies, are skipped.

Since dispatch is by the event's instrument, a call can dispatch to other
instruments, e.g. kendang pasang to wadon and lanang, and each uses its own
thru.

## play_cache

- im thru is collected in Cmd.M as a Cmd.ImThru, and emitted via Thru.send.

- This sends on a local socket on `THRU_PORT`.

- In `play_cache`, `Thru::Thru` constructor listens on the port, and starts
a thread to loop on it.

- Each 'Synth.Shared.Thru.Plays' message stops the previous notes, so notes
that should sound together must be in one message.  TODO I could relax this,
see `Thru.cc` `max_voices`.

# historical notes

```
possible designs:
  parallel MIDI:
    . Assign a parallel MIDI instrument for thru.
    . All I get is the right pitch and possibly similar instrument sound.
    . Probably in practice I'd just have a single MIDI instrument with
      a neutral sound.
  hybrid im and MIDI:
    . A compromise would be a general mechanism to render samples, and
      then feed that into a realtime sampler.  Of course commercial
      samplers can do that but would insert a lot of manual work into
      the process.  So maybe I can write a minimal MIDI VST sampler.
    . All it needs to do is play a sample with a given pitch (pitch bend
      and pitch) and velocity.
    . For this, I need to prepare each instrument by rendering a set of
      example samples.
    . I don't want to have to encode notes as MIDI, so just have
      play_cache open a socket, which takes a filename and pitch and
      immediately plays whatever it gets.  All I have to do is teach
      play_cache to resample and maybe scale volume.
    . Maybe I just run the convert function, and then take only the
      Sample.filename, and send it to play_cache.
  pure im:
    . I have to give a single Note to the im synthesizer, which then has
      to stream to the VST, which has a socket to immediately play
      samples.
    . I might have to run im synthesizers persistently to avoid startup
      overhead.
    . Presumably I also have to ensure they use a sufficiently small
      block size to get that first block out quickly.  Since I'm not
      doing realtime control, I don't actually care about the rest of
      the blocks.
    . This is more complicated, but is accurate for the instrument:
      I get the right sounds so I can e.g. see how sampler-im picks
      samples in realtime-ish.  However, if I go this far, it might not
      be that much more work to go for the full realtime interface.
  realtime interface:
    . This is basically try to turn im into a realtime interface.
    . The difference with the previous is that I'd also support realtime
      control signals.
    . The reason to want this is that I could explore instruments
      interactively.
    . I would probably have to take MIDI or OSC, run the im synth
      persistently, and either stream to the VST or directly to audio
      out.
    . I'd have to plan out a general purpose interface.  Synthesizers
      that use knowledge of the future would have to be adapted to not
      having that.
```
