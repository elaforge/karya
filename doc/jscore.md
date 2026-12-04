# jscore

jscore is a text notation for Javanese garap parts, currently gender barung,
gender panerus, and siter.  It's like [tscore](tscore.md), but specialized for
cipher notation: pitches are digits, durations are inferred from how many notes
are in a bar, and each block is tied to a gatra of balungan.

## Usage

There are three ways to use a jscore, all of which first go through
"Derive.JScore.Check" to infer octaves and durations:

- Integrate into tracklang: `LJScore.integrateFile "Example/jscore/x.jscore"`
from the REPL.  This creates a block per gatra pattern, plus a toplevel block
that sequences them along with a balungan track.

- Format: reprint a score in normalized form, with abbreviated names expanded
and inferred names (like the chord and seleh for gender barung) added, and
optionally transposed to another laras.

- Database: load all of `Example/jscore` as a set of patterns tagged by
source, piece, laras, irama, instrument, names, and seleh, and search it,
e.g. `Db.search T.PelogLima "instrument=gender-panerus irama=dadi seleh=1"`.
Entries are converted to the requested laras where possible, and there's
support for diffing similar entries (`Db.findClosest`).

## toplevel

Toplevel declarations are `%meta = value` lines or blocks.  A meta applies to
all the blocks after it, until it's set again.

- `%laras = slendro-manyura` - laras-pathet
- `%irama = dadi` - Expected density.
- `%instrument = gender-barung` - This determines the base octave and range.
- `%bentuk = ladrang` - Optional
- `%piece`, `%section`, `%source` - Free text, used as tags for the db.

`laras`, `irama`, and `instrument` are required.

## blocks

```
%laras = slendro-manyura
%irama = tanggung
%instrument = gender-barung

3231 dualolo [
    > 5653 | .6.56 1
    > .12_ | 6 2 321
]

5321 dualolo
```

A block is a gatra of balungan, optional names, and optional tracks in `[]`:

- Gatra: four balungan notes, where `.` is a rest.  A note can be followed by
`)` for gong or `^` for kenong.  A half gatra is written with `.` for the 1st
and 3rd notes, e.g. `.3.2`, and is half as long when integrated.

- Names: the name of the pattern (cengkok), e.g. `dualolo` or `gantung-3`, and
can be abbreviated, e.g. `dll` for `dualolo`.  If there's no name, it's called
`seleh` plus the final balungan note.

- Tracks: each starts with `>`.  Two tracks means right hand, left hand.  If
there are no tracks, the block refers to a previous block with the same name.

## notes

- Pitches are digits `1` to `7`.  The octave is inferred to be closest to the
previous note, and `'` or `,` before the pitch move it up or down an octave.
The octave is relative to the instrument's base octave.
- `/` after a pitch means a damped note.
- `.` is a rest that sustains the previous note, `_` is a rest that doesn't.
- `|` is a barline.

There are no explicit durations.  Each bar is divided equally among its notes
and rests, so the number of notes in a bar must be a power of 2.  If it's not,
rests are inferred: a space stands for an off-beat rest, so each
space-separated group of notes with an odd length gets an extra sustaining
rest on its off-beat side, where the bar's edges count as spaces.  This is why
spaces are significant within a track.  Barlines must be in the same columns
in both hands.

Rhythm is end-biased: a beat falls at the end of its span, so a bar has
nothing at its start and its last beat lands on its end.  How a bar is written
depends on the instrument and irama:

- Gender barung up to dadi and gender panerus up to tanggung are written
start-biased: in a bar of 8 or more slots, the even slots are on the beat, so
inferred rests go after a group.  `1 235 56` is `1.235.56`, with beats on
1 2 5 5, and the final 6 falls past the end of the block.
- Gender barung from wiled and gender panerus from dadi are written
end-biased: the odd slots are on the beat, so inferred rests go before a
group.  ` .21612.` is `..21612.`, and `1 235 56` is `.1.23556`, with beats on
1 2 5 6.
