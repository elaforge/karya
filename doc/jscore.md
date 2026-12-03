# jscore

jscore (javanese text score) is a text notation for Javanese garap parts,
currently gender barung, gender panerus, and siter.  It's like
[tscore](tscore.md), but specialized for cipher notation: pitches are digits,
durations are inferred from how many notes are in a bar, and each block is
tied to a gatra of balungan.

Unlike tscore, it's not a section in a ky file, but a separate `.jscore` file.
Examples are in `Example/jscore/`.  The implementation is in
`Derive/JScore/`.

## Usage

There are three ways to use a jscore, all of which first go through
"Derive.JScore.Check" to infer octaves and durations:

- Integrate into tracklang: `LJScore.integrateFile "Example/jscore/x.jscore"`
from the REPL.  This creates a block per gatra pattern, plus a toplevel block
that sequences them along with a balungan track.  Implemented in
"Derive.JScore.JScore".  `build/opt/jscore --dump x.jscore` does the same
integration into an empty score and prints the resulting blocks.

- Format: reprint a score in normalized form, with abbreviated names expanded
and inferred names (like the chord and seleh for gender barung) added, and
optionally transposed to another laras with 'Check.convertLaras':
`build/opt/jscore --format '--transform=pelog-lima->pelog-barang' x.jscore`.
The quotes are needed, otherwise the shell takes `>` as a redirect.
`--check` runs the same checks, but only prints errors.

- Database: load all of `Example/jscore` as a set of patterns tagged by
source, piece, laras, irama, instrument, names, and seleh, and search it,
e.g. `Db.search T.PelogLima "instrument=gender-panerus irama=dadi seleh=1"`.
Entries are converted to the requested laras where possible, and there's
support for diffing similar entries (`Db.findClosest`).  Also only from ghci.

## toplevel

Toplevel declarations are `%meta = value` lines or blocks.  A meta applies to
all the blocks after it, until it's set again.

- `%laras = slendro-manyura` - Actually laras plus pathet: `slendro-nem`,
`slendro-sanga`, `slendro-manyura`, `pelog-nem`, `pelog-lima`,
`pelog-barang`.
- `%irama = dadi` - `lancar`, `tanggung`, `dadi`, `wiled`, `rangkep`.  This
determines how many bars make up a gatra: 2 for lancar and tanggung, 4 for
dadi and wiled, 8 for rangkep.
- `%instrument = gender-barung` - `gender-barung`, `gender-panerus`, `siter`.
This determines the base octave and range.
- `%piece`, `%section`, `%source` - Free text, used as tags for the db.

`laras`, `irama`, and `instrument` are required, a block before all three are
set is skipped with a warning.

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
`)` for gong or `^` for kenong.
- Names: the name of the pattern (cengkok), e.g. `dualolo` or `gantung-3`.
Standard names are in 'Check.standardNames', and can be abbreviated, e.g.
`dll` for `dualolo`.  Unknown names get a warning.  If there's no name, it's
called `seleh` plus the final balungan note.  Names have to be on the same
line as the gatra.
- Tracks: each starts with `>`.  For two-handed instruments, the first is the
right hand and the second the left.  If there are no tracks, the block refers
to a previous block with the same name.  When integrating, blocks with the
same name and different notes are disambiguated, and a name with no
definition is an error, except for the special names `mbalung` and `missing`.

## notes

- Pitches are digits `1` to `7`.  The octave is inferred to be closest to the
previous note, and `'` or `,` before the pitch move it up or down an octave.
The octave is relative to the instrument's base octave.
- `/` after a pitch means a damped note.
- `.` is a rest that sustains the previous note, `_` is a rest that doesn't.
- `|` is a barline.

There are no explicit durations.  Each bar is divided equally among its notes
and rests, so the number of notes in a bar must be a power of 2.  If it's not,
rests are inferred: each space-separated group of notes with an odd length
gets an extra sustaining rest, so `.6.56 1` is `.6.56.1.`.  This is why spaces
are significant within a track.

Rhythm is currently start-biased: a note sounds at the start of its slot and
sustains through following `.`s.  There is also an end-biased mode, where
notes land at the end of their slot, but it's not used yet.

## checks

Format and db check:

- Within the instrument's range.
- Pitches exist in the laras, e.g. no 1 in pelog barang, and no 4 on gender.
- For two-handed instruments, the hands have the same number of bars, the left
hand is always below the right, and hands with different resolutions are
expanded to match.

Integrate doesn't do those, but checks that the same position in each
instrument's part has the same gatra, and that named blocks are defined.

# Status

Partial.  All three uses are implemented and each module has tests, which
pass, but none of them is complete:

- The format is still in flux, e.g. whether to notate by balungan with
instrument parts attached, rather than by named pattern.
- Not integrated into ky files as a `jscore:` section like tscore.  Db only
works from ghci, and has the `Example/jscore` path hardcoded.
- `--check` and integrate disagree: integrate accepts `missing` as a name,
but check warns about it.  Integrate also fails on any check warning, e.g.
`pangkur.jscore` fails because its buko comes before `%irama`.
- `--transform` doesn't transform the gatra or the inferred names, only the
notes.
- Some existing examples don't pass the checks, e.g. out of range notes for
gender panerus.
- Rhythm: start vs. end bias is unresolved, and integrate hardcodes start
bias, which doesn't match how wiled and rangkep are written.
- Integrate: the toplevel block doesn't set up instrument allocation or scale,
the balungan track gets no instrument, `mbalung` blocks have no notes, irama
isn't checked for consistency, kenong positions are hardcoded to 2 gatra,
buko isn't handled specially, and damping isn't inferred.
- Laras conversion only has a few hardcoded rules.
- Only gender barung infers names from the final chord.  It's not clear that
the named pattern structure applies well to other instruments.

More detailed notes are in `TODO`, under `tscore: java: jscore:`.
