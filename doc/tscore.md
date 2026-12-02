# tscore

tscore (unimaginatively named: text score) is a text-only score language
similar to lilypond that's mostly less powerful than tracklang, but more
compact.

tscore is a section in normal ky files.  It can either be part of a score, in
which case it will be integrated into the tracklang score, or it can be
played standalone by `build/opt/tscore`, with no GUI at all.

## Special usage

The `%order` block directive changes note text to default to being calls rather
than pitches, and changes default duration to 0.  This means simply listing
blocks creates a "order list" for those blocks:

`score = %order "block title" [ b1 b2 ]`

This is useful for "order lists", which are otherwise awkward to do in
tracklang, because of the need to get all the block calls at the right
duration.

# toplevel

Toplevel declarations are %directives or blocks.

## directives

Directives start with `%` and can exist at the toplevel, at the block level,
or at the track level.  They generally require a value, e.g.  `%meter = adi`.

Directives generally affect how notes are parsed or checked within their
relevant scope.  Supported directives:

- `%dur = mul | add` - multiplicative or additive durations.
    - With `mul`, it's 1/m, so 4 is a quarter note.
    - With `add` it's simply the number of beats or matras.
    - For extra long durations, you can write `m:n`, then `m` is the numerator
    for `mul` or measures / aksharas for `add`.

- `%f = 1` - configure which track `^` copies from, if at the track level.
At the block level, `%f = block_id` to copy from the corresponding track in
that block.

- `%meter = 44` - Configure barline checks.  `34` is 3/4, `44` is 4/4 etc.
`adi` is 8 beat adi talam, `adi5` would be adi talam kanda nadai.

- `%negative` - Use negative durations, not really implemented.  It should also
invert barlines to go after downbeats, but probably doesn't.

- `%scale = sargam` - Set how pitches are parsed.  `sargam` is relative sa ri
ga etc. as srgmpdn.  `twelve` is `[a-g][#b]`, `bali` is `ioeua`.  This only
configures how they are parsed and recognized in tscore, they are ultimately
passed through to tracklang where they should be recognized by whatever `scale`
you set.

- `%order` - As above.

- Maybe more.  Supported directives in 'Derive.TScore.Check.parseDirective'.

## blocks

Blocks have optional %directives and optional title and then `[]` enclosing the
tracks, which are separated by `>inst`:

```
note transformer:
GLOBAL = scale = twelve-r -- needed to interpret %scale=sargam
    | key = d-min

tscore:
%meter = 44 -- bar checks for 4/4

block1 = %scale=sargam "-- block title" [
    >inst1 4s4 r g m~ | m g r s |
    >inst2 3s1        | r       |
]
```

A `|` is a barline assertion, it emits an error if it's not before a downbeat
or sam.  They're optional, it's simply an assertion.

`||` is a higher rank barline, which only applies to talas, where it would be
angas.

`;` is like an ad-hoc barline, to ensure certain notes line up.  If you put a `;
` in one track, an error will be emitted unless another `;` exists a the same
point in all tracks.

To put more stuff in the track title, use quotes, but they must go *after*
the `>`: `>"inst1 | +pizz"`.  It looks weird, but it means the parser just
has to look for a `>`.

Tracks should have unique names so move detection works.  If they are otherwise
identical you can disambiguate with arbitrary symbols, e.g. `>!inst`.  This is
because tscore is integrated into tracklang tracks, which can then be edited,
but without a stable ID we wind up deleting and recreating, rather than merging
changes, and thus lose whatever manual tweaks have been made.  It's manual but
seems to work.

Ultimately the problem is that text lines don't have identity, so I can't tell
between a move and a recreate.

## notes

Notes are like:

```
<call><oct><pitch><zero-dur><dur><dots><tie>
call/  4    s      *         4    .     ~
       ,    s                :1
```

Thus `4s4` is octave 4 sa of duration 4 (whose meaning depends `%dur`).

- Octave if not given is inferred from the previous note based on proximity, or
can be given relative bumps via `,` or `'`.

- Pitch is based on `%scale`.  A `_` is a rest.  A `^` is a copy from another
track, which is marked by the `%f=tracknum` directive.

- `*` makes the note zero-dur, eg for percussion.  The duration is still the
amount of time until the next note.

- Duration is `n:m`.  The meaning depends on the `%dur` in effect.  `0` means
the "natural duration", which only makes sense if it's a call to another block.
So e.g. `b2/0` calls `b2` for however long it is.

- A `.` adds 1/2 duration, and `~` ties with the following note, which must be
the same pitch.

- A `call` goes on the note track and has to be disambiguated with a `/`.

All of them are optional, and will carry forward the previous value, so e.g.
it's valid to have `s4~ ~ ~ ~`.  As a special case, a bare `.` is a literal
repeat of the previous note, so `s4 . .` is like `s4 s s`.

## special

Multiple `[]`s make wrapped tracks.  Each section has to have the same number
of tracks, which will all be unwrapped and appended:

```
wrapped = [
    >i1 s r >i2 g m
] [
    >i1 p d >i2 n s
]
```

`[]`s in the call position create an anonymous inline sub-block.  They can
be used to apply a transformer to a group, or as a chord or a tuplet:

```
sub-blocks = [
    -- Any place a call can appear can also have a sub-block:
    [ 4s1 r > 4g2 ]/1 |
    -- The sub-block can get a transformer.  Quotes needed for spaces:
    +pizz[s]/1 | "+pizz | harm"[g]/
]
```
