# tscore

## Special usage

The `%order` block directive changes note text to default to being calls rather
than pitches, and changes default duration to 0.  This means simply listing
blocks creates a "order list" for those blocks:

```
score = %order "block title" [ b1 b2 ]
```

## toplevel

Toplevel declarations are %directives or blocks.
Supported directives are in 'Derive.TScore.Check.parseDirective'.

```
%meter = adi -- meter affects barline assertions
%ky = '' -- multi-line string is indented, ends with dedented ''
    -- normal .ky file contents
    instruments:
    >inst1 sampler/inst [ms] im
''
```

## blocks

Blocks have optional %directives and optional title and then '[]' enclosing the
tracks, which are separated by `>inst`:

```
block1 = %scale=sargam "block1 title" [
    >inst1 4s4 r g m~ | m d n s |
    >inst2 3s1        | r       |
]
```

A `|` is a barline assertion, it just makes an error if it's not before
a downbeat or sam.

To put more stuff in the track title, use quotes, but they must go *after*
the `>`: `>"inst1 | +pizz"`.

Tracks should have unique names so move detection works, if they are otherwise
identical you can disambiguate with arbitrary symbols, e.g. `>!inst`.  This
is because tscore is merged into tracks, which can then be edited, but without
a stable ID we wind up deleting and recreating, rather than merging changes.
It's manual but seems to work.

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

- Duration is `n:m`. With `%dur=mul`, it's 1/m, so 4 is a quarter note.  With `%
dur=add` it's simply the number of beats.  If there's a second number after `:`,
it's the numerator for `mul` or measures / aksharas for `add`.  `0` means the
"natural duration", which only makes sense if it's a call to another block.  So
e.g. `b2/0` calls `b2` for however long it is.

- A `.` adds 1/2 duration, and `~` ties with the following note, which must be
the same pitch.

- A `call` goes on the note track and has to be disambiguated with a `/`.

All of them are optional, and will carry forward the previous value.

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
