## Overview

**Karya** is a music sequencer with a graphical score editor and integrated
Haskell REPL. It specializes in non-12-tone tuning systems (Javanese,
Balinese, Carnatic Indian classical music) and provides fine-grained control
over musical parameters. The system uses a high-level score language with
support for ornaments, calls (parameterized transformations), and multiple
performance backends (MIDI, Lilypond, offline synthesis).

Main components:
- **seq**: Main sequencer GUI (FLTK-based)
- **repl**: Command-line REPL for scripting
- **logview**: Separate log viewer
- Various utilities (browser, make_db, dump, extract_doc, etc.)

## Build System

**This project does NOT use cabal directly.** It uses **Shake** via the
`bin/mk` wrapper script.  The `karya.cabal` file is generated from Shakefile.
Do not edit directly.

### Common Build Commands

```bash
bin/mkmk                    # Rebuild the shakefile (Shake/Shakefile.hs)
bin/mk binaries             # Build all optimized binaries
bin/mk build/opt/seq        # Build just the seq binary
bin/mk build/opt/repl       # Build just the repl binary
bin/mk build/test/RunTests  # Build all tests
bin/mk tests                # Run all tests
```

### Running the Application

```bash
bin/opt                     # Start seq and logview
bin/repl                    # Start REPL
```

## Testing

Custom Haskell test framework (see `Util/Test/`):

- Test modules end with `_test.hs`
- Test functions start with `test_`
- Shakefile collects all tests into `build/test/RunTests.hs`

### Running Tests

The fastest way is to run tests from ghci.  Load the module with `:load` and
run the `test_` function.

Tests with C dependencies may not run from ghci.  E.g. fltk doesn't load into
ghci.  `Ui.BlockCStub` is substituted in via the TESTING CPP macro, purely so
more tests can load and run.

You can also compile and run:

```bash
# Run tests for a specific module:
run build/test/RunTests-Cmd.Integrate # Build and run just Cmd.Integrate tests

# Run all tests
bin/mk tests
```
Test output format:
- Lines starting with `__` = failures
- Lines starting with `++` = successes

### Development Workflow

1. Edit code
2. Test with ghci, or `bin/run build/test/RunTests-Module.Name`

### Coding style

- When naming variables and writing comments, do not introduce new jargon.  Use
plain words with their common meaning, and use specialized or local terminology
only if there is precedent in existing code.  A specialized word used in a
single comment is not enough for precedent, it must be widespread.  This is
not an absolute rule, new jargon is ok if it names a significant new concept.

- In code review, omit superfluous detail.  If it's a clearly a bug from
local context, no need to explain how it manifests throughout the codebase, or
how tests don't cover it.

## Architecture

The codebase is organized into subsystems.

### Core Architecture Flow

```
User Input (FLTK UI/REPL)
  → Cmd/Responder (event loop, undo/redo, state management)
    → Derive subsystem (score language interpretation, call evaluation, caching)
      → Perform subsystem (MIDI/Lilypond/synthesis backends)
        → Output (CoreMIDI/JACK/OSC)
```

### Key Directory Structure

- **Ui/**: UI abstraction layer (Block, Track, Event, Ruler); FFI to C++ FLTK;
diffing/syncing
- **Cmd/**: Command system (Responder event loop, keymaps, save/load/undo,
REPL environment)
- **Derive/**: Score derivation (tracklang parsing, call evaluation, scale
definitions, caching)
  - **Derive/C/**: Call implementations (ornaments, postprocessing)
  - **Derive/Scale/**: Scale definitions for various musical traditions
- **Perform/**: Performance backends (MIDI, Lilypond, SuperCollider, audio
synthesis)
- **Midi/**: Low-level MIDI drivers (CoreMIDI, JACK) and message types
- **Instrument/**: Instrument database, patch definitions, controller mapping
- **Synth/**: Offline synthesizer (sampler, Faust-based synthesis)
- **Solkattu/**: Indian percussion score library (Mridangam, Tabla, Kendang)
- **fltk/**: C++ FLTK GUI implementation
- **Util/**: General utilities (testing, data structures, parsing, file I/O)
- **App/**: Application entry point, configuration, REPL protocol
- **Local/**: User/local configuration (not in git, see Local/README.md)
- **User/**: Per-user configuration modules (tracked in git)

The fltk headers are in /usr/local/src/fltk-1.4.4/FL, source is in
/usr/local/src/fltk-1.4.4/src.  It may be needed for questions about C++ in the
`fltk` directory.

### Design Patterns

- **Immutable state**: UI state is immutable; diffs computed for efficient
updates
- **Monad-based DSL**: The Derive monad provides the core DSL for score
processing
- **FFI to C++**: FLTK UI via Haskell FFI with C wrapper layer
- **Incremental derivation**: Caching system avoids recomputing unchanged
portions
- **Dynamic scoping**: Environmental variables (scales, instruments, tempos)
- **Qualified imports**: Minimal namespace pollution throughout codebase
