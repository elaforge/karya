-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}
-- | Shakefile for seq and associated binaries.
module Shake.Shakefile (main) where
import qualified Control.DeepSeq as DeepSeq
import           Control.Monad.Trans (liftIO)
import qualified Data.Binary as Binary
import qualified Data.Char as Char
import qualified Data.Either as Either
import qualified Data.Hashable as Hashable
import qualified Data.List as List
import qualified Data.Map as Map
import           Data.Map (Map)
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import           Data.Text (Text)
import qualified Data.Text as Text

import qualified Development.Shake as Shake
import           Development.Shake (need, (%>), (&?>), (?==), (?>))
import qualified System.Console.Concurrent as Concurrent
import qualified System.Console.Regions as Regions
import qualified System.Directory as Directory
import qualified System.Environment as Environment
import qualified System.Exit as Exit
import qualified System.FilePath as FilePath
import           System.FilePath ((</>))
import qualified System.IO as IO
import qualified System.IO.Error as IO.Error
import qualified System.Posix as Posix
import qualified System.Process as Process

import qualified Text.Read as Read

import qualified Util.Exceptions as Exceptions
import qualified Util.Lists as Lists
import qualified Util.PPrint as PPrint
import qualified Util.SourceControl as SourceControl

import           Local.ShakeConfig (localConfig)
import qualified Shake.C as C
import qualified Shake.CcDeps as CcDeps
import qualified Shake.Config as Config
import qualified Shake.HsDeps as HsDeps
import qualified Shake.Progress as Progress
import qualified Shake.Util as Util

import           Control.Monad


-- * config

-- ** packages

-- | Package, with or without version e.g. containers-0.5.5.1
type Package = String

-- NOTE:
-- Remember to run tools/freeze_deps.hs after changing any of these.

-- | This is used to create karya.cabal and supply -package arguments to ghc.
basicPackages :: [(Package, String)]
basicPackages = concat
    -- really basic deps
    [ [("base", ">=4.6"), ("containers", ">=0.5")]
    , w "directory filepath process bytestring time unix array"
    , w "ghc-prim primitive"
    --  basic
    , w "deepseq data-ordlist cereal random stm network"
    , [("text", ">=2")] -- force utf8 version
    , [("extra", ">=1.3")]
    , [("exceptions", "")] -- only ghc 9
    , w "unordered-containers"
    , [("transformers", ">=0.5.6.0"), ("mtl", ">=2.2.1")]
    , w "vector utf8-string"
    -- shakefile
    , [("shake", ">=0.16")]
    , w "binary hashable concurrent-output"
    -- Util
    , [("Diff", ">=0.4")] -- Util.Test
    , w "QuickCheck" -- Util.Test
    , [("pcre-light", ">=0.4"), ("pcre-heavy", ">=0.2")] -- Util.Regex
    , w "ansi-terminal colour" -- Util.StyledText
    , w "async" -- Util.Processes
    , w "dlist" -- Util.TimeVector
    , w "hedgehog" -- Util.Test
    , w "tasty-bench" -- Util.Test.Bench
    , w "pretty haskell-src" -- Util.PPrint
    , w "streaming"
    , w "wcwidth" -- Util.Format
    , w "zlib" -- Util.Files
    -- karya
    , w "attoparsec" -- Derive: tracklang parsing
    , w "fsnotify" -- REPL .ky file change detection
    , w "hlibgit2"
    , w "old-locale" -- ?
    , w "optics-core"
    , w "ghc ghc-paths haskeline terminfo" -- REPL
    -- Derive: score randomization
    , w "mersenne-random-pure64 random-shuffle"
    -- Has better errors that attoparsec.  TODO: try replacing attoparsec with
    -- this, see if it's fast enough.
    , w "megaparsec parser-combinators"
    , [("zmidi-core", ">=0.6")] -- for Cmd.Load.Midi
    , [("aeson", ">=1.1.0.0")] -- serialize and unserialize log msgs
    , w "med-module" -- for Cmd.Load.Med
    , w "base64-bytestring" -- for hashes in incremental rendering

    -- im, packages needed only for targets in Synth.
    , w "hsndfile hsndfile-vector"
    , w "cryptohash-md5" -- Synth.Shared.Note.hash
    , w "resourcet"
    , w "bindings-portaudio"
    , w "vivid-osc vivid-supercollider" -- Perform.Sc
    ]
    where w = map (\p -> (p, "")) . words

-- | These get emitted in the generated karya.cabal as optional sections.
optionalPackages :: Map String [(Package, String)]
optionalPackages = Map.fromList
    -- criterion has many deps, and only needed by criterion benchmarks
    [ ("criterion", [("criterion", "")])
    -- ekg also has many deps
    , ("ekg", ekgPackages)
    -- These are used in the Ness.* hierarchy, which probably only I use, and
    -- only from ghci, so I can omit the deps from common use.
    , ("ness", w "conduit-audio conduit-audio-sndfile conduit-audio-samplerate")
    ]
    where w = map (\p -> (p, "")) . words

enabledPackages :: [Package]
enabledPackages = map fst $ concat
    [ basicPackages
    , if Config.enableEkg localConfig then ekgPackages else []
    ]

-- | Packages supplied by tools/nix-enter.  These are also used by the CI
-- build.
nixPackages :: [Package]
nixPackages = map fst $ concat
    [ basicPackages
    -- , get "criterion"
    ]
    -- where
    -- get p = Map.findWithDefault [] p optionalPackages

ekgPackages :: [(Package, String)]
ekgPackages = [("ekg", "")]

-- * config implementation

ghcBinary :: FilePath
ghcBinary = "ghc"

build :: FilePath
build = "build"

options :: [String] -> Shake.ShakeOptions
options args = Shake.shakeOptions
    { Shake.shakeFiles = build </> "shake"
    -- I have my own concurrent output, which shake will mess up if it prints
    -- its own output.  Unfortunately this also suppresses the --version flag,
    -- and some other less useful ones.
    , Shake.shakeVerbosity = if version then Shake.Info else Shake.Warn
    , Shake.shakeReport = [build </> "report.html"]
    , Shake.shakeProgress =
        if verbose then const (pure ()) else Progress.report
    -- Post ghc 9.4, ghc finally works on file contents rather than just
    -- modtime.
    --
    -- I think ChangeModtimeAndDigestInput should be safe and efficient,
    -- git will change modtime on branch switches but not contents.
    , Shake.shakeChange = Shake.ChangeModtimeAndDigestInput

    -- Shake.ChangeDigest
    -- Compare equality of file contents digests, a file has changed if its
    -- digest changes. A touch will not force a rebuild. Use this mode if
    -- modification times on your file system are unreliable.
    --
    -- ChangeModtimeAndDigest
    -- A file is rebuilt if both its modification time and digest have changed.
    -- For efficiency reasons, the modification time is checked first, and if
    -- that has changed, the digest is checked.
    --
    -- ChangeModtimeAndDigestInput
    -- Use ChangeModtimeAndDigest for input/source files and ChangeModtime for
    -- output files. An input file is one which is a dependency but is not
    -- built by Shake as it has no matching rule and already exists on the file
    -- system.
    }
    where
    -- This is stupid, but shake only lets me set options before parsing flags,
    -- and I only know the verbosity after parsing flags.
    verbose = any ("-V" `List.isPrefixOf`) args || "--verbose" `elem` args
    -- TODO -V for verbose always surprises me, I'd flip V and v... but I don't
    -- think shake lets me.  Meanwhile, I was so often confused by -v not
    -- emitting anything I'd go and do a bunch of debugging before I realized
    -- -v is version, not verbose.
    version = any ("-v" `List.isPrefixOf`) args || "--version" `elem` args

data Config = Config
    { buildMode :: Mode
    , hscDir :: FilePath
    , chsDir :: FilePath
    , ghcLib :: FilePath
    , fltkVersion :: String
    , midiConfig :: MidiConfig
    , cLibs :: CLibs
    , configFlags :: Flags
    -- | GHC version as returned by 'parseGhcVersion'.
    , ghcVersion :: (Int, Int, Int)
    , ccVersion :: String
    -- | Absolute path to the root directory for the project.
    , rootDir :: FilePath
    } deriving (Show)

data CLibs = CLibs
    { _libfltk :: C.ExternalLibrary
    } deriving (Show)

buildDir :: Config -> FilePath
buildDir = modeToDir . buildMode

-- | Root of .o and .hi hierarchy.
oDir :: Config -> FilePath
oDir = (</> "obj") . buildDir

-- | Root for generated documentation.
buildDocDir :: FilePath
buildDocDir = build </> "doc"

-- | Root for documentation source.
docDir :: FilePath
docDir = "doc"

cabalDir :: FilePath
cabalDir = "doc/cabal"

-- * flags

type Flag = String

data Flags = Flags
    -- | -D flags.  This is used by both c++ and ghc.
    { define :: [Flag]
    -- | There's one global list of include dirs, for both haskell and C++.
    -- Technically they don't all need the same dirs, but it doesn't hurt to
    -- have unneeded ones.
    , cInclude :: [Flag]
    -- | Analogous to 'cInclude', this has -L flags, used when linking all
    -- C++ binaries.  TODO also use when linking hs?
    , cLibDirs :: [Flag]

    -- | Flags for c++.  This is the complete list and includes the 'define's
    -- and 'cInclude's.  This is global because all CcBinaries get these flags.
    , globalCcFlags :: [Flag]
    -- | Linker flags to link in whatever MIDI driver we are using today.
    -- There should be corresponding flags in 'define' to enable said driver.
    , midiLd :: [Flag]
    -- | GHC-specific flags.  Unlike 'globalCcFlags', this *isn't* the complete
    -- list.
    , hcFlags :: [Flag]
    -- | Flags needed when linking haskell.  Doesn't include the -packages.
    , hLinkFlags :: [Flag]
    -- | Flags to select package dbs and make packages visible.  Use
    -- 'packageFlags' to get the complete list.
    , globalPackageFlags :: [Flag]
    } deriving (Show)

-- TODO surely there is a GHC.Generic way to do this
instance Semigroup Flags where
    (<>)    (Flags a1 b1 c1 d1 e1 f1 g1 h1)
            (Flags a2 b2 c2 d2 e2 f2 g2 h2) =
        Flags (a1<>a2) (b1<>b2) (c1<>c2) (d1<>d2) (e1<>e2) (f1<>f2) (g1<>g2)
            (h1<>h2)

instance Monoid Flags where
    mempty = Flags [] [] [] [] [] [] [] []

-- | Like 'cInclude' except for things which do not wind up using cc, which
-- means that in a nix-shell they don't get the magic -I flags propagated via
-- env var, which means I have to do it myself.
cIncludeUnwrapped :: Flags -> IO [Flag]
cIncludeUnwrapped flags =
    (cInclude flags <>) . map ("-I"<>) <$> parseNixIncludeFlags
    -- They are actually -isystem, which would go after -I and only work with
    -- #include <>.  I think I don't care though.

parseNixIncludeFlags :: IO [Flag]
parseNixIncludeFlags =
    Lists.uniqueSort . maybe [] (extract . words) <$>
        Environment.lookupEnv "NIX_CFLAGS_COMPILE"
    where
    extract ("-isystem" : path : ws) = path : extract ws
    extract (_ : ws) = extract ws
    extract [] = []

-- * binaries

-- This section has project specific hardcoded lists of files.

-- ** hs

{- | Describe a single haskell binary.  The dependencies are inferred by
    chasing imports.
-}
data HsBinary = HsBinary
    { hsName :: FilePath
    , hsMain :: FilePath -- ^ main module
    , hsDeps :: [FilePath] -- ^ additional deps, relative to obj dir
    , hsGui :: GuiType
    , hsRtsFlags :: [Flag]
    } deriving (Show)

-- | RTS flags for generated binaries without an explicit target in
-- 'hsBinaries', like tests and profiles.
defaultRtsFlags :: [Flag]
defaultRtsFlags = ["-N", "-T"]

-- | GUI apps require some postprocessing.
data GuiType
    = NoGui -- ^ plain app
    | MakeBundle -- ^ run make_bundle on mac
    | HasIcon -- ^ run make_bundle, and add an icon from build/name.icns
    deriving (Show, Eq)

hsBinaries :: [HsBinary]
hsBinaries =
    [ gui "browser" "Instrument/Browser.hs" ["Instrument/browser_ui.cc.o"]
    , plain "import_query" "Shake/ImportQueryMain.hs"
    , plain "dump" "App/Dump.hs"
    -- ExtractDoc wants the global keymap, which winds up importing cmds that
    -- directly call UI level functions.  Even though it doesn't call the
    -- cmds, they're packaged together with the keybindings, so I wind up
    -- having to link in all that stuff anyway.
    , (plain "extract_doc" "App/ExtractDoc.hs") { hsDeps = ["fltk/fltk.a"] }
    , plain "extract_korvais" "Solkattu/ExtractKorvais.hs"
    , plain "generate_run_tests" "Util/Test/GenerateRunTests.hs"
    , plain "im_gc" "Synth/ImGcMain.hs"
    , plain "jscore" "Derive/JScore/JScoreMain.hs"
    , plain "linkify" "Util/Linkify.hs"
    , plain "logcat" "LogView/LogCat.hs"
    , gui "logview" "LogView/LogView.hs" ["LogView/logview_ui.cc.o"]
    , plain "make_db" "Instrument/MakeDb.hs"
    , plain "mixdown" "Synth/MixDown.hs"
    , plain "ness-submit" "Ness/Submit.hs"
    , plain "pprint" "App/PPrint.hs"
    , plain "repl" "App/Repl.hs"
    , plain "resample" "Util/Audio/ResampleMain.hs"
    , (gui "seq" "App/Main.hs" ["fltk/fltk.a"])
        { hsRtsFlags =
            [ "-N"
            -- Increase generation 0 size.  Informal tests with
            -- verify_performance seem to show a significant speed up.
            , "-A8m"
            -- Enable GC stats.  It's pretty cheap and is used by EKG,
            -- MemoryLeak_test, and LDebug.memory.
            , "-T"
            ]
        }
    , plain "send" "App/Send.hs"
    , (plain "shakefile" "Shake/Shakefile.hs")
        -- Turn off idle gc, and parallel gc, as recommended by the shake docs.
        { hsRtsFlags = ["-N", "-I0", "-qg", "-qb"] }
    , plain "show_timers" "LogView/ShowTimers.hs"
    , plain "stream_audio" "Synth/StreamAudioMain.hs"
    , plain "test_midi" "Midi/TestMidi.hs"
    , plain "tscore" "Derive/TScore/TScoreMain.hs"
    , plain "update" "App/Update.hs"
    , (plain "verify_performance" "App/VerifyPerformance.hs")
        { hsRtsFlags = ["-N", "-A8m"] }
    -- im
    , plain "sampler-im" "Synth/Sampler/SamplerIm.hs"
    , plain "faust-im" "Synth/Faust/FaustIm.hs"
    ]
    where
    plain name main = HsBinary
        { hsName = name
        , hsMain = main
        , hsDeps = []
        , hsGui = NoGui
        , hsRtsFlags = ["-N"]
        }
    gui name main deps = HsBinary
        { hsName = name
        , hsMain = main
        , hsDeps = deps
        , hsGui = HasIcon
        , hsRtsFlags = ["-N"]
        }

runProfile :: FilePath
runProfile = modeToDir Profile </> "RunProfile"

-- | This is run as a test, but must be compiled with optimization like
-- a profile.
runProfileTest :: FilePath
runProfileTest = modeToDir Profile </> "RunProfile-Cmd.MemoryLeak"

runTests :: FilePath
runTests = modeToDir Test </> "RunTests"

-- | Benchmarks from *_bench.hs, see "Util.Test.Bench".
runBench :: FilePath
runBench = modeToDir Opt </> "RunBench"

-- | Hardcoded list of files that should be processed with CPP when chasing
-- deps.
cppFlags :: Config -> FilePath -> Maybe [String]
cppFlags config fn
    -- TODO: I think this cInclude should be cIncludeUnwrapped because it looks
    -- like nix cpphs isn't wrapped.  But I don't care about system headers for
    -- the purposes of recompilation, because I don't expect those to change.
    | fn `Set.member` cppInImports = Just $
        cInclude (configFlags config) ++ define (configFlags config)
    | otherwise = Nothing

-- | Hardcoded list of modules that use CPP to determine their imports.  This
-- means I need to CPP the file first before tracking the dependencies.
--
-- It would be more robust to always run CPP if the file includes
-- 'LANGUAGE .*CPP' but there aren't many modules with CPP in their import
-- lists so it should be faster to hardcode them.
--
-- TODO this is error-prone, maybe I should have a hack in HsDeps to look for
-- #include in the import block.
-- TODO this is also needed if I use #defines, but why don't I always chase
-- includes?
cppInImports :: Set.Set FilePath
cppInImports = Set.fromList
    [ "App/Main.hs"
    , "Cmd/Repl.hs"
    , "Midi/MidiDriver.hs"
    , "App/LoadInstruments.hs"
    ]

-- | Generated src files.
generatedSrc :: HsDeps.Generated
generatedSrc = HsDeps.Generated
    { _generatedHs = Set.fromList [generatedKorvais]
    , _generatedExtensions = [".hsc", ".chs"]
    }

-- | Module that define 'main' and should get linked to their own binaries,
-- and the names of their eventual binaries.
nameToMain :: Map FilePath FilePath
nameToMain = Map.fromList [(hsName b, hsMain b) | b <- hsBinaries]

-- | Haskell files that use the FFI have dependencies on C++ source.
-- I could figure this out automatically by looking for @foreign import ...@
-- and searching for a neighboring .cc file with those symbols, but it's
-- simpler to give the dependency explicitly.  TODO a somewhat more modular way
-- would be a magic comment that declares a dependency on a C file.
hsToCc :: Map FilePath [FilePath]
hsToCc = Map.fromList $
    [ ("Midi/CoreMidi.hs", ["Midi/core_midi.cc"])
    , ("Midi/JackMidi.hsc", ["Midi/jack.cc"])
    , ("LogView/LogViewC.hsc", ["LogView/interface.cc"])
    , ("Instrument/BrowserC.hsc", ["Instrument/interface.cc"])
    , ("Util/Fltk.hs", ["Util/fltk_interface.cc"])
    , ("Synth/Faust/PatchC.hs",
        map ("Synth/Faust"</>) ["patch_c.cc"] ++ [generatedFaustAll])
    , ("Util/VectorC.hs", ["Util/vectorc.cc"])
    ] ++ map (, ["Ui/c_interface.cc"]) cInterface
    where
    cInterface =
        [ "Ui/BlockC.hsc", "Ui/KeycapsC.hsc", "Ui/RulerC.hsc", "Ui/StyleC.hsc"
        , "Ui/SymbolC.hsc", "Ui/TrackC.hsc", "Ui/UiMsgC.hsc"
        ]

criterionHsSuffix :: FilePath
criterionHsSuffix = "_criterion.hs"

-- ** cc

ccDeps :: Config -> C.Binary config -> [FilePath]
ccDeps config binary = map (oDir config </>) (C.binObjs binary)

libsamplerate :: C.ExternalLibrary
libsamplerate = Config.libsamplerate localConfig

libsndfile :: C.ExternalLibrary
libsndfile = C.library "sndfile"

-- I don't quite like this, because now everything is dependent on Config,
-- when I want minimal dependency.  Return strings with ${var} in them would
-- delay the dependency.
ccBinaries :: [C.Binary Config]
ccBinaries =
    [ (fltk "test_block" ["fltk/test_block.cc.o", "fltk/fltk.a"])
        { C.binLibraries = \c -> [libsamplerate, libfltk c] }
    , fltk "test_browser"
        [ "Instrument/test_browser.cc.o", "Instrument/browser_ui.cc.o"
        , "fltk/f_util.cc.o"
        ]
    , fltk "test_logview"
        [ "LogView/test_logview.cc.o", "LogView/logview_ui.cc.o"
        , "fltk/f_util.cc.o"
        ]
    -- im
    , playCacheBinary
    , pannerBinary
    , makePlayCacheBinary "test_play_cache" "test_play_cache.cc" [libsndfile] []
    ]
    where
    libfltk = _libfltk . cLibs
    fltk name objs = (C.binary name objs)
        { C.binLibraries = \config -> [libfltk config]
        , C.binPostproc = makeBundle False
        }

-- TODO This compiles under linux, but I have no idea if it actually produces
-- a valid vst.
playCacheBinary :: C.Binary Config
playCacheBinary =
    addVstFlags $ makePlayCacheBinary "play_cache" "PlayCache.cc" [] []

pannerBinary :: C.Binary Config
pannerBinary = addVstFlags $ C.binary "panner" ["Synth/play_cache/Panner.cc.o"]

-- | Add all the gizmos to make a VST.
addVstFlags :: C.Binary Config -> C.Binary Config
addVstFlags binary = binary
    { C.binName = C.binName binary <> soname
    , C.binObjs = "Synth/vst2/interface.cc.o" : C.binObjs binary
    , C.binLink = \c -> C.binLink binary c ++ case Util.platform of
        Util.Mac -> ["-bundle"]
        Util.Linux -> ["-shared", "-Wl,-soname=" <> soname]
    , C.binCompile = \c -> concat
        [ C.binCompile binary c
        -- TODO I need config for VST_BASE_DIR
        -- that means I need to split out rootDir to a independent Config
        -- that could even be static, then I don't need an argument.
        , ["-DVST_BASE_DIR=\"" <> (rootDir c </> "im") <> "\""]
        , case Util.platform of
            Util.Mac -> []
            Util.Linux -> ["-fPIC"]
        ]
    , C.binPostproc = \fn -> do
        makeBundle_ False BNDL False fn
        -- This is weird because the output is thing.vst, but I build with
        -- thing.  Really it should be thing.vst is built from thing via
        -- makeBundle, instead of this postproc thing.
        Util.system "touch" [fn] -- else shake gets upset
    }
    where
    soname = case Util.platform of
        Util.Mac -> ""
        Util.Linux -> ".so"

makePlayCacheBinary :: String -> FilePath -> [C.ExternalLibrary] -> [FilePath]
    -> C.Binary config
makePlayCacheBinary name main libs objs = (C.binary name [])
    { C.binObjs = (objs++) $ map (("Synth/play_cache"</>) . (++".o")) $
        [ main
        , "Flac.cc"
        , "Thru.cc", "Resample.cc", "SampleDirectory.cc", "SampleFile.cc"
        , "Streamer.cc", "Tracks.cc"
        , "Wav.cc"
        , "ringbuffer.cc"
        ]
    , C.binLibraries = const $
        [ case Util.platform of
            -- This is the system libsamplerate, not the hacked static one at
            -- 'libsamplerate'.  The reason is that linux doesn't like to put
            -- a .a lib in .so, it wants me to recompile with -fPIC.  In any
            -- case, play_cache doesn't need hacked libsamplerate.
            Util.Linux -> C.library "samplerate"
            -- Meanwhile OS X doesn't seem to care, so just use the same one.
            Util.Mac -> libsamplerate
        , C.library "FLAC", C.library "FLAC++"
        ] ++ [C.library "pthread" | Util.platform == Util.Linux]
        ++ libs
    }


{- | Since fltk.a is a library, not a binary, I can't just chase includes to
    know all the source files.  I could read fltk/*.cc at runtime, but the fltk
    directory changes so rarely it seems not a great burden to just hardcode
    them all here.

    'ccORule' has a special hack to give these '_libfltk' flags, since I don't
    have a separate CcLibrary target.
-}
fltkDeps :: Config -> [FilePath]
fltkDeps config = map (srcToObj config . ("fltk"</>))
    [ "Block.cc"
    , "CachedScroll.cc"
    , "Color.cc"
    , "EventTrack.cc"
    , "Keycaps.cc"
    , "MoveTile.cc"
    , "MsgCollector.cc"
    , "PeakCache.cc"
    , "RulerOverlay.cc"
    , "RulerTrack.cc"
    , "Scrollbar.cc"
    , "Selection.cc"
    , "SelectionOverlay.cc"
    , "SimpleScroll.cc"
    , "SkeletonDisplay.cc"
    , "StyleTable.cc"
    , "SymbolOutput.cc"
    , "SymbolTable.cc"
    , "Track.cc"
    , "TrackTile.cc"
    , "WrappedInput.cc"
    , "alpha_draw.cc"
    , "config.cc"
    , "f_util.cc"
    , "input_util.cc"
    , "types.cc"
    , "utf8.cc"
    , "util.cc"
    ] ++ map (srcToObj config)
    -- TODO this should be a separate library, but I can't be bothered while
    -- the shakefile is such a mess
    [ "Synth/play_cache/Wav.cc"
    ]

-- * mode

data Mode = Debug | Opt | Test | Profile deriving (Eq, Enum, Show)

allModes :: [Mode]
allModes = [Debug .. Profile]

modeToDir :: Mode -> FilePath
modeToDir mode = (build </>) $ case mode of
    Debug -> "debug"
    Opt -> "opt"
    Test -> "test"
    Profile -> "profile"

targetToMode :: FilePath -> Maybe Mode
targetToMode target = snd <$> List.find ((`List.isPrefixOf` target) . fst)
    (zip (map modeToDir [Debug ..]) [Debug ..])

data MidiConfig = StubMidi | JackMidi | CoreMidi deriving (Show, Eq)

ghcWarnings :: Config -> [String]
ghcWarnings config = concat
    [ ["-W", "-Wcompat"]
    -- pass -Wundef to CPP for warnings on #if TYPO
    , ["-Wcpp-undef" | ver >= (8, 2, 0)]
    , map ("-W"++) warns
    , map ("-Wno-"++) noWarns
    ]
    where
    ver = ghcVersion config
    warns =
        [ "default"
        , "identities"
        , "incomplete-record-updates"
        , "incomplete-patterns"
        , "invalid-haddock"
        , "partial-fields"

        -- I have a ton of these.
        -- , "missing-signatures"

        -- Super noisy, I can't even write 'deriving (Show)' any more!
        -- , "missing-deriving-strategies"
        -- The 8.2.1 docs claim it's on by default, but it's not.
        , "redundant-constraints"
        , "unused-matches"
        , "wrong-do-bind"
        -- This has many false positives because it doesn't know what binary
        -- I'm building.
        -- , "unused-packages"
        ]
    noWarns = concat
        -- This is just about ($xyz) for TemplateHaskell, which I don't use,
        -- and (%n) for linear, which I'm unlikely to use.
        [ ["operator-whitespace-ext-conflict" | ver >= (9, 2, 1)]
        -- TEST ifdefs can cause duplicate exports if they add X(..) to the
        -- X export.
        , ["duplicate-exports" | buildMode config `elem` [Test, Profile]]
        , ["x-partial" | ver >= (9, 10, 1)]
        -- I use it monomorphic anyway.
        , ["x-data-list-nonempty-unzip" | ver >= (9, 10, 1)]
        ]

configure :: IO (Mode -> Config)
configure = do
    env <- Environment.getEnvironment
    let midi = midiFromEnv env
    (fltkVersion, fltkCs, fltkLds) <-
        configureFltk (Config.fltkConfig localConfig)
    ghcLib <- run ghcBinary ["--print-libdir"]
    let ghcVersion = parseGhcVersion ghcLib
    ccVersion <- run "cc" ["--version"]
    -- When configured for v2 cabal, then use this package db.
    -- cabal.project should have had it write .ghc.environment.
    globalPackageFlags <- if Config.useCabalV2 localConfig
        then maybe
            (Util.errorIO "useCabalV2=True but no .ghc.environment,\
                \ should have been created by cabal build --only-dep")
            (pure . cabalV2PackageFlags) =<< Util.readGhcEnvironment ghcVersion
        else enabledPackageFlags
    -- TODO this breaks if you run from a different directory
    rootDir <- Directory.getCurrentDirectory
    pure $ \mode -> Config
        { buildMode = mode
        , hscDir = build </> "hsc"
        , chsDir = build </> "chs"
        , ghcLib
        , fltkVersion
        , midiConfig = midi
        , cLibs = CLibs
            { _libfltk = C.ExternalLibrary
                { libLink = fltkLds
                , libCompile = fltkCs
                }
            }
        , configFlags = setGlobalCcFlags mode $ mconcat
            [ configFlags mode ghcVersion globalPackageFlags fltkCs
            , osFlags midi
            ]
        , ghcVersion = ghcVersion
        , ccVersion = ccVersion
        , rootDir = rootDir
        }
    where
    configFlags mode ghcVersion globalPackageFlags fltkCs = mempty
        { define = concat
            [ ["-DTESTING" | mode `elem` [Test, Profile]]
            , ["-DSTUB_OUT_FLTK" | mode == Test]
            , ["-DBUILD_DIR=\"" ++ modeToDir mode ++ "\""]
            , ["-DGHC_VERSION=" ++ ghcVersionMacro ghcVersion]
            , Config.extraDefines localConfig
            ]
        , cInclude = concat
            [ map ("-I"<>) [".", "" ++ modeToDir mode, "fltk"]
            -- Put these before 'Config.globalIncludes' to make sure I don't
            -- see the system header.  E.g. homebrew also has FL/*.
            -- TODO this breaks the idea of modular libraries, but the haskell
            -- flags really have to be global, because any difference in CPP
            -- flags causes ghc to not want to load .o files.
            , C.libCompile libsamplerate
            , C.libCompile (Config.rubberband localConfig)
            -- Only the -Is, since the -Ds are for c++ only, and are already
            -- in '_libfltk' libCompile.
            , filter ("-I" `List.isPrefixOf`) fltkCs
            , map ("-I"<>) (Config.globalIncludes localConfig)
            ]
        , cLibDirs = map ("-L"<>) $ Config.globalLibDirs localConfig
        , hcFlags = concat
            -- This is necessary for ghci loading to work in 7.8.
            -- Except for profiling, where it wants "p_dyn" libraries, which
            -- don't seem to exist.
            [ ["-dynamic" | mode /= Profile]
            -- Omit "In the first argument" etc from type errors.
            -- In ghc > 9.2?
            -- , ["-fno-show-error-context"]
            , case mode of
                Debug -> []
                Opt -> ["-O"]
                -- ghci is very annoynig with hpc, it does a hard crash
                -- when it notices the tix file is out of date, and there's no
                -- way to disable trying to write coverage.
                Test -> [] -- ["-fhpc"]
                Profile -> ["-O", "-prof"] ++ map ("-fprof-"<>)
                    -- I use manual SCCs for accuracy, but auto ones can be
                    -- useful to figure out where to put manual ones.
                    [ "manual" -- SCC pragmas
                    -- , "auto-top" -- non-INLINE toplevel
                    -- , "auto-exported" -- non-INLINE exported
                    -- , "auto-calls" -- everything, good for stack traces
                    , "late" -- after optimizer and unfoldings
                    -- , "late-inline" -- like late, but less late
                    -- , "callers=*globs-ok*"
                    ]
            ]
        , hLinkFlags = concat
            [ ["-rtsopts", "-threaded"]
            -- This has essentially no overhead.  A small initialization
            -- overhead which should go away in 9.4.
            , [ "-eventlog"
              | ghcVersion < (9, 4, 0) && Config.enableEventLog localConfig
                && mode == Opt
              ]
            , ["-dynamic" | mode /= Profile]
            , ["-prof" | mode == Profile]
            -- 'Config.globalLibDirs' is not here, but in 'linkHs', because it
            -- has to go after the per-library -Ls.
            , map ("-framework-path="<>)
                (Config.extraFrameworkPaths localConfig)
            ]
        , globalPackageFlags = globalPackageFlags
        }
    -- This one breaks the monoid pattern because it groups other flags,
    -- which is because the flags are a mess and not in any kind of normal
    -- form.
    setGlobalCcFlags mode flags = flags
        { globalCcFlags = concat
            [ define flags
            , cInclude flags
            , case mode of
                Opt -> ["-O2"]
                Debug -> ["-ggdb"]
                _ -> []
            , ["-Wall"]
            -- I'd like to turn on -Wold-style-cast, but faust uses it a lot
            , [stdCpp]
            , ["-fPIC"] -- necessary for ghci loading to work in 7.8
            -- Turn on Effective C++ warnings, which includes uninitialized
            -- variables.  Unfortunately it's very noisy with lots of false
            -- positives.  Also, this is only for g++.
            -- , ["-Weffc++"]
            ]
        }
    osFlags midi = case Util.platform of
        -- In C and C++ programs the OS specific defines like __APPLE__ and
        -- __linux__ are already defined, but ghc doesn't define them.
        Util.Mac -> mempty
            -- These apparently control which APIs are visible.  But they
            -- make it slightly more awkward for ghci since it needs the
            -- same flags to load .o files, and things seem to work without
            -- them, so I'll omit them for the time being.
            -- { define = ["-DMAC_OS_X_VERSION_MAX_ALLOWED=1060",
            --     "-DMAC_OS_X_VERSION_MIN_REQUIRED=1050"]
            { define = ["-D__APPLE__"]
            , midiLd = if midi == CoreMidi
                then frameworks ["CoreFoundation", "CoreMIDI", "CoreAudio"]
                else []
            -- librubberband uses this.  TODO I really need modular libraries!
            , hLinkFlags = frameworks ["Accelerate"]
            }
        Util.Linux -> mempty
            { midiLd = if midi == JackMidi
                -- -ljack is needed for PortAudio.initialize, or it will fail
                -- with errors like "Client name conflicts with another running
                -- client".  Why must jack be so unfriendly?
                then ["-ljack"]
                else []
            , define = ["-D__linux__"]
            }
    run cmd args = strip <$> Process.readProcess cmd args ""
    frameworks = concatMap (\f -> ["-framework", f])

stdCpp :: String
stdCpp = "-std=c++17"

configureFltk :: FilePath -> IO (String, [Flag], [Flag])
configureFltk fltkConfig = do
    -- prefix includes the install path, I may have two of the same version!
    fltkVersion <- run fltkConfig ["--prefix"]
    fltkCs <- filter wantCflag . words <$> run fltkConfig ["--cflags"]
    fltkLds <- filter (`notElem` unwanted) . words <$>
        run (Config.fltkConfig localConfig) ["--ldflags"]
    pure (fltkVersion, fltkCs, fltkLds)
    where
    -- TODO: newer fltk passes -pthread, which apparently just adds -lpthread
    -- and some defines, which are already in there.  This is extra weird
    -- because gcc passes to the linker via -Wl,xyz while ghc uses -optl=xyz.
    -- But ghc's -optl is not actually the linker, but the compiler.
    unwanted = ["-pthread"]
    -- fltk-config --cflags started putting -g and -O2 in the flags, which
    -- messes up hsc2hs, which wants only CPP flags.
    wantCflag w = any (\c -> ('-':c:"") `List.isPrefixOf` w) ['I', 'D']
    run cmd args = strip <$> Process.readProcess cmd args ""

{- | Adapt C linker flags for ghc's link line.

    This must not be applied to 'linkCc' flags, because clang understands
    -optl=x as the joined form of -o, so it silently becomes an output file
    named "ptl=x", taking the following argument with it in the
    -weak_framework case, and then the real -o overrides it.  That's how
    -weak_framework ScreenCaptureKit went missing, and test_block failed to
    link with undefined _OBJC_CLASS_$_SC* symbols.
-}
ghcLdFlags :: [Flag] -> [Flag]
ghcLdFlags = go
    where
    go (flag : flags)
        -- ghc 9.2 supports -framework but not -weak_framework.  As of fltk
        -- 1.4.4 these are UniformTypeIdentifiers, used by
        -- Fl_Native_File_Chooser_MAC.mm, and ScreenCaptureKit, used by
        -- fl_capture_window on macOS >=15.
        | flag == "-weak_framework", path : flags <- flags =
            optl flag : optl path : go flags
        -- I get -Wl,-rpath,/nix/store/... stuff from nix.
        | "-Wl," `List.isPrefixOf` flag = optl flag : go flags
        | otherwise = flag : go flags
    go [] = []
    optl = ("-optl="<>)

-- | Flags used by both ghc and haddock.  This is unlike 'hcFlags', which is
-- used by ghc only, and vary based on Mode.
ghcGlobalFlags :: [Flag]
ghcGlobalFlags =
    -- There's no particular reason for --nomacro, except I don't use
    -- them, and I don't want to start unless for good reason.
    ["-pgmP", "cpphs --nomacro --cpp"] ++ ghcLanguageFlags
    -- https://gitlab.haskell.org/ghc/ghc/issues/17185

-- | Language extensions which are globally enabled.
ghcLanguageFlags :: [Flag]
ghcLanguageFlags = map ("-X"++)
    [ "GHC2021"
    -- This enables slightly more concise record initialization and doesn't
    -- seem to hurt anything.
    , "DisambiguateRecordFields"
    , "LambdaCase"
    , "MultiWayIf"
    -- Used to be standard, 9.2 removed it
    , "NondecreasingIndentation"
    -- This is already off in GHC2021, but turned back on in GHC2024.
    -- However, I rely on it in a few places.  TODO fix those places
    , "NoMonoLocalBinds"
    , "OverloadedRecordDot"
    , "OverloadedStrings"
    , "StrictData"
    ]

-- | When using gcc I get these defines automatically, but I need to add them
-- myself for ghci.  But then c2hs complains about duplicate definitions, so
-- filter them back out for that.  Nothing you can't fix by layering on another
-- hack!
platformDefines :: [Flag]
platformDefines = ["-D__APPLE__", "-D__linux__"]

packageFlags :: Flags -> Maybe FilePath -> [Flag]
packageFlags flags mbHs = globalPackageFlags flags ++ extra
    where
    extra
        -- .ghc.environment should already have all the packages.
        | Config.useCabalV2 localConfig = []
        | otherwise = map ("-package="<>) $ maybe [] extraPackagesFor mbHs

-- | Use exactly the packages from .ghc.environment.
cabalV2PackageFlags :: ([FilePath], [Util.PackageId]) -> [Flag]
cabalV2PackageFlags (packageDbs, packageIds) =
    "-no-user-package-db" : "-hide-all-packages"
        : map ("-package-db="<>) packageDbs
        ++ map (\(Util.PackageId pkg) -> "-package-id=" <> pkg) packageIds

-- | Get flags for 'enabledPackages' from the installed packages.
--
-- A package can have sublibraries, which ghc registers under the same package
-- name.  Given -package=vector, ghc may choose vector's sublibrary, and hide
-- vector itself.  -package-id avoids that.
enabledPackageFlags :: IO [Flag]
enabledPackageFlags = do
    out <- Process.readProcess "ghc-pkg" ["field", "*", "name,id"] ""
    let nameToIds = Map.fromListWith (++) $ parse $ words out
    pure $ map (toFlag nameToIds) enabledPackages
    where
    toFlag nameToIds name = case Map.lookup name nameToIds of
        Just [pkgId] -> "-package-id=" <> pkgId
        -- If it's not installed, ghc will complain when it's needed.  If there
        -- are multiple versions, ghc will choose the latest.
        _ -> "-package=" <> name
    -- Sublibraries have a mangled name, like z-vector-z-benchmarks-O2.
    parse ("name:" : name : "id:" : pkgId : rest) =
        (name, [pkgId]) : parse rest
    parse [] = []
    parse ws = error $ "can't parse ghc-pkg output: " <> unwords (take 4 ws)

-- | This is a hack so I can add packages that aren't in 'enabledPackages'.
-- This is for packages with tons of dependencies that I usually don't need.
extraPackagesFor :: FilePath -> [Package]
extraPackagesFor hs
    | criterionHsSuffix `List.isSuffixOf` hs = ["criterion"]
    | otherwise = []

-- | Parse the GHC version out of the @ghc --print-libdir@ path.  Technically
-- I should probably use ghc --numeric-version, but I already have libdir so
-- let's not run ghc again.
parseGhcVersion :: FilePath -> (Int, Int, Int)
parseGhcVersion path =
    Maybe.fromMaybe (error $ "parseGhcVersion: can't parse " <> show path) $
        parse =<< List.find (prefix `List.isPrefixOf`)
            (Lists.split (=='/') path)
    where
    prefix = "ghc-"
    parse cs = case Lists.split (=='.') (drop (length prefix) cs) of
        -- take 3 to avoid getting confused by versions like 8.0.1.20161213.
        a : b : c : _ ->
            (,,) <$> Read.readMaybe a <*> Read.readMaybe b <*> Read.readMaybe c
        _ -> Nothing

-- | Generate a number CPP can compare.
ghcVersionMacro :: (Int, Int, Int) -> String
ghcVersionMacro (a, b, c) =
    dropWhile (=='0') $ concatMap (pad0 . show) [a, b, c]
    where
    pad0 [c] = '0' : c : []
    pad0 cs = cs

type InferConfig = FilePath -> Config

-- | Figure out the Config for a given target by looking at its directory.
inferConfig :: (Mode -> Config) -> InferConfig
inferConfig modeConfig = maybe (modeConfig Debug) modeConfig . targetToMode

-- * rules

main :: IO ()
main = Concurrent.withConcurrentOutput $ Regions.displayConsoleRegions $ do
    IO.hSetBuffering IO.stdout IO.LineBuffering
    env <- Environment.getEnvironment
    modeConfig <- configure
    args <- Environment.getArgs
    -- Special mode to show the auto detected config.
    case args of
        ["debug"] -> printConfig $ modeConfig Debug
        ["opt"] -> printConfig $ modeConfig Opt
        ["test"] -> printConfig $ modeConfig Test
        ["profile"] -> printConfig $ modeConfig Profile
        _ -> pure ()
    writeGhciFlags modeConfig
    makeDataLinks
    writeDeps (cabalDir </> "nix-packages") nixPackages
    Shake.shakeArgsWith (options args) [] $ \[] targets -> pure $ Just $ do
        cabalRule "karya.cabal"
        faustRules
        generateKorvais
        matchBuildDir hsconfigH ?> hsconfigHRule
        let infer = inferConfig modeConfig
        setupOracle env (modeConfig Debug)
        matchObj "fltk/fltk.a" ?> \fn -> do
            let config = infer fn
            need (fltkDeps config)
            Util.system "ar" $ ["-rs", fn] ++ fltkDeps config
        mapM_ (cBinaryRule infer) ccBinaries
        mapM_ (hsBinaryRule infer) hsBinaries
        (build </> "*.icns") %> \fn -> do
            -- Build OS X .icns file from .iconset dir.
            let iconset = "doc/icon" </> nameExt fn "iconset"
            icons <- Shake.getDirectoryFiles "" [iconset </> "*"]
            need icons
            Util.system "iconutil" ["-c", "icns", "-o", fn, iconset]
        forM_ extractableDocs $ \fn ->
            fn %> extractDoc (modeConfig Opt)
        testRules (modeConfig Test)
        profileRules (modeConfig Profile)
        benchRules (modeConfig Opt)
        -- Opt in case profiling flags make a difference, but they can't
        -- use UiTest.
        criterionRules (modeConfig Opt)
        criterionRules (modeConfig Profile)
        criterionRules (modeConfig Test) -- for typecheck-ci
        markdownRule (buildDir (modeConfig Opt) </> "linkify")
        hsc2hsRule (modeConfig Debug) -- hsc2hs only uses mode-independent flags
        chsRule (modeConfig Debug)
        hsOHiRule infer
        ccORule infer
        dispatch modeConfig targets

printConfig :: Config -> IO ()
printConfig config = do
    PPrint.pprint config
    Exit.exitSuccess

-- ** oracle

newtype Question a = Question () deriving
    ( Show, Eq, Hashable.Hashable, Binary.Binary
    , DeepSeq.NFData
    )

data GhcQ
type instance Shake.RuleResult (Question GhcQ) = String

data FltkQ
type instance Shake.RuleResult (Question FltkQ) = String

data ReplQ
type instance Shake.RuleResult (Question ReplQ) = Bool

data MidiQ
type instance Shake.RuleResult (Question MidiQ) = String

setupOracle :: [(String, String)] -> Config -> Shake.Rules ()
setupOracle env config = do
    Shake.addOracle $ \(_ :: Question GhcQ) -> pure (ghcLib config)
    Shake.addOracle $ \(_ :: Question FltkQ) -> pure (fltkVersion config)
    -- Previously, linking ghc took so long it was worth linking without the
    -- REPL.  But dynamic linking is fast enough that I can reverse it, and
    -- eventually remove norepl if I never wind up using it.
    Shake.addOracle $ \(_ :: Question ReplQ) ->
        pure ("norepl" `notElem` map fst env)
    Shake.addOracle $ \(_ :: Question MidiQ) -> pure (midiDriver :: String)
    pure ()
    where
    midiDriver = case midiFromEnv env of
        StubMidi -> "STUB_MIDI"
        JackMidi -> "JACK_MIDI"
        CoreMidi -> "CORE_MIDI"

midiFromEnv :: [(String, String)] -> MidiConfig
midiFromEnv env = case lookup "midi" env of
      Just "stub" -> StubMidi
      Just "jack" -> JackMidi
      Just "core" -> CoreMidi
      Just unknown -> error $ "midi driver should be stub, jack, or core: "
        ++ show unknown
      Nothing -> case Util.platform of
          Util.Mac -> CoreMidi
          Util.Linux -> JackMidi

-- ** misc rules

-- | Dynamically generated header.
hsconfigH :: FilePath
hsconfigH = "hsconfig.h"

hsconfigPath :: Config -> FilePath
hsconfigPath config = buildDir config </> hsconfigH

-- | Write a header to configure the haskell compilation.
--
-- It's in a separate file so that the relevant haskell files can include it.
-- This way only those files will recompile when the config changes.
hsconfigHRule :: FilePath -> Shake.Action ()
hsconfigHRule fn = do
    -- I probably don't need this because the oracles should notice changes,
    -- but it's cheap to run and writeFileChanged won't cause further
    -- rebuilding, so let's just run it.
    Shake.alwaysRerun
    useRepl <- Shake.askOracle (Question () :: Question ReplQ)
    useRepl <- pure $ useRepl && targetToMode fn /= Just Test
    midiDriver <- Shake.askOracle (Question () :: Question MidiQ)
    Shake.writeFileChanged fn $ unlines
        [ "/* Created automatically by the shakefile. */"
        , "#pragma once"
        , define useRepl "INTERPRETER_GHC"
        , define True midiDriver
        , define (Config.enableEkg localConfig) "USE_EKG"
        , define True "ENABLE_IM"
        ]
    where
    define b name = (if b then "#define " else "#undef ") ++ name

-- | Match a file in @build/<mode>/obj/@ or @build/<mode>/@.
matchObj :: Shake.FilePattern -> FilePath -> Bool
matchObj pattern fn =
    matchPrefix (map ((</> "obj") . modeToDir) allModes) pattern fn
    || matchPrefix (map modeToDir allModes) pattern fn

-- | Match a file in @build/<mode>/@.
matchBuildDir :: Shake.FilePattern -> FilePath -> Bool
matchBuildDir = matchPrefix (map modeToDir allModes)

matchPrefix :: [Shake.FilePattern] -> Shake.FilePattern -> FilePath -> Bool
matchPrefix prefixes pattern fn =
    case msum $ map (flip dropPrefix fn) prefixes of
        Nothing -> False
        Just rest -> pattern ?== dropWhile (=='/') rest

dispatch :: (Mode -> Config) -> [String] -> Shake.Rules ()
dispatch modeConfig targets
    | null targets = error $ "no mk targets, valid targets are:\n" <> unlines
        [ "- any target in build/{debug,opt,test,profile}/xyz"
        , "- tests-xyz where xyz is a RunTests-xyz target"
        , "- one of: " <> unwords (Map.keys specialTargets)
        ]
    | otherwise = do
        handled <- mapM hardcoded targets
        Shake.want [target | (False, target) <- zip handled targets]
    where
    allBinaries = map hsName hsBinaries ++ map C.binName ccBinaries
    hardcoded target
        | Just run <- Map.lookup target specialTargets = run
        | Just tests <- dropPrefix "tests-" target = action $ do
            need [runTestsTarget (Just tests)]
            Util.system "tools/run_tests" [runTestsTarget (Just tests)]
        | otherwise = pure False
    specialTargets = Map.fromList
        -- I should probably run this in keepGoing mode, -k.
        [ ("validate",) $ action $ do
            -- Unfortunately, verify_performance is the only binary in
            -- opt, which causes most of the opt tree to build.  I could build
            -- a debug one, but debug deriving is really slow.
            let opt = (modeToDir Opt </>)
            needEverything [opt "verify_performance", runTests, runProfileTest]
            testsProfiles
            Util.shell $ opt "verify_performance --out=build/verify\
                \ save/complete/*"
        , ("verify",) $ action $ do
            let opt = (modeToDir Opt </>)
            need [opt "verify_performance"]
            Util.shell $ opt "verify_performance --out=build/verify\
                \ save/complete/*"
        -- Compile everything, like validate but when I don't want to test.
        , ("typecheck",) $ action $ needEverything []
        -- Like typecheck, but compile everything as Test, which speeds things
        -- up a lot.  This is for running on CI, so also omit things I know
        -- won't build there.
        , ("typecheck-ci",) $ action needEverythingCI
        , ("binaries",) $ do
            Shake.want $ map (modeToDir Opt </>) allBinaries
            pure True
        , ("clean",) $ action $ do
            -- The shake database will remain because shake creates it after the
            -- shakefile runs, but that's probably ok.
            Util.system "rm" ["-rf", build]
            Util.system "mkdir" [build]
        , ("doc",) $ action $ need extractableDocs
        , ("docs",) $ action $ makeAllDocumentation modeConfig
        , ("haddock",) $ action $ makeHaddock modeConfig
        , ("hlint",) $ action $ hlint (modeConfig Debug)
        , ("md",) $ action $ need . map docToHtml =<< getMarkdown
        , ("profile",) $ action $ do
            need [runProfile]
            let withScc = "-fprof-auto-top"
                    `elem` hcFlags (configFlags (modeConfig Profile))
            Util.system "tools/summarize_profile.py"
                [if withScc then "scc" else "no-scc"]
        , ("show-debug",) $ action $ liftIO $ PPrint.pprint (modeConfig Debug)
        , ("show-opt",) $ action $ liftIO $ PPrint.pprint (modeConfig Opt)
        , ("tests-profiles",) $ action testsProfiles
        -- Run tests with no tags.
        , ("tests",) $ action normalTests
        ]
    action act = Shake.action act >> pure True
    runTestsTarget tests = runTests ++ maybe "" ('-':) tests
    needEverything more = do
        criterion <- getCriterionTargets (modeConfig Profile)
        need $ map (modeToDir Debug </>) allBinaries
            ++ criterion ++ [runTests, runProfile] ++ more
    -- See typecheck-ci
    needEverythingCI = do
        -- TODO: include criterion in the deps to re-enable this.
        -- criterion <- getCriterionTargets (modeConfig Test)
        need $ map (modeToDir Test </>)
                (filter (`notElem` cantBuild) allBinaries)
            -- ++ criterion
            ++ [runTests]
            -- This is missing runProfile, but at the moment I can't be
            -- bothered to get that to compile in build/test.
        where
        cantBuild = [C.binName playCacheBinary]

normalTests :: Shake.Action ()
normalTests = do
    need [runTests]
    Util.system "tools/run_tests" [runTests, "^normal-"]

testsProfiles :: Shake.Action ()
testsProfiles = do
    need [runTests, runProfileTest]
    Util.system "tools/run_tests" [runTests, runProfileTest, "^normal-"]

hlint :: Config -> Shake.Action ()
hlint config = do
    hs <- liftIO $ getAllHs config
    need hs
    Util.systemKeepGoing "hlint" $
        [ "--report=" <> build </> "hlint.html"
        , "--cpp-define=TESTING"
        , "--cpp-include=" <> buildDir config
        ] ++ hs

-- ** doc

-- | Make all documentation.
makeAllDocumentation :: (Mode -> Config) -> Shake.Action ()
makeAllDocumentation modeConfig = do
    docs <- getMarkdown
    need $ extractableDocs ++ map docToHtml docs
    _ <- makeHaddock modeConfig
    pure ()

-- | Docs produced by extract_doc.
extractableDocs :: [FilePath]
extractableDocs =
    map (buildDocDir </>) ["keymap.html", "calls.html", "scales.html"]

extractDoc :: Config -> FilePath -> Shake.Action ()
extractDoc config fn = do
    let bin = buildDir config </> "extract_doc"
    need [bin]
    let name = FilePath.takeFileName (FilePath.dropExtension fn)
    Util.shell $ unwords [bin, name, ">", fn]

getMarkdown :: Shake.Action [FilePath]
getMarkdown = map (docDir</>) <$> Shake.getDirectoryFiles docDir ["*.md"]

-- TODO This always generates haddock, even if no input files have changed.
-- I used to use Util.findHs in 'getAllHs', but it still always generated, so
-- using command all_hs.py is not the problem.
makeHaddock :: (Mode -> Config) -> Shake.Action [FilePath]
makeHaddock modeConfig = do
    let config = modeConfig Debug
    hs <- filter (wantsHaddock config) <$> liftIO (getAllHs config)
    need $ hsconfigPath config : hs
    let flags = configFlags config
    interfaces <- liftIO $ getHaddockInterfaces (packageFlags flags Nothing)
    entry <- liftIO $ either Util.errorIO pure =<< SourceControl.current "."
    let title = mconcat
            [ "Karya, built on "
            , SourceControl.showDate (SourceControl._date entry)
            , " (", SourceControl._hash entry, ")"
            ]
    -- This is like 'ghcFlags', but haddock takes slightly different flags.
    includeFlags <- liftIO $ cIncludeUnwrapped flags
    let ghcFlags = concat
            [ ghcGlobalFlags
            , define flags
            , includeFlags
            , packageFlags flags Nothing
            , ["-i" <> List.intercalate ":" [hscDir config, chsDir config]]
            ]
    Util.system "haddock" $
        [ "--html"
        , "-B", ghcLib config
        , "--title=" <> Text.unpack title
        , "--hyperlinked-source"
        , "--prologue=doc/prologue"
        , "--package-name=karya" -- otherwise it warns incessantly
        -- Don't report every single function without a doc.
        , "--no-print-missing-docs"
        -- Haddock can't just use what you typed, or M.f, but this is
        -- the closest there seems to be.
        , "--qual=relative"
        , "-o", build </> "haddock"
        ] ++ concat
        [ map ("--read-interface="<>) interfaces
        , map ("--optghc="<>) ghcFlags
        , hs
        ]
    pure hs

-- | Get paths to haddock interface files for all the packages.
getHaddockInterfaces :: [Flag] -> IO [String]
getHaddockInterfaces packageDbFlags = do
    -- ghc-pkg annoyingly provides no way to get a field from a list of
    -- packages.
    --
    -- TODO why do I have to do this?  Isn't there a less manual way to run
    -- haddock?
    interfaces <- forM packages $ \package ->
        Process.readProcess "ghc-pkg"
            (flags ++ ["field"] ++ package ++ ["haddock-interfaces"])
            ""
    -- Some pkgs, like primitive, don't seem to to include .haddock for some
    -- reason.
    filterM Directory.doesPathExist $ map extract interfaces
    where
    -- --global re-enables the global db, necessary for bootlibs.
    flags
        | Config.useCabalV2 localConfig = "--global" : packageDbs
        | otherwise = packageDbs
    -- ghc-pkg uses similar but not the same flags as ghc itself.
    (packageDbs, packages) = Either.partitionEithers $
        Maybe.mapMaybe adjust packageDbFlags
    adjust flag
        | "-package-db=" `List.isPrefixOf` flag = Just $ Left $ "-" <> flag
        | (pkg, True) <- Lists.dropPrefix "-package-id=" flag =
            Just $ Right ["--unit-id", pkg]
        | (pkg, True) <- Lists.dropPrefix "-package=" flag = Just $ Right [pkg]
        | flag `elem` ["-no-user-package-db", "-hide-all-packages"] = Nothing
        | otherwise = error $ "unrecognized packageDbFlags flag: " <> flag
    extract = drop 1 . dropWhile (/=' ') . takeWhile (/='\n')

-- | Get all hs files in the repo, in their .hs form (so it's the generated
-- output from .hsc or .chs).
getAllHs :: Config -> IO [FilePath]
getAllHs config =
    filterHs . lines <$>
        Process.readProcess "git" ["ls-tree", "--name-only", "-r", "HEAD"] ""
    where
    filterHs fnames = concat $
        hs :
            [ map (hscToHs (hscDir config)) hsc
            , map (chsToHs (chsDir config)) chs
            ]
        where
        (hs, fnames1) = get ".hs" fnames
        (hsc, fnames2) = get ".hsc" fnames1
        (chs, _fnames3) = get ".chs" fnames2
        get suffix = List.partition (suffix `List.isSuffixOf`)

-- | Should this module have haddock documentation generated?
wantsHaddock :: Config -> FilePath -> Bool
wantsHaddock config hs = not $ or $
    -- no docs for scripts in tools, or dist-newstyle/, but do want build/hsc/
    [ not ((build <> "/") `List.isPrefixOf` hs)
        && maybe False (not . Char.isUpper) (Lists.head hs)
    , "Ness/" `List.isPrefixOf` hs -- ness stuff still uses conduit-audio
    , "_test.hs" `List.isSuffixOf` hs
    , "_profile.hs" `List.isSuffixOf` hs
    , "_bench.hs" `List.isSuffixOf` hs
    , "_criterion.hs" `List.isSuffixOf` hs
    -- This will crash hsc2hs on OS X since jack.h is likely not present.
    -- TODO NOTE [no-package]
    , midi /= JackMidi && hs == hscToHs (hscDir config) "Midi/JackMidi.hsc"

    -- Omit test util modules as well.  This is because UiTest has
    -- #ifndef TESTING #error in it to prevent imports from non-tests, but
    -- if I run haddock with -DTESTING, the extra module exports cause tons
    -- of duplicate haddock.  Haddock for test utils is not so important, so
    -- let's just omit them.
    , "Test.hs" `List.isSuffixOf` hs
    , "TestInstances.hs" `List.isSuffixOf` hs
    , hs == "Derive/DeriveQuickCheck.hs"
    ]
    where midi = midiConfig config

-- ** packages

cabalRule :: FilePath -> Shake.Rules ()
cabalRule fn = (>> Shake.want [fn]) $ fn %> \_ -> do
    Shake.alwaysRerun
    template <- Shake.readFile' (cabalDir </> "karya.cabal.template")
    Shake.writeFileChanged fn $ template <> cabalFile

cabalFile :: String
cabalFile = unlines $ concat
    [ concatMap declareCondition (Map.keys optionalPackages)
    , [ ""
      , "library"
      , indent 1 "build-tool-depends: cpphs:cpphs, c2hs:c2hs"
      , indent 1 "build-depends:"
      ]
    , dependsList 2 basicPackages
    , concatMap mkCond $ Map.toAscList optionalPackages
    ]
    where
    declareCondition name =
        [ "flag " <> name
        , indent 1 "default: False"
        ]
    mkCond (name, pkgs) =
        [ indent 1 $ "if flag(" <> name <> ")"
        , indent 2 "build-depends:"
        ] ++ dependsList 3 pkgs
    dependsList n = commas . map (mkLine n) . List.sort
    mkLine n (package, constraint) =
        indent n $ package <> if null constraint then "" else " " <> constraint
    indent n = (replicate (n*4) ' ' <>)
    commas [x] = [x]
    commas (x:xs) = x <> "," : commas xs
    commas [] = []

-- ** hs

hsBinaryRule :: InferConfig -> HsBinary -> Shake.Rules ()
hsBinaryRule infer binary = matchBuildDir (hsName binary) ?> \fn -> do
    let config = infer fn
    hs <- maybe (Util.errorIO $ "no main module for " ++ fn) pure
        (Map.lookup (FilePath.takeFileName fn) nameToMain)
    buildHs config (hsRtsFlags binary) (map (oDir config </>) (hsDeps binary))
        hs fn
    case hsGui binary of
        NoGui -> pure ()
        MakeBundle -> makeBundle False fn
        HasIcon -> makeBundle True fn

-- | Build a haskell binary.
buildHs :: Config -> [Flag] -> [FilePath] -> FilePath -> FilePath
    -> Shake.Action ()
buildHs config rtsFlags libs hs fn = do
    -- Actually I only need it if this binary imports a module that uses
    -- hsconfig.h, but it's cheap to generate so lets always do it.
    need [hsconfigPath config]
    srcs <- HsDeps.transitiveImportsOf generatedSrc (cppFlags config) hs
    generatedCcs <- concat <$> mapM hsToGeneratedCc srcs
    let ccs = List.nub $ generatedCcs
            ++ concat [Map.findWithDefault [] src hsToCc | src <- srcs]
        objs = List.nub (map (srcToObj config) (ccs ++ srcs)) ++ libs
    logDeps config "build" fn objs
    Util.cmdline $ linkHs config rtsFlags fn hs objs

data BundleType = APPL | BNDL
    deriving (Show)

makeBundle :: Bool -> FilePath -> Shake.Action ()
makeBundle = makeBundle_ True APPL

makeBundle_ :: Bool -> BundleType -> Bool -> FilePath -> Shake.Action ()
makeBundle_ makeWrapper bundleType hasIcon binary = case Util.platform of
    Util.Mac -> do
        let icon = build </> nameExt binary "icns"
        when hasIcon $ need [icon]
        Util.system "tools/make_bundle.py" $
            ["--icon=" <> icon | hasIcon] ++
            ["--make-wrapper" | makeWrapper] ++
            [ "--type=" <> show bundleType
            , binary
            ]
    _ -> pure ()

-- * tests and profiles

-- | Generate RunTests.hs and compile it.
testRules :: Config -> Shake.Rules ()
testRules config = do
    runTests ++ "*.hs" %> generateTestHs runTests "_test"
    runTestsBinary runTests ?> \fn -> do
        -- The UI tests use fltk.a.  It would be nicer to have it
        -- automatically added when any .o that uses it is linked in.
        buildHs config defaultRtsFlags [oDir config </> "fltk/fltk.a"]
            (fn ++ ".hs") fn
        -- A stale .tix file from a previous compile will cause any binary to
        -- instantly crash, and there's no way to turn off .tix generation.
        Util.system "rm" ["-f", FilePath.takeFileName fn ++ ".tix"]

profileRules :: Config -> Shake.Rules ()
profileRules config = do
    runProfile ++ "*.hs" %> generateTestHs runProfile "_profile"
    runTestsBinary runProfile ?> \fn ->
        buildHs config defaultRtsFlags [oDir config </> "fltk/fltk.a"]
            (fn ++ ".hs") fn

-- | Generate RunBench.hs and compile it.  This is in Opt mode, since
-- benchmarks should measure optimized code.
benchRules :: Config -> Shake.Rules ()
benchRules config = do
    runBench ++ "*.hs" %> generateTestHs runBench "_bench"
    runTestsBinary runBench ?> \fn ->
        buildHs config defaultRtsFlags [] (fn ++ ".hs") fn

-- | Match Run(Tests|Profile)(-A.B)?.hs
--
-- TODO This is hacky because I need to match the binary, but not the generated
-- output.  It's because this is the one place where the source file and
-- outputs live in the same directory.  It would be better to put the generated
-- source in build/generated or something as I do with hsc and chs.
runTestsBinary :: FilePath -> FilePath -> Bool
runTestsBinary prefix fn = prefix `List.isPrefixOf` fn
    && FilePath.takeExtension fn `notElem` [".hs", ".o", ".hi"]

-- | Generate build/(mode)/Run(Tests|Profile)(-A.B.Xyz)?.hs, given the runner
-- path without .hs.
generateTestHs :: FilePath -> FilePath -> FilePath -> Shake.Action ()
generateTestHs runner suffix fn = do
    -- build/test/RunTests-A.B.Xyz.hs -> A/B/Xyz_test.hs
    testName <- if fn == runner <> ".hs" then pure ""
        else liftIO $ dropPrefixError (runner <> "-")
            =<< dropSuffixError ".hs" fn
    tests <- if null testName
        then filter wantsTest <$> Util.findHs ('*' : suffix ++ ".hs") "."
        else pure [moduleToPath testName ++ suffix ++ ".hs"]
    let generate = modeToDir Opt </> "generate_run_tests"
    need $ generate : tests
    Util.system generate (fn : tests)

wantsTest :: FilePath -> Bool
wantsTest _hs = True

-- | Build build/(mode)/RunCriterion-A.B.C from A/B/C_criterion.hs
criterionRules :: Config -> Shake.Rules ()
criterionRules config = buildDir config </> "RunCriterion-*" %> \fn -> do
    let hs = runCriterionToSrc config fn
    need [hs]
    buildHs config defaultRtsFlags [] hs fn

-- | build/(mode)/RunCriterion-Derive.Derive -> Derive/Derive_criterion.hs
runCriterionToSrc :: Config -> FilePath -> FilePath
runCriterionToSrc config bin = moduleToPath name ++ criterionHsSuffix
    where
    -- build/(mode)/RunCriterion-Derive.Derive -> Derive.Derive
    name = drop 1 $ dropWhile (/='-') $ dropDir (buildDir config) bin

-- | Derive/Derive_criterion.hs -> build/(mode)/RunCriterion-Derive.Derive
srcToRunCriterion :: Config -> FilePath -> FilePath
srcToRunCriterion config src =
    case dropSuffix (pathToModule src) suffix of
        Just m -> buildDir config </> "RunCriterion-" <> m
        Nothing -> error $
            "srcToRunCriterion: expected " <> suffix <> " suffix: " <> show src
    where suffix = dropExtension criterionHsSuffix

-- | Find targets for all criterion benchmarks.
getCriterionTargets :: Config -> Shake.Action [FilePath]
getCriterionTargets config =
    map (srcToRunCriterion config) <$> Util.findHs ('*' : criterionHsSuffix) "."

-- * generated haskell

generateKorvais :: Shake.Rules ()
generateKorvais = generatedKorvais %> \_ -> do
    inputs <- Shake.getDirectoryFiles "" ["Solkattu/Score/*.hs"]
    let generate = modeToDir Opt </> "extract_korvais"
    need $ generate : inputs
    Util.system generate (generatedKorvais : inputs)

generatedKorvais :: FilePath
generatedKorvais = "Solkattu/All.hs"

-- * faust

faustDspDir :: FilePath
faustDspDir = "Synth/Faust/dsp"

faustSrcDir :: FilePath
faustSrcDir = build </> "faust"

faustCppDir :: FilePath
faustCppDir = build </> "faust-cpp"

faustRules :: Shake.Rules ()
faustRules = faustRule *> faustCppRule *> faustPatchRule *> faustAllRule

faustCppRule :: Shake.Rules ()
faustCppRule = faustCppDir </> "*.dsp" %> \output -> do
    -- build/faust-cpp/x.dsp -> Synth/Faust/dsp/x.dsp
    let input = faustDspDir </> FilePath.takeFileName output
    (includes, notFound) <- CcDeps.transitiveIncludesOf mempty [] input
    unless (null notFound) $
        Util.errorIO $ ".dsp includes not found: " <> unwords notFound
    need $ input : includes
    Util.cmdline
        ( "CPP"
        , output
        , ["cpphs", "--noline", "-O" <> output, input]
        )

-- | Faust doesn't generate a header, so its output goes in a .h, which is
-- included by the .cc from 'faustPatchRule'.
faustRule :: Shake.Rules ()
faustRule = faustSrcDir </> "*.h" %> \output -> do
    -- build/faust/x.h -> build/faust-cpp/x.dsp
    let input = faustCppDir </> nameExt output ".dsp"
    need [input]
    Util.cmdline $ faustCmdline input output
    Util.system "tools/clear_faust" [dspToName input]

faustCmdline :: FilePath -> FilePath -> Util.Cmdline
faustCmdline input output =
    ( "FAUST"
    , output
    , ["faust", input
      , "--class-name", "__faust_" <> dspToName input
      , "-lang", "c"
      , "-o", output
      ]
    )

-- | Wrap faust's output in a function to make a Patch, so it can be compiled
-- by itself, and 'faustAll' can refer to it.
faustPatchRule :: Shake.Rules ()
faustPatchRule = faustSrcDir </> "*.cc" %> \output -> do
    -- 'ccORule' will look for includes, so it has to exist by then.
    need [FilePath.replaceExtension output "h"]
    Shake.writeFileChanged output $
        Text.unpack $ faustPatch $ Text.pack $ FilePath.dropExtension $
            FilePath.takeFileName output

faustPatch :: Text -> Text
faustPatch name = Text.unlines $ concat
    -- For some reason faust assumes these are global.
    [ [ "#include <algorithm>"
      -- Even though it's a GCC pragma, clang seems to understand it too:
      -- https://clang.llvm.org/docs/UsersManual.html#pragma-gcc-diagnostic
      , "#pragma GCC diagnostic ignored \"-Wunused-variable\""
      , ""
      -- Faust's output uses MetaGlue and UIGlue from Patch.h.
      , "#include \"Synth/Faust/Patch.h\""
      , "#include " <> showt (name <> ".h")
      , ""
      , "const Patch *"
      , faustPatchFunction name <> "()"
      , "{"
      ]
    , map (indent<>) $ concat
      [ ["static const Patch *patch = new Patch("]
      , map (indent<>)
          [ showt name <> ","
          , "sizeof(" <> struct <> "),"
          , "getNumInputs" <> struct <> "(nullptr),"
          , "getNumOutputs" <> struct <> "(nullptr),"
          -- The casts make it unsafe, but the function takes some dsp
          -- struct, while Patch.h declares it as State *.
          , "(Patch::Initialize) init" <> struct <> ","
          , "metadata" <> struct <> ","
          , "(Patch::UiMetadata) buildUserInterface" <> struct <> ","
          , "(Patch::Compute) compute" <> struct
          ]
      , [");", "return patch;"]
      ]
    , ["}"]
    ]
    where
    struct = "__faust_" <> name
    indent = "    "

faustPatchFunction :: Text -> Text
faustPatchFunction = ("faust_patch_"<>)

dspToName :: FilePath -> String
dspToName = FilePath.dropExtension . FilePath.takeFileName

-- | Synth/Faust/dsp/x.dsp -> build/faust/x.cc
dspToSrc :: FilePath -> FilePath
dspToSrc dsp = faustSrcDir </> nameExt dsp ".cc"

faustDsps :: Shake.Action [FilePath]
faustDsps = Shake.getDirectoryFiles "" [faustDspDir </> "*.dsp"]

-- | Like 'hsToCc', but for generated C++ whose names aren't known until the
-- build runs.
hsToGeneratedCc :: FilePath -> Shake.Action [FilePath]
hsToGeneratedCc = \case
    "Synth/Faust/PatchC.hs" -> map dspToSrc <$> faustDsps
    _ -> pure []

-- | This depends only on the patch names, so it only changes when a patch is
-- added or removed.
faustAllRule :: Shake.Rules ()
faustAllRule = generatedFaustAll %> \output -> do
    dsps <- faustDsps
    Shake.writeFileChanged output $ Text.unpack $ faustAll $
        map (Text.pack . dspToName) dsps

-- | This is in build instead of build/faust because that makes it simpler to
-- just say build/faust/*.cc is generated by 'faustPatchRule'.
generatedFaustAll :: FilePath
generatedFaustAll = build </> "faust_all.cc"

faustAll :: [Text] -> Text
faustAll names = Text.unlines $
    [ "#include \"Synth/Faust/Patch.h\""
    , ""
    ] ++ ["const Patch *" <> faustPatchFunction name <> "();" | name <- names]
    ++
    [ ""
    , "int"
    , "faust_all_patches(const Patch ***patches)"
    , "{"
    -- The patches are initialized on the first call, so they don't depend on
    -- static initialization order.
    , "    static const Patch *all[] ="
    , "        { " <> Lists.join "\n        , "
        [faustPatchFunction name <> "()" | name <- names]
    , "        };"
    , "    *patches = all;"
    , "    return " <> showt (length names) <> ";"
    , "}"
    ]

-- * markdown

markdownRule :: FilePath -> Shake.Rules ()
markdownRule linkifyBin = buildDocDir </> "*.md.html" %> \html -> do
    let doc = htmlToDoc html
    need [linkifyBin, doc]
    Util.system "tools/convert_doc" [doc, html] -- wrapper around pandoc

-- | build/doc/xyz.md.html -> doc/xyz.md
htmlToDoc :: FilePath -> FilePath
htmlToDoc = (docDir </>) . FilePath.takeFileName . FilePath.dropExtension

-- | doc/xyz.md -> build/doc/xyz.md.html
docToHtml :: FilePath -> FilePath
docToHtml = (buildDocDir </>) . FilePath.takeFileName . (++".html")

-- * hs

-- hsORule hsHiRule
hsOHiRule :: InferConfig -> Shake.Rules ()
hsOHiRule infer = matchHsObjHi &?> \fns -> do
    let Just obj = List.find (".hs.o" `List.isSuffixOf`) fns
    Shake.askOracle (Question () :: Question GhcQ)
    let config = infer obj
    isHsc <- liftIO $ Directory.doesFileExist (objToHsc config obj)
    isChs <- if isHsc then pure False else liftIO $
        Directory.doesFileExist (objToChs config obj)
    let hs  | isHsc = objToHscHs config obj
            | isChs = objToChsHs config obj
            | otherwise = objToSrc config obj
    imports <- HsDeps.importsOf generatedSrc (cppFlags config hs) hs
    -- TODO no config.h?  what about hsconfig.h?

    includes <- if Maybe.isJust (cppFlags config hs)
        then includesOf "hsOHiRule" config [] hs else pure []
    let his = map (objToHi . srcToObj config) imports
    -- I depend on the .hi files instead of the .hs.o files.  GHC avoids
    -- updaing the timestamp on the .hi file if its .o didn't need to be
    -- recompiled, so hopefully this will avoid some work.
    logDeps config "*.hs.o *.hi" obj (hs : includes ++ his)
    Util.cmdline $ compileHs config hs

objToHsc :: Config -> FilePath -> FilePath
objToHsc config obj = objToSrc config obj ++ "c"

objToChs :: Config -> FilePath -> FilePath
objToChs config obj = FilePath.replaceExtension (objToSrc config obj) "chs"

-- | Generate both .hs.o and .hi from a .hs file.
matchHsObjHi :: FilePath -> Maybe [FilePath]
matchHsObjHi fn
    | any (`List.isSuffixOf` fn) [".hs.o", ".hi"]
            && "build/" `List.isPrefixOf` fn =
        if isMain then Just [suffixless ++ ".hs.o"]
            else Just [suffixless ++ ".hs.o", suffixless ++ ".hi"]
    | otherwise = Nothing
    where
    suffixless = dropExtension fn
    hs = suffixless ++ ".hs"
    -- Hack: main modules are sometimes called Main, so their .hi file doesn't
    -- have the same name as the module.  But no one should be importing them,
    -- so I don't need to track the .hi.
    isMain = Map.member hs nameToMain
        || runProfile `List.isPrefixOf` hs || runTests `List.isPrefixOf` hs
        || runBench `List.isPrefixOf` hs
        || criterionHsSuffix `List.isSuffixOf` hs

compileHs :: Config -> FilePath -> Util.Cmdline
compileHs config hs =
    ( "GHC " <> show (buildMode config)
    , hs
    -- color=always since I'll be reading the output via pipe.
    , ghcBinary : "-c" : "-fdiagnostics-color=always" : concat
        [ ghcFlags config, hcFlags (configFlags config)
        , packageFlags (configFlags config) (Just hs)
        , mainIs
        , [hs, "-o", srcToObj config hs]
        ]
    )
    where
    mainIs
        | hs `elem` Map.elems nameToMain
                || criterionHsSuffix `List.isSuffixOf` hs =
            ["-main-is", pathToModule hs]
        | otherwise = []

linkHs :: Config -> [Flag] -> FilePath -> FilePath -> [FilePath]
    -> Util.Cmdline
linkHs config rtsFlags output hs objs =
    ( "LD-HS"
    , output
    , ghcBinary : concat
        [ midiLd flags
        , hLinkFlags flags
        , ["-with-rtsopts=" <> unwords rtsFlags | not (null rtsFlags)]
        , ["-lstdc++"]
        , packageFlags flags (Just hs)
        , objs
        -- Libs have to go last, or traditional unix ld can't see them.
        -- TODO: this means all binaries link fltk, not just who use it.
        -- In fact all the binaries link all the C libs.  I need the shakefile
        -- refactor to fix this.
        , ghcLdFlags $ concat
            [ C.libLink (_libfltk (cLibs config))
            , C.libLink libsamplerate
            , C.libLink (Config.rubberband localConfig)
            ]
        -- This goes last so the more specific library paths win.
        , map ("-L"<>) (Config.globalLibDirs localConfig)
        , ["-o", output]
        ]
    )
    where
    flags = configFlags config

-- TODO: add a writeIfChanged for these.  Not that it matters for builds, but
-- it seems silly to keep overwriting the file with the same contents.

-- | ghci has to be called with the same flags that the .o files were compiled
-- with or it won't load them.
writeGhciFlags :: (Mode -> Config) -> IO ()
writeGhciFlags modeConfig =
    forM_ (map modeConfig allModes) $ \config -> do
        Directory.createDirectoryIfMissing True (buildDir config)
        writeFile (buildDir config </> "ghci-flags") $
            unlines (ghciFlags config)

-- | Write the deps files, which are like cabal files but easier to parse.
-- Used by the nix build.
writeDeps :: FilePath -> [Package] -> IO ()
writeDeps fname = writeFile fname . unlines . List.sort

-- | Make links to large binary files I don't want to put into source control.
makeDataLinks :: IO ()
makeDataLinks = do
    Directory.createDirectoryIfMissing True buildDocDir
    run $ Posix.createSymbolicLink "../../../data/www" (buildDocDir </> "data")
    run $ Posix.createSymbolicLink "../../doc/img" (buildDocDir </> "img")
    pure ()
    where run = Exceptions.ignoreError IO.Error.isAlreadyExistsError

-- | Get the file-independent flags for a haskell compile.  This is disjunct
-- from 'hcFlags', which is the per-file compile-specific ones.
ghcFlags :: Config -> [Flag]
ghcFlags config = concat $
    [ "-outputdir", oDir config, "-osuf", ".hs.o"
    , "-fwrite-ide-info", "-hiedir", buildDir config </> "hie"
    , "-i" ++ List.intercalate ":" [oDir config, hscDir config, chsDir config]
    ] :
    [ ghcGlobalFlags
    , define (configFlags config)
    , cInclude (configFlags config)
    , ghcWarnings config
    ]

-- | Blend the delicate mix of flags needed to convince ghci to load .o files
-- that ghc just produced.
ghciFlags :: Config -> [Flag]
ghciFlags config = concat
    [ filter wanted $ hcFlags (configFlags config)
    , ghcFlags config
    -- Without this, GHC API won't load compiled modules.
    -- See https://ghc.haskell.org/trac/ghc/ticket/13604
    , if | version <= (8, 0, 2) -> []
         -- This is unpleasant, but better than having a broken REPL.
         | version < (8, 4, 1) -> error
            "ghc 8.2 doesn't support the flags needed to make the REPL work,\
            \ use 8.0 or 8.4, see doc/INSTALL.md for details"
         | otherwise -> ["-fignore-optim-changes", "-fignore-hpc-changes"]
    , packageFlags (configFlags config) Nothing
    ]
    where
    version = ghcVersion config
    wanted flag = not $ or
        -- Otherwise GHC API warns "-O conflicts with --interactive; -O ignored"
        [ "-O" `List.isPrefixOf` flag
        -- Otherwise ghci warns "Hpc can't be used with byte-code interpreter."
        , flag == "-fhpc"
        ]

-- * cc

cBinaryRule :: InferConfig -> C.Binary Config -> Shake.Rules ()
cBinaryRule infer binary = matchBuildDir (C.binName binary) ?> \fn -> do
    let config = infer fn
    let objs = ccDeps config binary
    need objs
    let flags = concat
            [ C.binCompileFlags binary config
            , map ("-F"<>) (Config.extraFrameworkPaths localConfig)
            , C.binLinkFlags binary config
            -- After binLinkFlags, so the per-library -Ls win.  Otherwise a
            -- -L here can shadow them, e.g. homebrew also has a libfltk.
            , cLibDirs (configFlags config)
            ]
    Util.cmdline $ linkCc flags fn objs
    C.binPostproc binary fn

ccORule :: InferConfig -> Shake.Rules ()
ccORule infer = matchObj "**/*.cc.o" ?> \obj -> do
    Shake.askOracle (Question () :: Question FltkQ)
    let config = infer obj
    let cc = objToSrc config obj
    -- The contents of 'fltkDeps' won't be in CcBinaries, so they use only the
    -- global flags.  This is a hack that only works because I only have
    -- one C++ library.  If I ever have another one I'll need a CcLibrary
    -- target.
    let flags = Maybe.fromMaybe (C.libCompile (_libfltk (cLibs config))) $
            findFlags config obj
        localIncludes = filter ("-I" `List.isPrefixOf`) flags
    includes <- includesOf "ccORule" config localIncludes cc
    logDeps config "*.cc.o" obj (cc:includes)
    Util.cmdline $ compileCc config flags cc obj

-- | Find which 'C.Binary' has the obj file in its 'C.binObjs' and get its
-- 'C.binCompileFlags'.  This assumes that each obj file only occurs in one
-- 'C.Binary'.  Another way to do this would be to create explicit rules for
-- each Mode for each source file, but I wonder if that would add to startup
-- overhead.
findFlags :: Config -> FilePath -> Maybe [Flag]
findFlags config obj =
    ($ config) . C.binCompileFlags <$> List.find find ccBinaries
    where find binary = obj `elem` ccDeps config binary

compileCc :: Config -> [Flag] -> FilePath -> FilePath -> Util.Cmdline
compileCc config flags cc obj =
    ( "C++ " <> show (buildMode config)
    , obj
    , concat
        -- color=always since I'll be reading the output via pipe.
        -- This is the gcc flag, but clang understands it too.
        [ ["c++", "-c", "-fdiagnostics-color=always"]
        , globalCcFlags (configFlags config)
        , flags
        , ["-o", obj, cc]
        ]
    )

linkCc :: [Flag] -> FilePath -> [FilePath] -> Util.Cmdline
linkCc flags binary objs =
    ( "LD-CC"
    , binary
    , "c++" : objs ++ flags ++ ["-o", binary]
    )

-- * hsc

hsc2hsRule :: Config -> Shake.Rules ()
hsc2hsRule config = hscDir config </> "**/*.hs" %> \hs -> do
    let hsc = hsToHsc (hscDir config) hs
    includes <- includesOf "hsc2hsRule" config [] hsc
    logDeps config "*.hsc" hs (hsc : includes)
    Util.cmdline $ hsc2hs config hs hsc

hsc2hs :: Config -> FilePath -> FilePath -> Util.Cmdline
hsc2hs config hs hsc =
    ( "hsc2hs"
    , hs
    , concat
        [ ["hsc2hs", "-I" ++ ghcLib config </> "include"]
        -- Otherwise g++ complains about the offsetof macro hsc2hs uses.
        , words "-c c++ --cflag" ++ [stdCpp]
        -- hsc2hs comes from nix, so it does the nix magic, so
        -- cIncludeUnwrapped is not necessary.
        , cInclude flags ++ C.libCompile (_libfltk (cLibs config))
        , define flags
        , [hsc, "-o", hs]
        ]
    )
    where flags = configFlags config

-- * c2hs

chsRule :: Config -> Shake.Rules ()
chsRule config = chsDir config </> "**/*.hs" %> \hs -> do
    -- TODO also produces .chi, .chs.h
    let chs = hsToChs (chsDir config) hs
    includes <- includesOf "chsRule" config [] chs
    logDeps config "*.chs" hs (chs : includes)
    includeFlags <- liftIO $ cIncludeUnwrapped (configFlags config)
    Util.cmdline $ c2hs config includeFlags hs chs

c2hs :: Config -> [Flag] -> FilePath -> FilePath -> Util.Cmdline
c2hs config includeFlags hs chs =
    ( "c2hs"
    , hs
    , concat
        [ ["c2hs"]
        , map ("--cppopts="<>) $
            filter (`notElem` platformDefines) (define flags)
          ++ includeFlags
        , [ "--output-dir=" <> chsDir config
          , chs
          ]
        ]
    )
    where flags = configFlags config

-- * util

-- |
-- A/B.{hs,hsc,chs} -> build/debug/obj/A/B.hs.o
-- A/B.cc -> build/debug/obj/A/B.cc.o
-- build/A/B.hs -> build/A/B.hs.o
-- build/{hsc,chs}/Ui/Key.hs -> build/debug/obj/Ui/Key.hs.o
--
-- Generated .hs files are already in build/ so they shouldn't have build/etc.
-- prepended.  Unless they were .hsc or .chs generated files.
srcToObj :: Config -> FilePath -> FilePath
srcToObj config fn = addDir $ if
    | ext `elem` [".hsc", ".chs"] -> FilePath.replaceExtension fn "hs.o"
    | ext `elem` [".hs", ".cc"] -> FilePath.addExtension fn "o"
    | otherwise -> error $ "unknown src extension: " ++ show fn
    where
    ext = FilePath.takeExtension fn
    addDir
        | hscDir config `List.isPrefixOf` fn =
            (oDir config </>) . dropDir (hscDir config)
        | chsDir config `List.isPrefixOf` fn =
            (oDir config </>) . dropDir (chsDir config)
        -- Generated C++ is compiled per mode, like other C++.
        | build `List.isPrefixOf` fn && ext == ".cc" = (oDir config </>)
        | build `List.isPrefixOf` fn = id
        | otherwise = (oDir config </>)

-- | build/debug/obj/A/B.$ext.o -> A/B.$ext
objToSrc :: Config -> FilePath -> FilePath
objToSrc config = FilePath.dropExtension . dropDir (oDir config)

-- | build/debug/obj/A/B.o -> build/hsc/A/B.hs
objToHscHs :: Config -> FilePath -> FilePath
objToHscHs config = (hscDir config </>) . objToSrc config

-- | build/debug/obj/A/B.o -> build/chs/A/B.hs
objToChsHs :: Config -> FilePath -> FilePath
objToChsHs config = (chsDir config </>) . objToSrc config

-- | build/hsc/A/B.hs -> A/B.hsc
hsToHsc :: FilePath -> FilePath -> FilePath
hsToHsc hscDir fn = dropDir hscDir $ FilePath.replaceExtension fn "hsc"

-- | A/B.hsc -> build/hsc/A/B.hs
hscToHs :: FilePath -> FilePath -> FilePath
hscToHs hscDir fn = (hscDir </>) $ FilePath.replaceExtension fn "hs"

-- | A/B.chs -> build/chs/A/B.hs
chsToHs :: FilePath -> FilePath -> FilePath
chsToHs chsDir fn = (chsDir </>) $ FilePath.replaceExtension fn "hs"

-- | build/chs/A/B.hs -> A/B.chs
hsToChs :: FilePath -> FilePath -> FilePath
hsToChs chsDir fn = dropDir chsDir $ FilePath.replaceExtension fn "chs"

objToHi :: FilePath -> FilePath
objToHi = (++".hi") . dropExtension

dropExtension :: FilePath -> FilePath
dropExtension fn
    | ".hs.o" `List.isSuffixOf` fn = take (length fn - 5) fn
    | otherwise = FilePath.dropExtension fn

dropDir :: FilePath -> FilePath -> FilePath
dropDir odir fn
    | dir `List.isPrefixOf` fn = drop (length dir) fn
    | otherwise = fn
    where dir = odir ++ "/"

strip :: String -> String
strip = reverse . dropWhile Char.isSpace . reverse . dropWhile Char.isSpace

-- | Foor/Bar.hs -> Foo.Bar
pathToModule :: FilePath -> String
pathToModule = map (\c -> if c == '/' then '.' else c) . FilePath.dropExtension

-- | Foo.Bar -> Foo/Bar
moduleToPath :: String -> FilePath
moduleToPath = map $ \c -> if c == '.' then '/' else c

logDeps :: Config -> String -> FilePath -> [FilePath] -> Shake.Action ()
logDeps config stage fn deps
    | null deps = pure ()
    | otherwise = do
        need deps
        Shake.putLoud $ ">>> " ++ stage ++ ": " ++ fn ++ " <- "
            ++ unwords (map (dropDir (oDir config)) deps)

includesOf :: String -> Config -> [Flag] -> FilePath -> Shake.Action [FilePath]
includesOf caller config moreIncludes fn = do
    let dirs =
            [dir | '-':'I':dir <- cInclude (configFlags config) ++ moreIncludes]
    (includes, notFound) <- hsconfig <$>
        CcDeps.transitiveIncludesOf (HsDeps._generatedHs generatedSrc) dirs fn
    unless (null notFound) $
        liftIO $ putStrLn $ caller
            ++ ": WARNING: c includes not found: " ++ show notFound
            ++ " (looked in " ++ unwords dirs ++ ")"
    pure includes
    where
    -- hsconfig.h is the only automatically generated header.  Because the
    -- #include line doesn't give the path (and can't, since each build dir
    -- has its own hsconfig.h), I have to special case it.
    hsconfig (includes, notFound)
        | hsconfigH `elem` notFound =
            (hsconfigPath config : includes, filter (/=hsconfigH) notFound)
        | otherwise = (includes, notFound)

dropPrefix :: String -> String -> Maybe String
dropPrefix pref str
    | pref `List.isPrefixOf` str = Just $ drop (length pref) str
    | otherwise = Nothing

dropPrefixError :: String -> String -> IO String
dropPrefixError pref str =
    maybe (Util.errorIO $ "didn't start with " <> show pref <> ": " <> show str)
        pure (dropPrefix pref str)

dropSuffix :: String -> String -> Maybe String
dropSuffix str suf
    | suf `List.isSuffixOf` str =
        Just $ reverse $ drop (length suf) (reverse str)
    | otherwise = Nothing

dropSuffixError :: String -> String -> IO String
dropSuffixError str suf =
    maybe (Util.errorIO $ "didn't end with " <> show suf <> ": " <> show str)
        pure (dropSuffix suf str)

nameExt :: FilePath -> String -> FilePath
nameExt fn = FilePath.replaceExtension (FilePath.takeFileName fn)

showt :: Show a => a -> Text
showt = Text.pack . show

-- NOTE [no-package] I don't have a way to declare packages and their
-- dependencies.  I just sort of ad-hoc it by giving most dependencies to
-- everyone, but it's a problem for haddock and tests, which are global.
-- A real generalized reusable package system is complicated, so for the
-- moment I hack it by filtering based on directory prefix.
