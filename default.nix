# See TODO nix: for current status.
# Run tools/cachix-push to update the cache.

# Examples:
# nix-shell --attr buildEnv --run '$setup'
# or tools/nix-enter
# nix build -L -f default.nix buildEnv
#
# nix-instantiate default.nix -A ghc.aeson

# Building lilypond drags in all of texlive.  It's also marked broken on
# darwin for 19.09.
{ withLilypond ? false
, withEkg ? false # ekg is really heavy
, withDocs ? true # deps to build documentation
, withDevelopment ? false # include some binaries that I use during development

, useSystemCc ? false # if false use the nixpkgs c++ compiler

, isCi ? false
}:

let
  ghcVersion = "ghc912";

  nixpkgs = import nix/nixpkgs.nix { inherit config; };
  nixpkgs-orig = import nix/nixpkgs.nix {};
  # Some things must use system versions, not my pinned versions.
  # However in CI, there is no system, or rather it's whatever version of
  # nixpkgs the github action uses, and I don't want to be broken by that.
  nixpkgs-sys = if isCi then nixpkgs else import <nixpkgs> {};
  inherit (nixpkgs) lib;

  ghc = nixpkgs.haskell.packages.${ghcVersion};

  # This should just hit the nixos cache.  The benefit is that it won't reuse
  # my pinned library versions, so I don't have to make sure they're
  # compatible.  The drawback is that it won't use my pinned library versions,
  # so lots of more downloading.
  haskellBinary = name: nixpkgs-orig.haskellPackages.${name};
  # Minimal compile just for build-time binary deps.
  sharedHaskellBinary = name: with nixpkgs.haskell.lib;
    dontCheck (disableLibraryProfiling
      (disableExecutableProfiling ghc."${name}"));

  config = {
    # For nixpkgs.mkl, for mesh2faust.
    allowUnfree = true;
    packageOverrides = pkgs: {
      haskell = pkgs.haskell // {
        packages = pkgs.haskell.packages // {
          "${ghcVersion}" = pkgs.haskell.packages.${ghcVersion}.override {
            overrides = import nix/hackage.nix { inherit pkgs; };
          };
        };
      };
    };
    # Not working for some reason.
    # overlays = [overlay];
  };

  # # TODO: not used, couldn't get it to work
  # _overlay = final: prev:
  #   let
  #     inherit (final) pkgs;
  #     # pkgs = self.pkgs;
  #     hsPkgs = prev.haskell.packages.${ghcVersion}.override {
  #       overrides = self: super: {
  #         Diff = pkgs.haskell.lib.dontCheck (
  #           self.callHackage "Diff" "0.4.0" {}
  #         );
  #       };
  #     };
  #   in {
  #     haskell = prev.haskell // {
  #       packages = prev.haskell.packages // {
  #         "${ghcVersion}" = hsPkgs;
  #       };
  #     };
  #   };

  # util
  guard = bool: list: if bool then list else [];
  split = sep: str:
    builtins.filter builtins.isString (builtins.split sep str);
  lines = str: builtins.filter (s: s != "") (split "\n" str);
  readLines = fn: lines (builtins.readFile fn);

  hsBool = b: if b then "True" else "False";

  inherit (nixpkgs.stdenv.hostPlatform) isDarwin isLinux;
  localPkgs = import nix/localPkgs.nix {
    inherit nixpkgs nixpkgs-sys;
    system = builtins.currentSystem;
  };
in rec {
  # Put some things in here for convenience from `nix repl default.nix`.
  inherit nixpkgs ghc;
  inherit nixpkgs-orig;
  inherit nixpkgs-sys;

  fltk = nixpkgs.fltk_1_4-minimal;
  # TODO I did some faffing to try to get the same libjack2 as the system, see
  # localPkgs.  Maybe it's still needed, maybe not.
  libjack2 = nixpkgs.libjack2;

  inherit (localPkgs) libsamplerate rubberband;

  hackageGhc =
    let wantPkg = pkg:
        # nix gets the "ghc" package confused with the compiler.
        pkg != "ghc" ;
    in ghc.ghcWithPackages (pkgs: map (pkg: pkgs."${pkg}") (
      builtins.filter wantPkg (builtins.concatLists [
        (readLines doc/cabal/nix-packages)
        (guard withEkg ["ekg"])
      ])
    ));

  midiDeps = if isLinux then [
    libjack2
  ] else if isDarwin then (with nixpkgs.darwin.apple_sdk.frameworks; [
    Cocoa
    CoreAudio
    CoreFoundation
    CoreMIDI
  ]) else abort "not linux or darwin, don't know how to do midi";

  # You always need these deps.
  basicDeps = [
    # fltk has to be in basicDeps, so it gets in buildEnv buildInputs, so the
    # magic nix hook puts it in NIX_LDFLAGS, so the magic nix gcc wrapper puts
    # the -L flag on.
    fltk
    hackageGhc
    (sharedHaskellBinary "cpphs")
    # Many scripts are in zsh, I can't be bothered to put ""s everywhere.
    nixpkgs.zsh
  ] ++ midiDeps ++ guard isCi [
    nixpkgs.coreutils # at least one test uses cat
  ] ++ guard (!useSystemCc) [
    nixpkgs.stdenv.cc
  ];

  fontDeps = with nixpkgs; [
    # I don't really use these, but there they are in case I do someday.
    # noto-fonts
    openlilylib-fonts.bravura
  ];

  # Dependencies to actually use karya.  CI can omit them.
  interactiveDeps = fontDeps ++ [
    nixpkgs.git
  ];

  developmentDeps = [
    # (sharedHaskellBinary "cabal-install") # needed for nix/c2n
    # These haskell binaries will pull in a whole new ghc compiler because of
    # the nixpkgs bug with dynamic linking.
    (haskellBinary "fast-tags")
    # (haskellBinary "weeder")
    (haskellBinary "profiterole")
    (haskellBinary "ghc-prof-flamegraph")
    (haskellBinary "hp2html")
    nixpkgs.ripgrep
  ];

  # vim = nixpkgs.vim-full.override {
  #   features = "normal";
  #   guiSupport = false;
  #   pythonSupport = true;
  #   rubySupport = false;
  #   cscopeSupport = false;
  #   netbeansSupport = false;
  #   ftNixSupport = false;
  #   ximSupport = true;
  # };

  docDeps = [
    nixpkgs-orig.pandoc
  ];

  imDeps = [
    nixpkgs.faust
    libsamplerate
    nixpkgs.libsndfile
    nixpkgs.flac.dev nixpkgs.flac # libflac 1.3.3
    rubberband
    # This is a build dep, not a library dep.
    ghc.c2hs
  ] ++ guard isLinux [
    # TODO for some reason the nixpkgs ?? depends on fftw, but doesn't put it
    # in nix-support/propagated-build-inputs, which means the insane nixpkgs
    # hooks magic doesn't get it into NIX_LDFLAGS, which means the gcc wrapper
    # doesn't get the -L flag for it.  See NOTE [nix-ldflags]
    # nixpkgs.fftw
  ];

  mod_to_sexpr = nixpkgs.callPackage nix/mod_to_sexpr.nix {};

  #### aggregate deps

  deps = builtins.concatLists [
    basicDeps
    imDeps
    (guard (!isCi) interactiveDeps)
    (guard withDevelopment developmentDeps)
    (guard withDocs docDeps)
    (guard withLilypond [nixpkgs.lilypond])
  ];

  generatedByNix = "-- Generated by nix, delete or this will be overwritten!";
  # Make a nix-shell that can run `mkmk` and `mk`.
  shakeConfig =
    let
      extraFrameworkPaths = if isDarwin then ''
        -- nixpkgs bug on darwin: https://github.com/NixOS/nixpkgs/issues/24237
        -- I previously used /System/Library/Frameworks, but it stopped working.
        , extraFrameworkPaths =
          ["${nixpkgs.darwin.cf-private}/Library/Frameworks"]
        ''
        else "";
    in nixpkgs.writeText "ShakeConfig.hs" ''
      ${generatedByNix}
      {-# OPTIONS_GHC -Wno-unused-imports #-}
      module Local.ShakeConfig where
      import qualified Shake.C as C
      import Shake.Config

      localConfig = defaultConfig
          { useCabalV2 = False -- we're using nix, not cabal
          , enableEkg = ${hsBool withEkg}
          -- Link by path, because -lsamplerate can find the official one, via
          -- the -L flags that ghc adds for haskell packages.
          , libsamplerate = C.ExternalLibrary
              { C.libLink = ["${libsamplerate}/lib/libsamplerate.a"]
              , C.libCompile = ["-I${libsamplerate}/include"]
              }
          ${extraFrameworkPaths}
          }
    '';

  buildEnv = nixpkgs.stdenv.mkDerivation {
    name = "buildEnv";
    builder = "${nixpkgs.bash}/bin/bash";

    # TODO I use this with nix-shell, which doesn't run the build, so this is a
    # placeholder that just keeps the deps as GC roots.  In the future this
    # could do a `mkmk && mk typecheck` or something, and run in CI.  It can't
    # do that because it doesn't have any of the srcs.  I'm not sure the best
    # way to get those, perhaps a builtins.filterSource on ./. for *.hs, and
    # then link those into the build dir?  This would make a non-incremental CI
    # though, which would be really inefficient, or maybe I can just cache the
    # build directory, and have shake use fingerprints instead of mtime.
    args = ["-eu" (builtins.toFile "buildEnv-builder.sh" ''
      $coreutils/bin/mkdir -p $out/nix-support
      echo "$buildInputs" >$out/nix-support/deps
    '')];
    # srcs = ... TODO
    coreutils = nixpkgs.coreutils;

    # These wind up in PATH in nix-shell, since it runs $stdenv/setup.
    buildInputs = deps;

    # The ghc generated by nix doesn't need this, but GHC API as run by seq
    # does.
    GHC_PACKAGE_PATH =
      "${hackageGhc}/lib/ghc-${hackageGhc.version}/lib/package.conf.d";

    # tools/nix-enter will run this.
    shellHook = nixpkgs.writeScript "setup.sh" ''
      # Don't replace an explicit config.
      cfg=Local/ShakeConfig.hs
      if [[ ! -e $cfg || "$(head -1 $cfg)" = "${generatedByNix}" ]]; then
        if ! cmp --silent ${shakeConfig} $cfg; then
          echo Adding generated $cfg
          # I do cp instead of link so that shake, which uses mtimes, will
          # notice that it changes.  Shake shouldn't use mtimes, but
          # unfortunately ghci uses mtimes, so I have to configure shake to do
          # that too.
          cp -f ${shakeConfig} $cfg
        fi
      else
        echo "not replacing since not generated by nix: $cfg"
      fi
    '';
  };
}

# NOTE [nix-ldflags]
#
# $stdenv/setup is supposed to collect -L flags for depended-on libraries and
# stuff them into $NIX_LDFLAGS.  If you use the nixpkgs "wrapped" gcc, it will
# then inject that into its commandline.  How this works (I think):
#
# . nix-support/setup-hook is run for all deps.  gcc-wrapper has one that
# adds a ccWrapper_addCVars function to the set of "env hooks".
# binutil-wrapper adds bintoolsWrapper_addLDVars.
# . Each input, if it has nix-support/propagated-build-inputs, chases down
# all transitive deps, and runs all the hooks on them.
# . bintoolsWrapper_addLDVars just looks for a `lib` subdir and stuffs it in
# NIX_LDFLAGS.
# . Wrapped gcc sees that etc.
#
# There is apparently some other magic that puts things in
# propagated-build-inputs, and it sometimes doesn't work.
