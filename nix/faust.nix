# nix build -L -f nix/faust.nix faust
{ nixpkgs ? import ./nixpkgs.nix {} }:
let
  stdenv = nixpkgs.stdenv;

  faustSrc = nixpkgs.fetchFromGitHub {
    owner = "grame-cncm";
    repo = "faust";
    rev = "fbd6e12c81832fed47606796dc9879b695adfa2f"; # 2019-11-18
    sha256 = "0r0jwlv3xrnv2anhpm4v13d56fh07vs7lvlikx46b4dkani13b0y";
  };

in {
  mesh2faust = stdenv.mkDerivation {
    name = "mesh2faust";
    src = faustSrc;
    preBuild = ''
      cd tools/physicalModeling/mesh2faust
      header=vega/Makefile-headers/Makefile-header
      rm -f $header
      cp ${if stdenv.isDarwin then ./vega-makefile-header.osx
        else ./vega-makefile-header.linux} $header
    '';
    # 'make install' copies to /usr/local/bin.
    installPhase = ''
      mkdir -p $out/bin
      cp src/mesh2faust $out/bin
    '';
    # The nixpkgs one makes segfaulting binaries.
    # arpack = nixpkgs.arpack;
    arpack = /usr/local/Cellar/arpack/3.7.0_3/libexec;
    mkl = nixpkgs.mkl;
    buildInputs = with nixpkgs; [
      zlib
    ] ++ (if stdenv.isDarwin then with nixpkgs.darwin.apple_sdk.frameworks; [
      Accelerate
      CoreGraphics
      CoreVideo
      Foundation
      GLUT
      OpenGL
    ] else with nixpkgs; [
      freeglut
      libGLU
      mesa
    ]);
  };
}
