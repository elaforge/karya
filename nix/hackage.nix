# Fix haskell packages which are broken in nixpkgs.
{ pkgs }: new: old: {
  # nixpkgs dropped pcre1, but pcre-heavy does not support pcre-light-0.5,
  # which is the first one to use pcre2.
  pcre-light = pkgs.haskell.lib.markUnbroken (old.pcre-light.override {
    pcre = pkgs.stdenv.mkDerivation {
      pname = "pcre";
      version = "8.45";
      src = pkgs.fetchurl {
        url = "mirror://sourceforge/pcre/pcre/8.45/pcre-8.45.tar.bz2";
        hash = "sha256-Ta5v3NK7C7bDe1+Xwzwr6VTadDmFNpzdrDVG4yGL/7g=";
      };
      # Unicode properties implies utf8, which Util.Regex needs.
      configureFlags = ["--enable-unicode-properties" "--disable-cpp"];
    };
  });
}
