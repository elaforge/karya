{ mkDerivation, base, bytestring, containers, HUnit, lib, mtl
, pcre2
}:
mkDerivation {
  pname = "pcre-light";
  version = "0.5.0.0";
  sha256 = "05108d6aea2268c4279b87da65f86f40b843fa822964d4118aabe2c597afc681";
  libraryHaskellDepends = [ base bytestring ];
  librarySystemDepends = [ pcre2 ];
  testHaskellDepends = [ base bytestring containers HUnit mtl ];
  description = "Portable regex library for Perl 5 compatible regular expressions";
  license = lib.meta.getLicenseFromSpdxId "BSD-3-Clause";
}
