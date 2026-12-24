let
  # https://channels.nixos.org/
  # Navigate to a subdir, get git-revision
  # Enter a bogus sha256, nix-instantiate --attr buildEnv, fix sha

  my-poison = {
    version = "26.11";
    commit = "1fbe61b5b2777efca71359c92e61e1a638760997";
    sha256 = "sha256-vJFigjmXHH8iHNqF5rExgZeRZktXNgyxaGLo+jFnY28=";
  };

  fetch = ver: builtins.fetchTarball {
    name = "nixpkgs-${ver.version}";
    url = "https://github.com/nixos/nixpkgs/archive/${ver.commit}.tar.gz";
    inherit (ver) sha256;
  };

in import (fetch my-poison)
