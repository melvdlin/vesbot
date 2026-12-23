# default.nix
{ target   ? null     # pkgsCross name, e.g. "aarch64-multiplatform-musl"
, compiler ? null     # e.g. "ghc914"; null = the haskell.nix driver's default
}:

let
  name        = "ves-bot";   # cabal package (and executable) name
  target-name = if target == null then "native" else target;

  # Must be fetched with submodules: haskell.nix lives in pins/haskell-nix.
  nix-haskell = import (builtins.fetchGit {
    url = "https://github.com/reflex-frp/nix-haskell";
    rev = "13e0cff11e02815d9871599703f0d347472ca674";
    submodules = true;
  }) { };

  nh = nix-haskell ({
    src = ./.;
    clean-src-patterns = "*.nix";   # .gitignore filtering is on by default
  } // (if compiler == null then {} else { compiler.name = compiler; })
  # Cross builds run Template Haskell in a static interpreter, whose linker
  # can't load the thread-local symbols in libstdc++.a. text's simdutf flag
  # is what pulls that in, so turn it off.
  // (if target == null then {} else {
    haskell-nix.options.cabalProjectLocal = ''
      package text
        flags: -simdutf
    '';
  }));
  
  inherit (nh) pkgs;
  project = nh.haskell-nix.project;

  # Cross builds must target musl so libc is linked statically.
  p = if target == null then project
      else assert builtins.match ".*-musl" target != null; project.projectCross.${target};

  derivations = {
    exe    = p.hsPkgs.${name}.components.exes.${name};
    tests  = p.hsPkgs.${name}.components.tests;   # build test executables only
    checks = p.hsPkgs.${name}.checks;             # build and run them
  };
in
# The executable under a per-target subfolder: result/<target>/<name>
# (a symlink into exe). exe, tests and checks stay reachable: -A exe, -A checks, ...
pkgs.linkFarm "${name}-${target-name}" [
  { name = "${target-name}/${name}"; path = "${derivations.exe}/bin/${name}"; }
] // derivations
