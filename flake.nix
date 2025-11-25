{
  description = "Advent of Code Haskell framework";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          config.allowUnfree = true;
        };

        # ⬅️ Pin to a specific GHC version, following your other flake's pattern
        # Change `ghc910` here if you want a different major version later.
        hp = pkgs.haskell.packages.ghc910;

        aoc-core = hp.callCabal2nix "aoc-core" ./aoc-core { };
        aoc-2025 = hp.callCabal2nix "aoc-2025" ./aoc-2025 { };
        aoc-cli  = hp.callCabal2nix "aoc-cli"  ./aoc-cli  { };
      in {
        packages = {
          default  = aoc-cli;
          aoc-core = aoc-core;
          aoc-2025 = aoc-2025;
          aoc-cli  = aoc-cli;
        };

        devShells.default = hp.shellFor {
          packages = p: [
            aoc-core
            aoc-2025
            aoc-cli
          ];

          nativeBuildInputs = [
            hp.ghc                    # ⬅️ GHC 9.10 from the pinned set
            hp.cabal-install
            hp.haskell-language-server
            hp.fourmolu
            hp.hlint
            hp.stan
            hp.weeder
            pkgs.ghciwatch
            pkgs.zlib
            pkgs.zlib.dev
          ];

          withHoogle = true;
        };
      });
}
