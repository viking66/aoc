{
  description = "Advent of Code Haskell framework";

  inputs = {
    nixpkgs.url     = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          overlays = [ self.overlays.default ];
        };
      in {
        packages = {
          default   = pkgs.myHsPkgs.aoc-cli;
          aoc-cli   = pkgs.myHsPkgs.aoc-cli;
          aoc-core  = pkgs.myHsPkgs.aoc-core;
          aoc-y2025 = pkgs.myHsPkgs.aoc-y2025;
        };

        devShells.default = pkgs.myHsPkgs.shellFor {
          packages = hpkgs: [
            hpkgs.aoc-cli
            hpkgs.aoc-y2025
            hpkgs.aoc-core
          ];

          nativeBuildInputs = [
            pkgs.myHsPkgs.haskell-language-server
            pkgs.myHsPkgs.cabal-install
            pkgs.myHsPkgs.fourmolu
            pkgs.myHsPkgs.hlint
            pkgs.myHsPkgs.stan
            pkgs.myHsPkgs.weeder
            pkgs.ghciwatch
            pkgs.zlib
            pkgs.zlib.dev
          ];

          withHoogle = true;
        };
      }
    ) // {
      overlays.default = self: super: {
        myHsPkgs = self.haskell.packages.ghc912.override (old: {
          overrides =
            let
              hlib = self.haskell.lib.compose;
            in
            self.lib.composeManyExtensions [
              (hlib.packageSourceOverrides {
                aoc-core  = ./aoc-core;
                aoc-y2025 = ./aoc-y2025;
                aoc-cli   = ./aoc-cli;
              })
            ];
        });
      };
    };
}
