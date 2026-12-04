{
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs = { nixpkgs, flake-utils, ... }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hp = pkgs.haskellPackages;
      in {
        devShells.default = hp.shellFor {
          packages = p: [ (p.callCabal2nix "advent-of-code-2026" ./. { }) ];
          buildInputs = [ pkgs.zlib ];
          nativeBuildInputs = [ hp.cabal-install hp.haskell-language-server ];
        };
      });
}
