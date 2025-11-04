{
  description = "rt-vibe: A ray tracer implemented purely by vibe coding";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};

        haskellPackages = pkgs.haskellPackages;

        # Build tools and dependencies
        buildInputs = with haskellPackages; [
          ghc
          cabal-install
          haskell-language-server
          ghcid
          hlint
          ormolu
        ];

        # Additional development tools
        nativeBuildInputs = with pkgs; [
          zlib
        ];

      in
      {
        devShells.default = pkgs.mkShell {
          inherit buildInputs nativeBuildInputs;

          shellHook = ''
            echo "🎨 rt-vibe development environment"
            echo "GHC version: $(ghc --version)"
            echo "Cabal version: $(cabal --version | head -n 1)"
            echo ""
            echo "Available commands:"
            echo "  cabal build       - Build the project"
            echo "  cabal run         - Run the ray tracer"
            echo "  cabal repl        - Start GHCi REPL"
            echo "  cabal test        - Run tests"
            echo "  ghcid             - Auto-rebuild on changes"
            echo "  haskell-language-server - LSP server"
          '';
        };

        packages.default = haskellPackages.callCabal2nix "rt-vibe" ./. { };
      }
    );
}
