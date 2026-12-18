{ inputs, system }:
let
  pkgs = import inputs.nixpkgs {
    inherit system;
    config = inputs.haskell-nix.config // {
      # Upstream 1.36.0.0 Cabal lacks license metadata; LICENSE is Apache-2.0.
      allowUnfreePredicate = pkg: builtins.elem (inputs.nixpkgs.lib.getName pkg) [
        "prettyprinter-configurable-lib-prettyprinter-configurable"
      ];
    };
    overlays = [
      inputs.iohk-nix.overlays.crypto
      inputs.iohk-nix.overlays.cardano-lib
      inputs.haskell-nix.overlay
      inputs.iohk-nix.overlays.haskell-nix-crypto
      inputs.iohk-nix.overlays.haskell-nix-extra
    ];
  };
  project = pkgs.haskell-nix.cabalProject' ({ ... }: {
    name = "coxy-plutus-nix";
    compiler-nix-name = "ghc967";
    src = pkgs.lib.cleanSource ../.;
    inputMap = { "https://chap.intersectmbo.org/" = inputs.CHaP; };
  });
in project.shellFor {
  name = "coxy-plutus-nix-ghc967";
  buildInputs = [
    (project.tool "cabal" "latest")
    pkgs.pkg-config pkgs.zlib pkgs.git pkgs.curl pkgs.cacert pkgs.bash pkgs.which
  ];
  withHoogle = false;
  shellHook = ''
    echo "Coxy multi-contract lab (expected GHC 9.6.7)"
    ghc --version
    cabal --version
  '';
}
