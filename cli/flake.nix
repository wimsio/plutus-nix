{
  description = "Coxy Plutus multi-contract migration lab - GHC 9.6.7 / Plutus 1.72.0.0";
  # Input names and follows match the pinned official Plinth template lock.
  inputs = {
    haskell-nix = {
      url = "github:input-output-hk/haskell.nix";
      inputs.hackage.follows = "hackage";
    };
    nixpkgs.follows = "haskell-nix/nixpkgs";
    hackage = { url = "github:input-output-hk/hackage.nix"; flake = false; };
    CHaP = { url = "github:IntersectMBO/cardano-haskell-packages?ref=repo"; flake = false; };
    iohk-nix = {
      url = "github:input-output-hk/iohk-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    flake-utils.url = "github:numtide/flake-utils";
  };
  outputs = inputs: inputs.flake-utils.lib.eachDefaultSystem (system:
    let shell = import ./nix/shell.nix { inherit inputs system; };
    in { devShells.default = shell; devShells.ghc96 = shell; });
  nixConfig = {
    extra-substituters = [ "https://cache.iog.io" "https://cache.zw3rk.com" ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
    ];
    allow-import-from-derivation = true;
  };
}
