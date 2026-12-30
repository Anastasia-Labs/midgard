{
  description = "Midgard";


  inputs = {
    # The compiler in nix/project.nix and this nixpkgs must be a pair that
    # haskell.nix's CI publishes to cache.iog.io; GHC 9.6.7 on 25.11 is one.
    # An unpublished pair compiles GHC from source, about 50 minutes in CI.
    nixpkgs.follows = "haskell-nix/nixpkgs-2511";

    hackage = {
      url = "github:input-output-hk/hackage.nix";
      flake = false;
    };

    CHaP = {
      url = "github:IntersectMBO/cardano-haskell-packages?ref=repo";
      flake = false;
    };

    haskell-nix = {
      # Pinned to sc-tools main's haskell.nix (required for typed-protocols >= 1.2
      # public sublibraries; older haskell.nix fails with "Dependency on
      # unbuildable package cborg" when configuring typed-protocols:stateful-cborg).
      url = "github:input-output-hk/haskell.nix/4c085ca207389ae2f2bfdc811afeebfcb326a399";
      inputs.hackage.follows = "hackage";
    };

    systems.url = "github:nix-systems/default";

    flake-utils = {
      url = "github:numtide/flake-utils";
      inputs.systems.follows = "systems";
    };

    iohk-nix = {
      url = "github:input-output-hk/iohk-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
  };

  outputs = inputs: inputs.flake-utils.lib.eachDefaultSystem (system:
    import ./nix/outputs.nix { inherit inputs system; }
  );

  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://cache.zw3rk.com"
      "https://sc-tools.cachix.org"
    ];
    extra-trusted-public-keys = [
      "cache.iog.io:WRJe6Seo/cztEAe2f1vTQw26eX+7A37tnps9jdUsgJA="
      "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
      "sc-tools.cachix.org-1:DY2+6v0HuMvoCt7wEqZTPqzZBcNk/Lexb72Vixz6n6I="
    ];
    allow-import-from-derivation = true;
  };

}
