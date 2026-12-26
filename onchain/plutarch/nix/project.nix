{ inputs, pkgs, lib }:

let
  cabalProject = pkgs.haskell-nix.cabalProject' (

    { config, pkgs, ... }:

    {
      name = "midgard-plutarch";

      compiler-nix-name = lib.mkDefault "ghc966";

      src = lib.cleanSource ../.;

      flake.variants = {
        ghc966 = { }; # Alias for the default variant
      };

      inputMap = { "https://chap.intersectmbo.org/" = inputs.CHaP; };

      cabalProjectLocal = ''
        package midgard-plutarch
          ghc-options: -Werror
      '';
      modules = [{
        packages = { };
      }];
    }
  );

in

cabalProject
