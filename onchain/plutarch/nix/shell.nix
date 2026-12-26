{ inputs, pkgs, lib, project, utils, ghc, system, minimal ? false }:

let

  allTools = {
    "ghc966".cabal = project.projectVariants.ghc966.tool "cabal" "latest";
    "ghc966".cabal-fmt = project.projectVariants.ghc966.tool "cabal-fmt" "latest";
    "ghc966".haskell-language-server = project.projectVariants.ghc966.tool "haskell-language-server" "latest";
    "ghc966".fourmolu = project.projectVariants.ghc966.tool "fourmolu" "latest";
  };

  tools = allTools.${ghc};

  preCommitCheck = inputs.pre-commit-hooks.lib.${pkgs.system}.run {

    src = lib.cleanSource ../.;

    hooks = {
      nixpkgs-fmt = {
        enable = true;
        package = pkgs.nixpkgs-fmt;
      };
      cabal-fmt = {
        enable = true;
        package = tools.cabal-fmt;
      };
      # `./format` is the formatting entry point for this package and passes a
      # bespoke fourmolu configuration. Enabling the hook without first running
      # `./format` over the tree rewrites every source file.
      fourmolu = {
        enable = false;
        package = tools.fourmolu;
        args = [ ];
      };
      shellcheck = {
        enable = false;
        package = pkgs.shellcheck;
      };
    };
  };

  ciPkgs = [
    tools.cabal
    pkgs.bzip2
    pkgs.gawk
    pkgs.zlib
    pkgs.cacert
    pkgs.curl
    pkgs.bash
    pkgs.git
    pkgs.which
  ];

  devPkgs = [
    tools.haskell-language-server
    tools.fourmolu
    tools.cabal-fmt
    pkgs.ghcid
    pkgs.shellcheck
    pkgs.nixpkgs-fmt
    pkgs.github-cli
  ];

  shell = project.shellFor {
    name = "midgard-plutarch-${project.args.compiler-nix-name}${lib.optionalString minimal "-ci"}";

    buildInputs = ciPkgs ++ lib.optionals (!minimal) devPkgs;

    withHoogle = !minimal;

    shellHook = lib.optionalString (!minimal) ''
      ${preCommitCheck.shellHook}
      export PS1="\n\[\033[1;32m\][nix-shell:\w]\$\[\033[0m\] "
    '';
  };

in

shell
