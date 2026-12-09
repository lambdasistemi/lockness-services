{
  description = "Sizing of the version-one Lockness ledger provider";

  nixConfig = {
    extra-substituters = [ "https://cache.iog.io" ];
    extra-trusted-public-keys =
      [ "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ=" ];
  };

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/117cc7f94e8072499b0a7aa4c52084fa4e11cc9b";

    # The Haskell toolchain, at the revisions the chain-following engine builds with.
    haskellNix = {
      url = "github:input-output-hk/haskell.nix/8b447d7f57d62fab9249f79bb916bc891e29b9d0";
      inputs.hackage.follows = "hackageNix";
    };
    hackageNix = {
      url = "github:input-output-hk/hackage.nix/b6b4aa4bd699f743238da45c7f43da5a26a822f7";
      flake = false;
    };
    haskellNixpkgs.follows = "haskellNix/nixpkgs-unstable";
    iohkNix = {
      url = "github:input-output-hk/iohk-nix/f444d972c301ddd9f23eac4325ffcc8b5766eee9";
      inputs.nixpkgs.follows = "haskellNixpkgs";
    };
    CHaP = {
      url = "github:intersectmbo/cardano-haskell-packages/e8a483522ee73c8c9493ea6055553e5c2532e66b";
      flake = false;
    };
    lintNixpkgs.url = "github:NixOS/nixpkgs/647e5c14cbd5067f44ac86b74f014962df460840";

    # The node the devnet runs, at the release the devnet library is built for.
    cardano-node.url = "github:IntersectMBO/cardano-node/11.0.1";
  };

  outputs =
    { self
    , nixpkgs
    , haskellNix
    , haskellNixpkgs
    , iohkNix
    , CHaP
    , lintNixpkgs
    , cardano-node
    , ...
    }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};

      mkdocs-terminal = pkgs.python3Packages.buildPythonPackage {
        pname = "mkdocs-terminal";
        version = "4.8.0";
        format = "wheel";
        src = pkgs.fetchurl {
          url = "https://files.pythonhosted.org/packages/cd/21/7eb37356eeeaa87be873c806ea84794b3b81285e49a6c7c4a250c66729a6/mkdocs_terminal-4.8.0-py3-none-any.whl";
          sha256 = "86af80cc7152aa61e9058db0a84eefae56e769222e81eb5291ad87e89d3f2922";
        };
        dependencies = with pkgs.python3Packages; [
          jinja2
          markdown
          mkdocs
          pygments
          pymdown-extensions
        ];
      };

      docsPython = pkgs.python3.withPackages (ps: [
        ps.mkdocs
        ps.pymdown-extensions
        mkdocs-terminal
      ]);

      site = pkgs.runCommand "lockness-services-site" { nativeBuildInputs = [ docsPython ]; } ''
        cd ${self}
        mkdocs build --strict --site-dir $out
      '';

      haskellPkgs = import haskellNixpkgs {
        inherit system;
        overlays = [
          iohkNix.overlays.crypto
          haskellNix.overlay
          iohkNix.overlays.haskell-nix-crypto
          iohkNix.overlays.cardano-lib
        ];
      };
      lintPkgs = import lintNixpkgs { inherit system; };

      # The native libraries of the Cardano packages, as the engine links them.
      nativeLibraries = { lib, pkgs, ... }: {
        packages.cardano-crypto-praos.components.library.pkgconfig =
          lib.mkForce [ [ pkgs.libsodium-vrf ] ];
        packages.cardano-crypto-class.components.library.pkgconfig =
          lib.mkForce [ [ pkgs.libsodium-vrf pkgs.secp256k1 pkgs.libblst ] ];
        packages.cardano-lmdb.components.library.pkgconfig =
          lib.mkForce [ [ pkgs.lmdb ] ];
        packages.cardano-ledger-binary.components.library.doHaddock = lib.mkForce false;
        packages.plutus-core.components.library.doHaddock = lib.mkForce false;
        packages.plutus-ledger-api.components.library.doHaddock = lib.mkForce false;
        packages.plutus-tx.components.library.doHaddock = lib.mkForce false;
        packages.blockio-uring.components.library.pkgconfig =
          lib.mkForce [ [ pkgs.liburing ] ];
      };

      project = haskellPkgs.haskell-nix.cabalProject' {
        name = "lockness-services";
        src = ./.;
        compiler-nix-name = "ghc9123";
        shell = {
          withHoogle = false;
          tools.cabal = { index-state = "2026-03-26T20:21:33Z"; };
          buildInputs = [
            lintPkgs.haskellPackages.cabal-fmt
            lintPkgs.haskellPackages.fourmolu
            lintPkgs.haskellPackages.hlint
            haskellPkgs.lmdb
            haskellPkgs.liburing
            pkgs.just
            pkgs.jq
            pkgs.curl
            pkgs.coreutils
            pkgs.gawk
            pkgs.git
            pkgs.shellcheck
            pkgs.gnuplot
            docsPython
          ];
        };
        modules = [
          nativeLibraries
          {
            packages.lockness-services.components.tests.archive-tests.preCheck =
              "export ARCHIVE_FIXTURES=${./test/fixtures}";
            packages.lockness-services.components.tests.provider-tests.preCheck =
              "export PROVIDER_FIXTURES=${./test/fixtures}";
          }
        ];
        inputMap = {
          "https://chap.intersectmbo.org/" = CHaP;
        };
      };
      # The checks build with warnings as errors; the dev shell does not.
      strictProject = project.appendModule {
        modules = [{ packages.lockness-services.ghcOptions = [ "-Werror" ]; }];
      };
      components = strictProject.hsPkgs.lockness-services.components;

      # The genesis the devnet library ships, from the revision cabal.project pins.
      devnetGenesis = pkgs.runCommand "devnet-genesis" { } ''
        cp -r ${strictProject.hsPkgs.cardano-node-clients.src}/e2e-test/genesis $out
      '';

      checks = import ./nix/checks.nix {
        inherit pkgs site components lintPkgs devnetGenesis;
        cardanoNode = cardano-node.packages.${system}.cardano-node;
        haskellChecks = strictProject.hsPkgs.lockness-services.checks;
        src = self;
      };
    in
    {
      checks.${system} = builtins.removeAttrs checks [ "apps" ];

      packages.${system} = {
        inherit site;
        archive-scan = components.exes.archive-scan;
      };

      apps.${system} = builtins.mapAttrs
        (_: app: {
          type = "app";
          program = pkgs.lib.getExe app;
        })
        checks.apps;

      devShells.${system}.default = project.shell;
    };
}
