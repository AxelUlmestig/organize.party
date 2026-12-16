{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";

    # not in nixpkgs, the CLI repo ships it as a flake. pinned to the release
    # tag rather than a branch: the platform, CLI and OpenTofu provider release
    # on one version number, so this is the same release infra/main.tf pins the
    # provider to, and moving either is a deliberate edit to both
    fpcloud.url = "github:fogpipe/cloud-cli/v0.310.0";
    # fpcloud.inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = { nixpkgs, flake-utils, fpcloud, ... }: flake-utils.lib.eachDefaultSystem (system:
    let
      pkgs = import nixpkgs {
        inherit system;
      };

      # An exact GHC release, not nixpkgs' default. The default is a
      # post-9.12.4 snapshot carrying base 4.21.3.0, a version no released GHC
      # ships -- and cabal.project.freeze pins base, so a freeze written
      # against it is unsatisfiable inside haskell:9.12.4-bookworm, which
      # carries 4.21.2.0. 9.10.3 is a plain release on both sides, so one
      # freeze file is valid in the dev shell and in the images.
      haskellPackages = pkgs.haskell.packages.ghc9103;

    in
    {
      devShell = pkgs.mkShell {
        buildInputs = [
          pkgs.nodejs_24
          # All Haskell tools from the same package set
          haskellPackages.ghc
          # HLS compiles your code, so it is the one tool that has to be built
          # against the same compiler
          haskellPackages.haskell-language-server
          # The rest are standalone executables. Hydra builds and caches them
          # against nixpkgs' default compiler and not against ghc9103, so
          # taking them from the top level is what keeps `nix develop` a
          # download instead of an afternoon.
          pkgs.cabal-install
          pkgs.hlint
          pkgs.stylish-haskell
          pkgs.fourmolu
          pkgs.haskellPackages.hoogle

          pkgs.elmPackages.elm
          pkgs.elmPackages.elm-format
          pkgs.zlib
          pkgs.zstd
          pkgs.postgresql
          pkgs.pkg-config
          # Browsers for the suite in frontend/test. nixpkgs ties this to one
          # playwright release (1.61.1 here) and lays the browsers out under
          # the revision numbers that release looks for, so the npm pin in
          # frontend/test/package.json has to name the same version. Let them
          # drift and playwright goes looking for chromium-1181 in a directory
          # holding chromium-1228, and every test dies on a missing executable.
          pkgs.playwright-driver.browsers
          pkgs.sqitchPg

          # Deploying to Fogpipe Cloud via infra/. docker is the client only,
          # `make images` still needs a daemon a dev shell cannot provide
          pkgs.opentofu
          fpcloud.packages.${system}.fpcloud
          pkgs.docker
          pkgs.jq
          # make upgrade-fpcloud asks the control plane for the current release
          pkgs.curl
        ];

        LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath [
          pkgs.zlib
          pkgs.zstd
          pkgs.postgresql
        ];

        shellHook = ''
          export PLAYWRIGHT_BROWSERS_PATH=${pkgs.playwright-driver.browsers}
          export PLAYWRIGHT_SKIP_VALIDATE_HOST_REQUIREMENTS=true
          export PATH="${pkgs.pkg-config}/bin:$PATH"
          export PKG_CONFIG_PATH=${pkgs.lib.makeSearchPathOutput "dev" "lib/pkgconfig" [
            pkgs.zlib
            pkgs.zstd
            pkgs.postgresql
          ]}
        '';
      };
    }
  );
}
