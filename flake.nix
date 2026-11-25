{
  description = "autodocodec";
  nixConfig = {
    extra-substituters = "https://autodocodec.cachix.org";
    extra-trusted-public-keys = "autodocodec.cachix.org-1:UU3l42g+wSr6tzvawO/oDLo+5yC5BJiATnoV4/AViMs=";
  };
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs?ref=nixos-26.05";
    nixpkgs-25_11.url = "github:NixOS/nixpkgs?ref=nixos-25.11";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    weeder-nix.url = "github:NorfairKing/weeder-nix";
    weeder-nix.flake = false;
    validity.url = "github:NorfairKing/validity";
    validity.flake = false;
    safe-coloured-text.url = "github:NorfairKing/safe-coloured-text";
    safe-coloured-text.flake = false;
    fast-myers-diff.url = "github:NorfairKing/fast-myers-diff";
    fast-myers-diff.flake = false;
    sydtest.url = "github:NorfairKing/sydtest";
    sydtest.flake = false;
    opt-env-conf.url = "github:grcsolutions-au/opt-env-conf";
    opt-env-conf.flake = false;
    # The patched path and path-io that opt-env-conf's overrides need.
    path.url = "github:grcsolutions-au/path";
    path.flake = false;
    path-io.url = "github:grcsolutions-au/path-io";
    path-io.flake = false;
    release-to-hackage.url = "github:NorfairKing/release-to-hackage";
  };

  outputs =
    { self
    , nixpkgs
    , nixpkgs-25_11
    , pre-commit-hooks
    , weeder-nix
    , validity
    , safe-coloured-text
    , fast-myers-diff
    , sydtest
    , opt-env-conf
    , path
    , path-io
    , release-to-hackage
    }:
    let
      system = "x86_64-linux";
      nixpkgsFor = nixpkgs: import nixpkgs {
        inherit system;
        config.allowUnfree = true;
        overlays = [
          (import (weeder-nix + "/nix/overlay.nix"))
        ];
      };
      pkgs = nixpkgsFor nixpkgs;
      haskellPackagesFor = nixpkgs: (nixpkgsFor nixpkgs).haskellPackages.extend (
        pkgs.lib.composeManyExtensions [
          (pkgs.callPackage (fast-myers-diff + "/nix/overrides.nix") { })
          (pkgs.callPackage (safe-coloured-text + "/nix/overrides.nix") { })
          (pkgs.callPackage (sydtest + "/nix/overrides.nix") { })
          (pkgs.callPackage (validity + "/nix/overrides.nix") { })
          (pkgs.callPackage (opt-env-conf + "/nix/overrides.nix") { inherit path; pathIo = path-io; })
          self.overrides.${system}
        ]
      );
      haskellPackages = haskellPackagesFor nixpkgs;
    in
    {
      overrides.${system} = pkgs.callPackage ./nix/overrides.nix { };
      overlays.${system} = import ./nix/overlay.nix;
      packages.${system} = haskellPackages.autodocodecPackages // {
        ajv-cli = pkgs.callPackage ./nix/ajv-cli { };
        release-to-hackage = release-to-hackage.lib.${system}.makeHackageRelease {
          packages = removeAttrs haskellPackages.autodocodecPackages [
            "autodocodec-api-usage"
          ];
        };
      };
      checks.${system} =
        let
          backwardCompatibilityCheckFor = nixpkgs: (haskellPackagesFor nixpkgs).autodocodecRelease;
          allNixpkgs = {
            inherit
              nixpkgs-25_11;
          };
          backwardCompatibilityChecks = pkgs.lib.mapAttrs (_: nixpkgs: backwardCompatibilityCheckFor nixpkgs) allNixpkgs;
        in
        backwardCompatibilityChecks // {
          release = haskellPackages.autodocodecRelease;
          expression-check = pkgs.callPackage ./nix/expression-check.nix { };
          unset-options-check = pkgs.callPackage ./nix/unset-options-check.nix { };
          json-schema-metaschema-check = pkgs.callPackage ./nix/json-schema-metaschema-check.nix {
            inherit (self.packages.${system}) ajv-cli;
          };
          weeder-check = pkgs.weeder-nix.makeWeederCheck {
            weederToml = ./weeder.toml;
            inherit haskellPackages;
            packages = builtins.attrNames haskellPackages.autodocodecPackages;
            # The test suites count as users, and the libraries have no roots
            # of their own, so anything no test reaches is a weed.  That makes
            # this check assert that the whole library is tested.
            includeTests = true;
          };
          pre-commit = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              hlint.enable = true;
              hpack.enable = true;
              ormolu.enable = true;
              nixpkgs-fmt.enable = true;
              nixpkgs-fmt.excludes = [
                ".*/default.nix"
                "autodocodec-api-usage/test_resources/nix/.*.nix"
              ];
              deadnix.enable = true;
              deadnix.excludes = [
                ".*/default.nix"
                "autodocodec-api-usage/test_resources/nix/.*.nix"
              ];
              cabal2nix.enable = true;
              tagref.enable = true;
            };
          };
        };
      devShells.${system}.default = haskellPackages.shellFor {
        name = "autodocodec-shell";
        packages = p: builtins.attrValues p.autodocodecPackages;
        # doctest is always in the shell, even if doCheck falls out of date
        # with the GHC version, so that it uses nixpkgs' ghc-paths, which
        # finds GHC through NIX_GHC, instead of one that cabal builds with the
        # store path of GHC in it.
        extraDependencies = p: { libraryHaskellDepends = [ p.doctest ]; };
        withHoogle = true;
        doBenchmark = true;
        buildInputs = with pkgs; [
          zlib
          cabal-install
          haskellPackages.weeder
        ] ++ self.checks.${system}.pre-commit.enabledPackages;
        shellHook = self.checks.${system}.pre-commit.shellHook;
      };
    };
}
