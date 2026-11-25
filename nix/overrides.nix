{ lib
, haskell
, symlinkJoin
, ...
}:
with lib;
with haskell.lib;
self: super:
let
  autodocodecPkg = name:
    buildFromSdist (overrideCabal (self.callPackage (../${name}) { }) (old: {
      doBenchmark = true;
      configureFlags = (old.configureFlags or [ ]) ++ [
        # Optimisations
        "--ghc-options=-O2"
        # Extra warnings
        "--ghc-options=-Wall"
        "--ghc-options=-Wincomplete-uni-patterns"
        "--ghc-options=-Wincomplete-record-updates"
        "--ghc-options=-Wpartial-fields"
        "--ghc-options=-Widentities"
        "--ghc-options=-Wredundant-constraints"
        "--ghc-options=-Wcpp-undef"
        "--ghc-options=-Werror"
        "--ghc-options=-Wno-deprecations"
      ];
      # Turn off tests for anything but the current GHC's because different
      # versions make for different outputs sometimes.
      doCheck = versions.majorMinor self.ghc.version == "9.10";
    }));

  autodocodecPackages = {
    autodocodec = autodocodecPkg "autodocodec";
    autodocodec-api-usage = autodocodecPkg "autodocodec-api-usage";
    autodocodec-exact = autodocodecPkg "autodocodec-exact";
    autodocodec-http-api-data = autodocodecPkg "autodocodec-http-api-data";
    autodocodec-nix = autodocodecPkg "autodocodec-nix";
    autodocodec-openapi3 = autodocodecPkg "autodocodec-openapi3";
    autodocodec-schema = autodocodecPkg "autodocodec-schema";
    autodocodec-servant-multipart = autodocodecPkg "autodocodec-servant-multipart";
    autodocodec-swagger2 = autodocodecPkg "autodocodec-swagger2";
    autodocodec-yaml = autodocodecPkg "autodocodec-yaml";
  };
in
{
  inherit autodocodecPackages;

  autodocodecRelease =
    symlinkJoin {
      name = "autodocodec-release";
      paths = attrValues self.autodocodecPackages;
      passthru = self.autodocodecPackages;
    };

  openapi3 =
    if super.openapi3.meta.broken
    then dontCheck (unmarkBroken super.openapi3)
    else super.openapi3;

  # The patched path-io from opt-env-conf's overrides needs temporary-ospath,
  # which older nixpkgs, like 25.11, don't have.
  temporary-ospath = super.temporary-ospath or (self.callHackageDirect
    {
      pkg = "temporary-ospath";
      ver = "1.3";
      sha256 = "0bb5pjiz83a2cj02g2kmnq2k3jyp7hiainy7iknyi9ncdgs7hrxk";
    }
    { });
} // autodocodecPackages
