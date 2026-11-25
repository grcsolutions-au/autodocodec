{ lib
, buildNpmPackage
, fetchurl
}:
# ajv-cli, which nixpkgs doesn't package, for checking the JSON Schemas that
# autodocodec-schema outputs against their meta-schema.
#
# It is built from the npm tarball, which has the compiled dist/, so that
# TypeScript isn't needed.  Upstream has no lockfile, so one is vendored here,
# with the tarball's package.json without its devDependencies, which aren't
# needed to run it.  To make them again from the tarball's package.json:
#
#   jq 'del(.devDependencies)' package.json > p.json && mv p.json package.json
#   npm install --package-lock-only --ignore-scripts
buildNpmPackage rec {
  pname = "ajv-cli";
  version = "5.0.0";

  src = fetchurl {
    url = "https://registry.npmjs.org/ajv-cli/-/ajv-cli-${version}.tgz";
    hash = "sha256-1b7DfTCo7QrdDuHGO7K24+onkSThphWwp4Bv4ImWNzc=";
  };

  postPatch = ''
    cp ${./package.json} package.json
    cp ${./package-lock.json} package-lock.json
  '';

  npmDepsHash = "sha256-vIurnk6AHeQL3xBnQXPPBOnGZ5pXDUXhwGmwHgnOt3w=";

  dontNpmBuild = true;

  meta = {
    description = "Command line interface for the Ajv JSON Schema validator";
    homepage = "https://github.com/ajv-validator/ajv-cli";
    license = lib.licenses.mit;
    mainProgram = "ajv";
  };
}
