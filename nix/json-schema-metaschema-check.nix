{ lib, runCommand, rush-parallel, ajv-cli }:
# `nix flake check` runs this, and checks all the golden tests schema
# are actually valid JSON schemas.
#
# We use `ajv` to do this as it's the only schema validator I could find
# that has "strict mode", i.e. will fail if it finds unknown keywords
# that aren't in the spec.
#
# Technically the spec says extra unknown keywords are valid,
# but we want our tests to fail even despite this because we want to 
# catch situations where we've misspelt an actual keyword that has a 
# real meaning under the JSON Schema spec.
#
# Unfortunately `ajv` is not packaged in `nix` hence all the
# `buildNpmPackage` shenanigans inside the `ajv-cli` subdir.
let
  resources = ../autodocodec-api-usage/test_resources;
  schemas = lib.fileset.toSource {
    root = resources;
    fileset = lib.fileset.unions [
      (resources + "/json-schema")
      (resources + "/json-object-schema")
    ];
  };
in
runCommand "json-schema-metaschema-check"
{
  nativeBuildInputs = [ rush-parallel ajv-cli ];
} ''
  cd ${schemas}
  # `rush` only keeps the order stdout, 
  # so we pipe stderr->stdout so the output stays sensible
  #
  # `-c ajv-formats` adds the formats that JSON Schema defines, like
  # `date-time`: in strict mode, an unknown format, like a misspelt one,
  # fails.
  printf '%s\n' json-schema/*.json json-object-schema/*.json \
    | rush --keep-order --jobs "$NIX_BUILD_CORES" \
      'ajv compile --spec=draft2020 --strict=true -c ajv-formats -s {} 2>&1'
  touch $out
''
