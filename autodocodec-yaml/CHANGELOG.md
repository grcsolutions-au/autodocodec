# Changelog
## Unreleased
### Added
* `schemaChunkLinesVia`, the lines of `schemaChunksVia`, so that they can be
  indented or put after something else on the first line.
* A `UUID` is shown as `<string> # uuid` in schemas.
### Changed
* A codec that decodes no value, like that of `Void`, is shown as
  `<nothing>` in schemas, after comments that say why.
* A part of a codec that decodes nothing, like a `VoidCodec`, is left
  out of the documentation, so `Either Void Bool` is documented as `Bool`.
* A `Double` or `Float` that isn't finite is encoded as the string `NaN`,
  `Infinity` or `-Infinity`, as it is in JSON.
* A `Double`, `Float` or `Scientific`, and a number in a `Value`, is encoded
  in the canonical form of RFC 8785, with a decimal point before an exponent
  for YAML 1.1 readers: see `NumberTextYaml`.  So `1e21` is `1.0e+21`, and
  `1e1000000000` is `1.0e+1000000000` instead of the string
  `Cannot encode super duper large numbers with toYaml: ...`.
* Schemas now show the number that an integer or number must be a multiple
  of, and how many items an array must have.
* Schemas now show titles and examples, as `# title:` and `# example:` lines.
* Schemas of a codec are now made from the codec, with `documentCodec`,
  instead of from its `JSONSchema`, so they can show more of it:
  * The size of an integer type comes from its `IntegralType`, instead of
    being guessed from its bounds. A sized integer with narrower bounds shows
    both, like `# 8 bit signed integer, between 0 and 10`.
  * Integer bounds are shown as numbers, after a `#`: `Natural` is
    `# 0 or more`.
  * `Double` and `Float` show their size, and numbers show their bounds.
  * The time types show what kind of time they are, like `# date`.
* A named object or time type is now a definition, `def: Example`, as a
  `named` codec is.  Its name used to be a comment.
* The title and example of a field are shown under its key.
* The definitions of a codec's named schemas, `def: Example`, are shown after
  the schema, instead of where they are first used, and the schema refers to
  them with `ref:`.
* The choices of a `discriminatedUnionCodec` are in the order of their
  discriminator values, instead of the order of a `HashMap`.
* `autodocodec-schema` is no longer a dependency.
### Removed
* `jsonSchemaChunks`, `jsonObjectSchemaChunks`, `jsonSchemaChunkLines` and
  `jsonObjectSchemaChunkLines`, which rendered a `JSONSchema`.  Render the
  codec instead, with `schemaChunksVia`, `schemaChunkLinesVia` or
  `objectSchemaChunksVia`, which show more of it.
### Fixed
* A `discriminatedUnionCodec` without any choices is shown as `<nothing>`,
  as it decodes no object.  It used to be shown as any object.

## [0.4.0.3] - 2026-07-14

### Changed

* Lower bound on `autodocodec >=0.6`

## [0.4.0.2] - 2025-06-20

### Changed

* Support for `autodocodec >=0.5`

## [0.4.0.1] - 2025-02-13

### Added

* `renderColouredObjectSchemaViaCodec`
* `renderColouredObjectSchemaVia`
* `renderPlainObjectSchemaViaCodec`
* `renderPlainObjectSchemaVia`
* `objectSchemaChunksViaCodec`
* `objectSchemaChunksVia`
* `jsonObjectSchemaChunks`
* `jsonObjectSchemaChunkLines`

### Changed

* Support for `autodocodec-schema >=0.2.0.1`

## [0.4.0.0] - 2024-08-03

### Changed

* Remove orphan `ToYaml (Autodocodec a)` instance, instead defining a `AutodocodecYaml` newtype 
  and replacing the instance with a non-orphan `ToYaml (AutodocodecYaml a)` instance.

## [0.3.0.1] - 2024-07-26

* Support for `autodocodec >=0.4` and `autodocodec-schema >=0.2`.

## [0.3.0.0] - 2024-06-23

### Added

* `jsonSchemaChunkLines`

### Changed

* Show number bounds in a nicer way.

## [0.2.0.3] - 2023-01-01

### Changed

* Use the `ToYaml` instance instead of the `ToJSON` instance when encoding to Yaml.
  This preserves the key order where `ToJSON` wouldn't.

## [0.2.0.2] - 2022-07-21

### Added

* Support for the `discriminatedUnionCodec` for discriminated unions in `autodocodec-0.2.0.0`

## [0.2.0.1] - 2022-04-28

### Changed

* Changed `renderPlainSchemaVia`, `renderPlainSchemaViaCodec`, `renderColouredSchemaVia` and `renderColouredSchemaViaCodec` to output `Text` instead of `ByteString`.

## [0.1.0.1] - 2022-04-26

### Added

* Compatibility with `aeson >= 2.0.0.0`

## [0.1.0.0] - 2021-12-23

### Changed

* Support for `autodocodec-schema >=0.1.0.0` with comments for `anyOf` and `oneOf`.
* Added special support for 'or null'.

## [0.0.0.0] - 2021-11-19

First release.
