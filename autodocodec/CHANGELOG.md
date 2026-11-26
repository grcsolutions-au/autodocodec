# Changelog

## Unreleased

This is a breaking change: the names and docs of a codec have moved.

* `CommentCodec` is gone.  Docs are now a field of the codecs they document:
  `Docs`, with descriptions, a title and an example.  Every value codec has a
  `Docs` field first, apart from `BimapCodec` and `ReferenceCodec`, and
  `EitherCodec` has a `UnionDocs`, which only a union of values can fill.
  The key codec, `KeyCodec`, has `Docs` instead of the `Maybe Text`
  documentation of the key codecs it replaces.
  * Code that adds docs with `<?>`, `<??>`, `commentCodec` or `withTitle` is
    unaffected: these now use `annotateCodec`.
  * Code that builds a constructor should add `mempty` docs, like
    `PrimitiveCodec mempty Nothing PrimitiveTypeBool`, or use a function like
    `boolCodec`.
  * Code that matches on a constructor should add a pattern for the docs, and
    can read them with `codecDocs` from `Autodocodec.Document`.
  * Docs on a mapping are docs of the codec inside it, and docs on a
    reference are docs of what it names: see `annotateCodec`.
* The `Maybe Text` name of the primitive codecs is now a `Maybe Label`: only
  the name of the type for decoding errors, like "parsing Example failed".
  It isn't documentation any more.  The null codec and `KeyValueCodec` have
  one too.
* A schema's name is only a `ReferenceCodec`, with a `SchemaName`.  `object`
  makes one, around an `ObjectOfCodec` with a `Label` of the same name, so
  every named object is a named schema.
* Keys are `KeyName`s, and the names of the choices of a
  `DiscriminatedUnionCodec` are `SchemaName`s.
  The functions that build these codecs still take `Text`.
* `RequiredKeyCodec`, `OptionalKeyCodec`, `OptionalKeyWithDefaultCodec` and
  `OptionalKeyWithOmittedDefaultCodec` are now one `KeyCodec`, with the key,
  the codec of the value, its `Docs` and a `KeyType`, which says whether the
  key is required and what the field is.

  | 0.7.0.0                                                 | Now                                                                           |
  | ------------------------------------------------------- | ----------------------------------------------------------------------------- |
  | `RequiredKeyCodec key c doc`                            | `KeyCodec k c ds KeyTypeRequired`                                             |
  | `OptionalKeyCodec key c doc`                            | `KeyCodec k c ds KeyTypeOptional`                                             |
  | `OptionalKeyWithDefaultCodec key c default doc`         | `KeyCodec k c ds (KeyTypeOptionalWithDefault default DefaultEncodingWritten)` |
  | `OptionalKeyWithOmittedDefaultCodec key c default doc`  | `KeyCodec k c ds (KeyTypeOptionalWithDefault default DefaultEncodingOmitted)` |

  Here `k` is the `KeyName` and `ds` the `Docs`.  A key with a default is
  decoded and documented the same way whatever its `DefaultEncoding`, which
  only says whether the key is written when its value is the default.
  * Code that builds one with the constructor should use a function like
    `requiredFieldWith`, `optionalFieldWith`, `optionalFieldWithDefaultWith`
    or `optionalFieldWithOmittedDefaultWith` instead.
  * Code that matches on one should match `KeyCodec k c ds kt`, and match
    `kt` on its constructors: matching `KeyTypeOptional` makes the field a
    `Maybe` of the value, and matching `DefaultEncodingOmitted` brings its
    `Eq` instance into scope.
* `HashMapCodec` and `MapCodec` are now one `KeyValueCodec`, with `Docs`, a
  `Maybe Label`, the codec of the values and a `KeyValueType`, which says
  which container the keys and values are in.

  | 0.7.0.0          | Now                                         |
  | ---------------- | ------------------------------------------- |
  | `HashMapCodec c` | `KeyValueCodec ds l c KeyValueTypeHashMap`  |
  | `MapCodec c`     | `KeyValueCodec ds l c KeyValueTypeMap`      |

  * Code that builds one with the constructor should use `hashMapCodec` or
    `mapCodec` instead.
  * Code that matches on one should match `KeyValueCodec ds l c t`: matching
    `t` brings the `Ord` or the `Eq` and `Hashable` instances of the keys into
    scope, and `withKeyValueType t` brings aeson's instances of the container.

The primitive codecs have changed too, which is also a breaking change:

* `NullCodec`, `BoolCodec`, `StringCodec` and `NumberCodec` are now one
  `PrimitiveCodec`, with `Docs`, a `Maybe Label` and a `PrimitiveType`: the
  Haskell type that the value is decoded as.

  | 0.7.0.0                    | Now                                                    |
  | -------------------------- | ------------------------------------------------------ |
  | `NullCodec`                | `PrimitiveCodec ds l PrimitiveTypeNull`                |
  | `BoolCodec name`           | `PrimitiveCodec ds l PrimitiveTypeBool`                |
  | `StringCodec name bounds`  | `PrimitiveCodec ds l (PrimitiveTypeString p bounds)`   |
  | The `Day` codec            | `PrimitiveCodec ds l (PrimitiveTypeTime TimeTypeDay)`  |
  | `NumberCodec name bounds`  | `PrimitiveCodec ds l (PrimitiveTypeNumber t)`          |
  | `IntegerCodec name bounds` | `PrimitiveCodec ds l (PrimitiveTypeNumber t)`          |

  Here `ds` is the `Docs`, `l` the `Maybe Label`, `p` a `PlainStringType`
  and `t` a `NumberType`.

  Code that builds one of these with the constructor should use a function
  like `nullCodec`, `boolCodec` or `textCodec` instead.
  Code that matches on one should match `PrimitiveCodec _ _ pt`, and match
  `pt` on its constructors, as below.
* `IntegerCodec` is gone: an integer is a number too.
  `PrimitiveTypeNumber` holds a `NumberType` instead of bounds: the Haskell
  type that the number is decoded as, with its `Bounds`:
  * `NumberTypeIsScientific` holds a `ScientificType`, a type whose every
    value is a `Scientific`, and `Bounds` of that type:
    * `ScientificTypeIntegral` holds an `IntegralType`, like
      `IntegralTypeInt8`, and a `multipleOf`: the integer must be a multiple
      of it, if it's given and isn't `0`.
    * `ScientificTypeScientific` holds a `minimumExponent :: Maybe Int`: if
      it's given, the number must be a multiple of `10 ^ minimumExponent`.
      `-2`, for example, allows two decimal places.
      This is checked without dividing, so it is safe for numbers with any
      exponent: see `isMultipleOfPowerOfTen`.
  * `NumberTypeIEEE754` holds a `FloatingType`, `FloatingTypeDouble` or
    `FloatingTypeFloat`, `NonFiniteOptions`, and `Bounds` of `Finite`
    numbers, so a bound can't be `NaN` or an infinity.  `Double` and `Float`
    have no minimum exponent, because they are binary, so a decimal like
    `0.1` isn't exact in them.

  The values and the bounds of a `NumberTypeIsScientific` number, and the
  bounds of a `NumberTypeIEEE754` number, can always be converted to a
  `Scientific`.  A value of a `NumberTypeIEEE754` number can be `NaN` or an
  infinity, so it can't: see `floatToScientific`.

  The decoders convert a number to its type with
  `integralTypeFromScientific`, `ieee754FromScientific` or as a `Scientific`,
  and then check the codec's own bounds.  A bounded integer type is converted
  with `toBoundedIntegerOrErrorReason` from scientific 0.3.11, which says
  whether a number isn't an integer, or is bigger or smaller than the range of
  the type, without building a big `Integer`.  An `Integer` or `Natural` is
  converted with aeson's instance, after the checks that it would fail.  The
  schemas document an integer with the range of its type as well as its own bounds:
  see `effectiveScientificBounds` and `numberTypeScientificBounds`.
  * Code that builds one with the constructor should use `integerCodec`,
    `integerWithBoundsCodec`, `integralCodecWith`, `scientificCodec`,
    `scientificWithBoundsCodec`, `doubleCodec`, `floatCodec` or
    `realCodec` instead.
  * Code that matches on `IntegerCodec _ bounds` or `NumberCodec _ bounds`
    should match `PrimitiveCodec _ _ (PrimitiveTypeNumber t)`, and match `t`
    on `NumberTypeIsScientific` and `NumberTypeIEEE754` to get its bounds.  It
    can use `withNumberType t` to use the instances of the type,
    `numberTypeScientificBounds t` to get the bounds as `Scientific`s, and
    match `ScientificTypeIntegral` to tell an integer apart.
* A string is a `PrimitiveTypeString` or a `PrimitiveTypeTime`, which say
  the Haskell type that the string is decoded as.
  `PrimitiveTypeString` holds a `PlainStringType` (`PlainStringTypeText`,
  `PlainStringTypeLazyText` or `PlainStringTypeString`) and the
  `StringBounds`.
  `PrimitiveTypeTime` holds a `TimeType`, like `TimeTypeDay`.  The time types
  are read and written as aeson does, and the schema generators use them to
  document the format of the string.
  * Code that builds one with the constructor should use `textCodec`,
    `textWithBoundsCodec`, `stringCodec` or `stringWithBoundsCodec` instead.
  * Code that matches on `StringCodec _ bounds` should match
    `PrimitiveCodec _ _ (PrimitiveTypeString _ bounds)`, and
    `PrimitiveCodec _ _ (PrimitiveTypeTime t)` for the time types, using
    `timeTypeToText t` and `timeTypeFromText t` to work with their text.
* `ArrayOfCodec` has a new `ArrayBounds` parameter, after the name.
  Code that builds one with the constructor should use `vectorCodec` or
  `vectorWithBoundsCodec` instead.
  Code that matches on it should add a pattern for the bounds.
* `StringBounds` is now `Bounds Word`, like the bounds of a number, instead
  of a record of two `Maybe Natural`s.
  `StringBounds (Just lo) (Just hi)` becomes `Bounds (Just lo) (Just hi)`, and
  `StringBounds Nothing Nothing` becomes `emptyBounds`.
  Its fields are `boundsLower` and `boundsUpper`.
* `checkStringBounds` doesn't look at a string's length when there are no
  bounds, or past the bound it checks.

### Added

* `Docs`, the documentation of a codec: descriptions, a title and an
  example, along with `nullDocs`, `descriptionDocs` and `docsDescription`.
  These are documentation only.
  They combine with `<>`: descriptions are joined (outermost first), and
  otherwise the outermost one wins.
  The example is a value of the codec's type, which the codec encodes when its
  documentation is made, so it always fits the codec.
* `UnionDocs` and `unionDocs`, the docs of an `EitherCodec`.
* `annotateCodec`, `commentCodec`, `withTitle` and `withExample`, which add
  docs to a codec.  `withExample` takes a value of the codec's type.
* `annotateKey`, `withKeyTitle` and `withKeyExample`, which add docs to the
  key of a field.
* `Label`, `SchemaName` and `KeyName`: see above.
* `PrimitiveCodec` and `PrimitiveType`: see above.
* `KeyCodec`, `KeyType` and `DefaultEncoding`: see above.
* `KeyValueCodec` and `KeyValueType`: see above, along with
  `withKeyValueType` and `keyValueTypeFromList`.
* `keyValueToEncode` and `keyValueToDecode`, which say what a `KeyType`
  means for encoding and decoding: the value to write for a field, if any, and
  the field from what was found at its key, if anything.
* `NumberType`, the types a `PrimitiveTypeNumber` can decode a number as,
  with their bounds, along with `withNumberType`, `numberTypeScientificBounds`,
  `numberTypeScientificMultipleOf` and `numberTypeCheck`.
* `ScientificType`, the types of a `NumberTypeIsScientific`, along with
  `withScientificType`, `scientificTypeToScientific`,
  `scientificTypeFromScientific`, `scientificTypeMinimumExponent`,
  `scientificTypeMultipleOf`, `scientificTypeRange`,
  `effectiveScientificBounds`, `scientificTypeCheckMultiple`,
  `isMultipleOfPowerOfTen` and `checkMinimumExponent`.
* `IntegralType`, the integer types of a `ScientificTypeIntegral`, along with
  `withIntegralType`, `integralTypeBounds`, `checkMultipleOf` and
  `integralCodecWith`.
* `FloatingType`, the types of a `NumberTypeIEEE754`, along with
  `withFloatingType`, `floatingTypeName` and `ieee754FromScientific`.
* `Finite`, a `Double` or `Float` that is a finite number, for the bounds of
  a `NumberTypeIEEE754`, along with `unFinite`, `toFinite`,
  `toFiniteLowerBound`, `toFiniteUpperBound` and `finiteToScientific`.
  `toFinite` returns a `BoundError` for `NaN` and the infinities.
  `toFiniteLowerBound` and `toFiniteUpperBound` are for bounds: they have no
  bound for negative and positive infinity respectively, and return a
  `BoundError` for `NaN` and the other infinity.
* `BoundError` and `prettyBoundError`: why a number isn't a finite number or
  a bound.
* `toFiniteTH`, `toFiniteLowerBoundTH` and `toFiniteUpperBoundTH`, typed
  Template Haskell versions of `toFinite`, `toFiniteLowerBound` and
  `toFiniteUpperBound` that check a number when the code compiles: a
  `BoundError` is a compile error.  For example,
  `Bounds $$(toFiniteLowerBoundTH 0) $$(toFiniteUpperBoundTH 1.5)`.
* `VoidCodec` and `voidCodec`, a codec of a type with no values, like
  `Void`: there is nothing to encode, and every value fails to decode.  It
  has no documentation: see `DocError`.
* `doubleCodec` and `floatCodec`, codecs of a `Double` and a `Float`.
  There are no `HasCodec` instances for `Double` and `Float`, because which
  values that aren't finite to accept, and how, depends on the use: choose
  one of these codecs, or `realCodec`.
  They decode and document only the finite numbers that fit in the type:
  `null`, strings, and numbers outside the range, like `1e400`, fail to
  decode.
  JSON has no number for `NaN` or the infinities, so they are encoded as the
  strings `"NaN"`, `"Infinity"` and `"-Infinity"`, the names that JSON5 uses,
  which don't decode and aren't documented.  aeson 2.2 writes `NaN` as
  `null` and the infinities as `"+inf"` and `"-inf"`.
* `NonFiniteOptions` and `defaultNonFiniteOptions`: which values that aren't
  finite a `Double` or `Float` decodes and documents, held by
  `NumberTypeIEEE754`.  `"NaN"` is allowed whatever the
  bounds, `"Infinity"` only with no upper bound, and `"-Infinity"` only with
  no lower bound.  A string that names one that isn't allowed fails to
  decode, with an error like `"NaN" isn't allowed for this Double`.
  The schemas document the allowed values as strings, with the number.
* `realCodec`, a codec of the `Double` or `Float` that a `FloatingType`
  stands for, with `NonFiniteOptions` and `Finite` bounds.  `doubleCodec` is
  `realCodec FloatingTypeDouble defaultNonFiniteOptions emptyBounds`, and
  `floatCodec` the same with `FloatingTypeFloat`.
* `NonFinite`, `nonFiniteOf`, `fromNonFinite`, `nonFiniteText`,
  `nonFiniteFromText`, `nonFiniteAllowed`, `ieee754NonFinite` and
  `ieee754FromNonFinite`, for these values.
* `numberTypeToJSON` and `numberTypeToEncoding`, which encode a number of the
  type that a `NumberType` stands for, as these do.
* `floatToScientific`: a `Double` or `Float` as a `Scientific`, or which
  value it is if it isn't finite.
* `numberText` and `NumberTextStyle`: the text of a number without rounding,
  in the canonical form of RFC 8785 (`NumberTextCanonical`), or with the
  decimal points that YAML 1.1 (`NumberTextYaml`) or a Nix float
  (`NumberTextNixFloat`) needs.  It never writes out a long run of zeros,
  so it is safe for numbers with any exponent.  `canonicalNumberText` and
  `canonicalNumberEncoding` are its canonical form.
  `numberTypeToEncoding` writes a `Scientific`, `Double` or `Float` in this
  form, like `1`, `1.5e+300` or `1e+1000000000`.  aeson writes the numbers in
  a `Value` itself, so `toJSON` may give other text for them.
* `PlainStringType` and `withPlainStringType`, the text types of a
  `PrimitiveTypeString`.
* `TimeType`, the time types of a `PrimitiveTypeTime`, along with
  `withTimeType`, `timeTypeToText` and `timeTypeFromText`.
* `PrimitiveTypeUUID`, a UUID string, along with `uuidToText` and
  `uuidFromText`, and a `HasCodec` instance for `UUID` from `uuid-types`: a
  schema named `UUID`, with the nil UUID as its example, as the openapi3 and
  swagger2 libraries document it.
* `integralTypeName`, `integralTypeFromScientific`, `numberTypeName` and
  `parsingFailed`, which the decoders use to say why a number isn't of its
  type.
* `ArrayBounds`, bounds on the number of items in an array, which are checked
  during decoding and documented, along with `checkArrayBounds`.
  It is `Bounds Word`, as `StringBounds` is.
* `vectorWithBoundsCodec` and `listWithBoundsCodec`.
* `Autodocodec.Document`: `DocValue`, `DocShape` and `DocObject`, the
  documentation of a codec as a finite tree, made by `documentCodec` and
  `documentObjectCodec`, along with `codecDocs`, `isBareNull`,
  `unionBranches`, `objectAllBranches`, `objectUnionBranches`,
  `discriminatedBranch` and `discriminatedBranches`.
  The parts of a codec that decode nothing, like a `VoidCodec` or a
  `DiscriminatedUnionCodec` without any choices, are left out: a choice of a
  union that decodes nothing is left out, and so is an optional key whose
  value decodes nothing.  A codec that decodes nothing has a `DocError`
  instead of documentation, which says where in the codec and why:
  `renderDocError` writes it as a message.
  A `DocValue` is a `DocReference` to a named schema, or a `DocInline` with
  the `Docs` of that part of the codec and its `DocShape`, like
  `DocPrimitive`, which holds the `PrimitiveType` of a `PrimitiveCodec`.
  These return a `Documentation`: the tree, `docRoot`, and the definitions
  of its named schemas, `docDefinitions`, by `SchemaName`.  The tree refers
  to each named schema with a `DocReference`, so a named schema that refers
  to itself is finite.
  The JSON Schema, YAML schema, OpenAPI 3 and Swagger 2 generators render
  this tree instead of walking the codec themselves.
  `discriminatedBranches` lists the choices in the order of their
  discriminator values, and the `NumberType` of a `DocPrimitive` has no
  `multipleOf` of `0`, which isn't checked.

### Removed

* `guessIntegerBoundsSymbolic`, `guessIntegerSymbolic`, `IntegerBoundsSymbolic`
  and `IntegerSymbolic`.
  They guessed the size of an integer type from its bounds: use the
  `IntegralType` of the `PrimitiveTypeNumber` instead.

### Changed

* `HasCodec Void` is now `voidCodec`, so it is documented as matching no
  value instead of any value.  Its value fails to decode with the same
  error, `Cannot decode a Void.`.
* The codecs for `Char`, `NonEmpty`, `Day`, `ZonedTime` and `NominalDiffTime`
  now produce the same OpenAPI schemas as the `openapi3` library does.
  `LocalTime`, `UTCTime` and `TimeOfDay` produce the same schemas apart from
  their `format`: see the changelogs of `autodocodec-openapi3` and
  `autodocodec-swagger2`.
* The `Char` codec now has string bounds of exactly one character.
  Strings of another length fail with the string bounds error message.
* The time codecs are now named schemas (for example `named "Day"`), with
  a `Label` of the same name, instead of commented, have an example, and are
  `PrimitiveCodec`s of their own `TimeType`, read and written by aeson's
  instances for the type.
* The `Int`, `Int8`–`Int64`, `Word`, `Word8`–`Word64`, `Natural` and `Integer`
  codecs are now `PrimitiveCodec`s of their own `IntegralType`, decoded and
  encoded by aeson's instances for the type, instead of `Integer` codecs
  converted with `fromIntegral`.
  They are documented with the same range as before.
  An error about a number says which type it is about, by the codec's
  `Label`, or else the name of its type, and why, like `parsing Int8 failed,
  number 200 is bigger than the upper bound 127`, `parsing Int8 failed, number
  1.5 is not an integer`, or `parsing Int failed, expected Number` instead of
  `parsing Scientific failed`.  An error about the codec's own bounds says so
  too, like `parsing Int failed, number 5 is bigger than the upper bound 4`.
* The `String` and lazy `Text` codecs are now `PrimitiveCodec`s of their own
  `PlainStringType`.
* `nonEmptyCodec` now has `ArrayBounds` of at least one item, so it documents
  `minItems: 1`.
  An empty list now fails with the array bounds error message.
* The `NominalDiffTime` codec now requires a multiple of `1e-12`
  (`ScientificTypeScientific (Just (-12))`), which is its resolution, and documents it as
  `multipleOf`.
  Numbers with more decimal places used to be rounded, and now fail to decode.

## [0.7.0.0] - 2026-10-07

### Fixed

* `optionalFieldOrNullWithOmittedDefault`, `optionalFieldOrNullWithOmittedDefault'`,
  `optionalFieldOrNullWithOmittedDefaultWith` and
  `optionalFieldOrNullWithOmittedDefaultWith'` now omit the key when the value
  is the default value, as they document, instead of encoding `null`.
  Both encodings parse back to the default value, so this changes the output
  rather than what can be read.

* `unsafeUnboundedNaturalCodec` no longer throws an arithmetic underflow when
  it is given a negative number.  It fails to parse instead.

### Removed

* The `Result` newtype and its instances.
  Nothing used it: it was left over from the time codecs it was written for.

## [0.6.0.0] - 2026-07-14

This is technically a breaking change but it's unlikely that you'll need to
change any of your codecs.

Thanks to Andreas Ländle (@alaendle) for contributing this feature.

### Changed

* Changed `StringCodec` to include `StringBounds` to represent the minimal/maximal length of a string.

### Added

* `textWithBoundsCodec`
* `stringWithBoundsCodec`

## [0.5.0.0] - 2025-06-20

This is technically a breaking change but it's unlikely that you'll need to
change any of your codecs.

### Changed

* Added the same `Coercible` trick to the `RequiredKeyCodec` constructor of a codec.

## [0.4.2.2] - 2024-09-01

### Added

* `boundedEnumCodec`

## [0.4.2.1] - 2024-08-21

### Added

* `optionalFieldOrNullWithDefault`
* `optionalFieldOrNullWithDefaultWith`
* `optionalFieldOrNullWithDefault'`
* `optionalFieldOrNullWithDefaultWith'`

## [0.4.2.0] - 2024-08-06

### Added

* `HasCodec` instances for `DList` and `DNonEmpty` from the `dlist` package.

## [0.4.1.0] - 2024-08-03

### Changed

* Moved the `ToJSON (Autodocodec a)` and `FromJSON (Autodocodec a)` instances so they are no longer orphans.

## [0.4.0.0] - 2024-07-26

This is technically a breaking change but it's unlikely that you'll need to
change any of your codecs.

### Changed

* Changed `NumberBounds` to `Bounds` and made both bounds optional.
* Added `IntegerCodec` as distinct from `NumberCodec` to represent integers
  effectively in documentation.

## [0.3.0.0] - 2024-07-19

### Added

* `HasCodec` instances for:
    * `Const`
    * `Dual`
    * `Semigroup.First`
    * `Semigroup.Last`
    * `Monoid.First`
    * `Monoid.Last`


### Changed

* Refactored `Codec` so it's input and output parameters have a representative, not nominal role.
  This means one can now use `deriving newtype` with the `HasCodec` class.
* Fixed infinitely looping `Identity` instance
* Improve the documentation of `time`-related codecs to show `<string>` instead of `<any>`.

## [0.2.3.0] - 2024-06-23

### Added

* `Ord NumberBounds` instance

## [0.2.2.0] - 2023-11-20

### Added

* `HasCodec Integer` and `HasCodec Natural` instances.

## [0.2.1.0] - 2023-10-06

### Added

* `HasCodec a => HasCodec (Vector a)` instance.

## [0.2.0.6] - 2023-10-05

### Added

* Forward-compatibility with `aeson >= 2.2`.

## [0.2.0.5] - 2023-08-27

### Added

* JSON Object-specific versions of encoding and decoding functions
* Documentation about how 'parseAlternative' and 'optionalField' together can be a pitfall.

## [0.2.0.4] - 2023-07-31

### Added

* The `HasCodec Identity` instance, thanks @clintonmead!

## [0.2.0.3] - 2023-01-31

### Added

* The `HasCodec Void` instance, thanks @i-am-tom!

## [0.2.0.2] - 2023-01-19

### Changed

* Compatibility with `mtl-2.3.1`

## [0.2.0.1] - 2022-10-06

### Added

* The `HasObjectCodec` type class

## [0.2.0.0] - 2022-07-21

### Added

* `discriminatedUnionCodec` for discriminated unions

## [0.1.0.3] - 2022-07-14

### Changed

* Doctest fix

## [0.1.0.2] - 2022-06-24

### Added

* `scientificWithBoundsCodec` for a `NumberCodec` with bounds but without a name.

## [0.1.0.1] - 2022-05-03

### Changed

* Generalised the type of `parseAlternative`.

## [0.1.0.0] - 2022-05-03

### Changed

* Generalise type of `matchChoiceCodec` to allow for two different input types.
* Add disjoint versions of `matchChoiceCodec` and `matchChoicesCodec`.
* Functions `enumCodec`, `stringConstCodec`, and `shownBoundedEnumCodec` now produce disjoint codecs.

## [0.0.1.1] - 2022-04-26

### Added

* Compatibility with `aeson >= 2.0.0.0`

## [0.0.1.0] - 2021-12-23

### Changed

* `EitherCodec` now takes a `Union` to specify whether the union is disjoint or not.

### Added

* `disjointEitherCodec` and `possiblyJointEitherCodec`.

## [0.0.0.0] - 2021-11-19

First release.
