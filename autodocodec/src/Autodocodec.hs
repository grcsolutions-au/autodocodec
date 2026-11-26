{-# OPTIONS_GHC -fno-warn-duplicate-exports #-}

module Autodocodec
  ( -- * Encoding and decoding JSON
    encodeJSONViaCodec,
    eitherDecodeJSONViaCodec,

    -- * Instantiating 'Aeson.ToJSON'
    toJSONViaCodec,
    toJSONVia,
    toEncodingViaCodec,
    toEncodingVia,

    -- ** JSON Objects
    toJSONObjectViaCodec,
    toJSONObjectVia,
    toSeriesViaCodec,
    toSeriesVia,

    -- * Instantiating 'Aeson.FromJSON'
    parseJSONViaCodec,
    parseJSONVia,

    -- ** JSON Objects
    parseJSONObjectViaCodec,
    parseJSONObjectVia,

    -- * Codec
    JSONCodec,
    JSONObjectCodec,
    HasCodec (..),
    HasObjectCodec (..),

    -- * Writing a codec
    object,
    named,
    codecViaAeson,

    -- ** Field codecs

    -- *** With documentation
    requiredField,
    optionalField,
    (.=),
    optionalFieldOrNull,
    optionalFieldWithDefault,
    requiredFieldWith,
    optionalFieldWith,
    optionalFieldOrNullWith,
    optionalFieldWithDefaultWith,
    optionalFieldOrNullWithDefault,
    optionalFieldOrNullWithDefaultWith,
    optionalFieldWithOmittedDefault,
    optionalFieldWithOmittedDefaultWith,
    optionalFieldOrNullWithOmittedDefault,
    optionalFieldOrNullWithOmittedDefaultWith,

    -- *** Documentation-less versions of field codecs
    requiredField',
    optionalField',
    optionalFieldOrNull',
    optionalFieldWithDefault',
    requiredFieldWith',
    optionalFieldWith',
    optionalFieldOrNullWith',
    optionalFieldWithDefaultWith',
    optionalFieldOrNullWithDefault',
    optionalFieldOrNullWithDefaultWith',
    optionalFieldWithOmittedDefault',
    optionalFieldWithOmittedDefaultWith',
    optionalFieldOrNullWithOmittedDefault',
    optionalFieldOrNullWithOmittedDefaultWith',

    -- ** Writing your own value codecs.

    -- *** Primitive codecs
    nullCodec,
    boolCodec,
    textCodec,
    stringCodec,
    integerCodec,
    integerWithBoundsCodec,
    scientificCodec,
    scientificWithBoundsCodec,
    doubleCodec,
    floatCodec,
    realCodec,
    valueCodec,

    -- *** Bounds
    Bounds (..),
    emptyBounds,
    boundedBounds,
    checkBounds,
    parsingFailed,

    -- *** Number types
    NumberType (..),
    withNumberType,
    numberTypeScientificBounds,
    numberTypeScientificMultipleOf,
    numberTypeCheck,
    ScientificType (..),
    withScientificType,
    scientificTypeCheckMultiple,
    scientificTypeMultipleOf,
    scientificTypeRange,
    effectiveScientificBounds,
    scientificTypeToScientific,
    scientificTypeFromScientific,
    numberTypeName,
    scientificTypeMinimumExponent,
    NumberTextStyle (..),
    numberText,
    canonicalNumberText,
    canonicalNumberEncoding,
    IntegralType (..),
    withIntegralType,
    integralTypeBounds,
    integralTypeName,
    integralTypeFromScientific,
    checkMultipleOf,
    FloatingType (..),
    withFloatingType,
    floatingTypeName,
    floatToScientific,
    ieee754FromScientific,
    ieee754FromNonFinite,
    ieee754NonFinite,
    Finite,
    unFinite,
    BoundError (..),
    prettyBoundError,
    toFinite,
    toFiniteLowerBound,
    toFiniteUpperBound,
    toFiniteTH,
    toFiniteLowerBoundTH,
    toFiniteUpperBoundTH,
    finiteToScientific,
    isMultipleOfPowerOfTen,
    checkMinimumExponent,

    -- *** Primitive types
    PrimitiveType (..),
    PlainStringType (..),
    withPlainStringType,
    TimeType (..),
    withTimeType,
    uuidToText,
    uuidFromText,

    -- *** Key types
    KeyType (..),
    DefaultEncoding (..),
    keyValueToEncode,
    keyValueToDecode,

    -- *** Key-value types
    KeyValueType (..),
    withKeyValueType,
    keyValueTypeFromList,

    -- *** Array bounds
    ArrayBounds,
    checkArrayBounds,

    -- *** Integral codecs
    boundedIntegralCodec,
    integralCodecWith,
    unsafeUnboundedIntegerCodec,
    naturalCodec,
    unsafeUnboundedNaturalCodec,

    -- *** Literal value codecs
    literalTextCodec,
    literalTextValueCodec,

    -- *** Enums
    shownBoundedEnumCodec,
    boundedEnumCodec,
    stringConstCodec,
    enumCodec,

    -- *** Sum type codecs
    eitherCodec,
    disjointEitherCodec,
    possiblyJointEitherCodec,

    -- **** Discriminated unions
    mapToEncoder,
    mapToDecoder,
    discriminatedUnionCodec,

    -- *** Mapping
    dimapCodec,
    bimapCodec,
    rmapCodec,
    lmapCodec,

    -- *** Composing codecs
    maybeCodec,
    listCodec,
    nonEmptyCodec,
    singleOrListCodec,
    singleOrNonEmptyCodec,
    vectorCodec,
    vectorWithBoundsCodec,
    listWithBoundsCodec,

    -- *** Alternative parsing
    parseAlternative,
    parseAlternatives,

    -- *** Choice
    matchChoiceCodec,
    disjointMatchChoiceCodec,
    matchChoiceCodecAs,
    matchChoicesCodec,
    disjointMatchChoicesCodec,
    matchChoicesCodecAs,

    -- *** Adding documentation to a codec
    (<?>),
    (<??>),
    commentCodec,
    withTitle,
    withExample,
    annotateCodec,
    withKeyTitle,
    withKeyExample,
    annotateKey,
    Docs (..),
    descriptionDocs,
    docsDescription,
    nullDocs,
    UnionDocs (..),
    unionDocs,

    -- * Bare codec
    Codec (..),
    Label (..),
    SchemaName (..),
    KeyName (..),
    ValueCodec,
    ObjectCodec,
    pureCodec,
    apCodec,

    -- * Deriving Via
    Autodocodec (..),

    -- ** Internals you most likely don't need
    showCodecABit,

    -- * To make sure we definitely export everything
    module Autodocodec.Aeson,
    module Autodocodec.Class,
    module Autodocodec.DerivingVia,
    module Autodocodec.Codec,
    module Autodocodec.Document,
  )
where

import Autodocodec.Aeson
import Autodocodec.Class
import Autodocodec.Codec
import Autodocodec.DerivingVia
import Autodocodec.Document
import Autodocodec.Finite
