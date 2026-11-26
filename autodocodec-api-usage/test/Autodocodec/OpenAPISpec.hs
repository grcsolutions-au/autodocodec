{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.OpenAPISpec (spec) where

import Autodocodec
import Autodocodec.OpenAPI
import Autodocodec.OpenAPI.DerivingVia
import Autodocodec.TestJSON
import Autodocodec.Usage
import qualified Data.Aeson as JSON
import Data.DList (DList)
import Data.DList.DNonEmpty (DNonEmpty)
import Data.Data
import Data.Foldable (toList)
import Data.Functor.Const (Const)
import Data.Functor.Identity (Identity)
import Data.GenValidity (GenValid)
import Data.GenValidity.Aeson ()
import Data.GenValidity.Containers ()
import Data.GenValidity.DList ()
import Data.GenValidity.DNonEmpty ()
import Data.GenValidity.Scientific ()
import Data.GenValidity.Text ()
import Data.GenValidity.Time ()
import Data.GenValidity.UUID ()
import Data.Int
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Maybe
import qualified Data.Monoid as Monoid
import Data.OpenApi (Components (..), OpenApi (..))
import qualified Data.OpenApi as OpenAPI
import qualified Data.OpenApi.Declare as OpenAPI
import Data.Scientific
import Data.Semigroup (Dual)
import qualified Data.Semigroup as Semigroup
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Time
import Data.UUID.Types (UUID)
import Data.Vector (Vector)
import Data.Void
import Data.Word
import qualified GHC.Exts as Exts
import Numeric.Natural
import Test.QuickCheck ((==>))
import Test.Syd
import Test.Syd.Aeson
import Test.Syd.Validity (forAllValid)
import Test.Syd.Validity.Utils

openAPISchemaSpecAndViaDeclareSchemaRef :: forall a. (Show a, Typeable a, GenValid a, HasCodec a) => FilePath -> Spec
openAPISchemaSpecAndViaDeclareSchemaRef filePath = do
  openAPISchemaSpec @a filePath
  openAPISchemaSpecViaDeclareSchemaRef @a filePath

spec :: Spec
spec = do
  -- Only the golden: every value encodes to null, which the property skips.
  openAPISchemaSpec' @NullUnit "null"
  openAPISchemaSpecViaDeclareSchemaRef @NullUnit "null"
  -- Only the golden: these have no values to generate.
  openAPISchemaSpec' @Void "void"
  openAPISchemaSpec' @NoChoice "no-choice"
  openAPISchemaSpecViaDeclareSchemaRef @Void "void"
  openAPISchemaSpec' @(Either Void Bool) "either-void-bool"
  openAPISchemaSpec @Bool "bool"
  openAPISchemaSpec @Ordering "ordering"
  openAPISchemaSpec @Char "char"
  openAPISchemaSpec @Text "text"
  openAPISchemaSpec @LT.Text "lazy-text"
  openAPISchemaSpec @String "string"
  openAPISchemaSpec @StringWithBounds "string-with-bounds"
  openAPISchemaSpec @Scientific "scientific"
  -- NaN and the infinities are encoded, but aren't documented, so they aren't checked.
  openAPISchemaSpecVia doubleCodec (\d -> isNaN d || isInfinite d) "double"
  openAPISchemaSpecVia floatCodec (\f -> isNaN f || isInfinite f) "float"
  openAPISchemaSpec @JSON.Object "object"
  openAPISchemaSpec @JSON.Value "value"
  openAPISchemaSpec @Int "int"
  openAPISchemaSpec @Int8 "int8"
  openAPISchemaSpec @Int16 "int16"
  openAPISchemaSpec @Int32 "int32"
  openAPISchemaSpec @Int64 "int64"
  openAPISchemaSpec @Integer "integer"
  openAPISchemaSpec @Word "word"
  openAPISchemaSpec @Word8 "word8"
  openAPISchemaSpec @Word16 "word16"
  openAPISchemaSpec @Word32 "word32"
  openAPISchemaSpec @Word64 "word64"
  openAPISchemaSpec @Natural "natural"
  openAPISchemaSpec @(Maybe Text) "maybe-text"
  openAPISchemaSpec @(Either Bool Text) "either-bool-text"
  openAPISchemaSpec @(Either (Either Bool Scientific) Text) "either-either-bool-scientific-text"
  openAPISchemaSpec @(Vector Text) "vector-text"
  openAPISchemaSpec @[Text] "list-text"
  openAPISchemaSpec @(DList Text) "dlist-text"
  openAPISchemaSpec @(NonEmpty Text) "nonempty-text"
  openAPISchemaSpec @(DNonEmpty Text) "dnonempty-text"
  openAPISchemaSpec @(Set Text) "set-text"
  openAPISchemaSpec @(Map Text Int) "map-text-int"
  openAPISchemaSpec @Day "day"
  openAPISchemaSpec @UUID "uuid"
  openAPISchemaSpec @LocalTime "local-time"
  openAPISchemaSpec @UTCTime "utc-time"
  openAPISchemaSpec @TimeOfDay "time-of-day"
  xdescribe "doesn't hold" $ openAPISchemaSpec' @ZonedTime "zoned-time"
  openAPISchemaSpec @DiffTime "difftime"
  openAPISchemaSpec @NominalDiffTime "nominal-difftime"
  openAPISchemaSpec @Fruit "fruit"
  openAPISchemaSpecViaDeclareSchemaRef @Fruit "fruit"
  openAPISchemaSpec @Shape "shape"
  openAPISchemaSpecViaDeclareSchemaRef @Shape "shape"
  openAPISchemaSpec @Example "example"
  openAPISchemaSpecViaDeclareSchemaRef @Example "example"
  openAPISchemaSpec @Derived "derived"
  openAPISchemaSpecViaDeclareSchemaRef @Derived "derived"
  openAPISchemaSpec @ListsExample "lists-example"
  openAPISchemaSpecViaDeclareSchemaRef @ListsExample "lists-example"
  openAPISchemaSpec @OptionalFields "optional-fields"
  openAPISchemaSpecViaDeclareSchemaRef @OptionalFields "optional-fields"
  openAPISchemaSpec @Recursive "recursive"
  openAPISchemaSpecViaDeclareSchemaRef @Recursive "recursive"
  openAPISchemaSpec @MutuallyRecursiveA "mutually-recursive"
  openAPISchemaSpecViaDeclareSchemaRef @MutuallyRecursiveA "mutually-recursive"
  openAPISchemaSpec @DocumentedNamedFields "documented-named-fields"
  openAPISchemaSpec @Via "via"
  openAPISchemaSpec @KeyDocs "key-docs"
  openAPISchemaSpecViaDeclareSchemaRef @Via "via"
  -- Only the golden: every value encodes to null, which the property skips.
  openAPISchemaSpec' @VeryComment "very-comment"
  openAPISchemaSpecViaDeclareSchemaRef @VeryComment "very-comment"
  openAPISchemaSpec @LegacyValue "legacy-value"
  openAPISchemaSpecViaDeclareSchemaRef @LegacyValue "legacy-value"
  openAPISchemaSpec @LegacyObject "legacy-object"
  openAPISchemaSpecViaDeclareSchemaRef @LegacyObject "legacy-object"
  openAPISchemaSpec @Ainur "ainur"
  openAPISchemaSpecViaDeclareSchemaRef @Ainur "ainur"
  openAPISchemaSpec @War "war"
  openAPISchemaSpecViaDeclareSchemaRef @War "war"
  openAPISchemaSpec @These "these"
  openAPISchemaSpecViaDeclareSchemaRef @These "these"
  openAPISchemaSpec @Expression "expression"
  openAPISchemaSpecViaDeclareSchemaRef @Expression "expression"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Identity Text) "identity"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Dual Text) "dual"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Semigroup.First Text) "semigroup-first"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Semigroup.Last Text) "semigroup-last"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Monoid.First Text) "monoid-first"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Monoid.Last Text) "monoid-last"
  openAPISchemaSpecAndViaDeclareSchemaRef @(Const Text Void) "const"
  openAPISchemaSpec @Overlap "overlap"
  -- Not covered because openapi3 has no 'OpenAPI.ToSchema' instance for them:
  -- Ordering, JSON.Value, Monoid.First, Monoid.Last, Const, DiffTime
  describe "ToSchema equivalence" $ do
    -- Primitives and numerics
    openAPIToSchemaEquivalenceSpec @Bool
    openAPIToSchemaEquivalenceSpec @Char
    openAPIToSchemaEquivalenceSpec @Text
    openAPIToSchemaEquivalenceSpec @LT.Text
    openAPIToSchemaEquivalenceSpec @String
    openAPIToSchemaEquivalenceSpec @Scientific
    openAPINamedSchemaEquivalenceSpecVia doubleCodec
    openAPINamedSchemaEquivalenceSpecVia floatCodec
    -- Matching this needs changes to how 'KeyValueCodec' is named and rendered.
    xdescribe "doesn't hold: codec is unnamed, has additionalProperties and no description" $
      openAPIToSchemaEquivalenceSpec @JSON.Object
    openAPIToSchemaEquivalenceSpec @Int
    openAPIToSchemaEquivalenceSpec @Int8
    openAPIToSchemaEquivalenceSpec @Int16
    -- The codec documents the range with minimum and maximum, so a format would be redundant.
    xdescribe "doesn't hold: codec has no int32 format" $
      openAPIToSchemaEquivalenceSpec @Int32
    xdescribe "doesn't hold: codec has no int64 format" $
      openAPIToSchemaEquivalenceSpec @Int64
    openAPIToSchemaEquivalenceSpec @Integer
    openAPIToSchemaEquivalenceSpec @Word
    openAPIToSchemaEquivalenceSpec @Word8
    openAPIToSchemaEquivalenceSpec @Word16
    -- See 'Int32' above.
    xdescribe "doesn't hold: codec has no int32 format" $
      openAPIToSchemaEquivalenceSpec @Word32
    xdescribe "doesn't hold: codec has no int64 format" $
      openAPIToSchemaEquivalenceSpec @Word64
    -- The default, 'False', so both schemas mean the same thing.
    xdescribe "doesn't hold: codec lacks exclusiveMinimum False" $
      openAPIToSchemaEquivalenceSpec @Natural
    -- Containers and wrappers
    -- The codec does accept null, so its schema is the accurate one.
    xdescribe "doesn't hold: codec sets nullable True" $
      openAPIToSchemaEquivalenceSpec @(Maybe Text)
    -- Naming it like openapi3 does would need Typeable constraints on the instance.
    xdescribe "doesn't hold: codec is unnamed" $
      openAPIToSchemaEquivalenceSpec @(Either Bool Text)
    openAPIToSchemaEquivalenceSpec @[Text]
    openAPIToSchemaEquivalenceSpec @(Vector Text)
    openAPIToSchemaEquivalenceSpec @(NonEmpty Text)
    -- The codec removes duplicates instead of rejecting them, so this would
    -- document a check that decoding doesn't do.
    xdescribe "doesn't hold: codec lacks uniqueItems True" $
      openAPIToSchemaEquivalenceSpec @(Set Text)
    openAPIToSchemaEquivalenceSpec @(Map Text Int)
    openAPIToSchemaEquivalenceSpec @(Identity Text)
    openAPIToSchemaEquivalenceSpec @(Dual Text)
    openAPIToSchemaEquivalenceSpec @(Semigroup.First Text)
    openAPIToSchemaEquivalenceSpec @(Semigroup.Last Text)
    -- Time
    openAPIToSchemaEquivalenceSpec @Day
    openAPIToSchemaEquivalenceSpec @UUID
    -- openapi3 gives these made-up formats that tools don't recognise:
    -- "yyyy-mm-ddThh:MM:ss" and "hh:MM:ss".  OpenAPI 3.0 only defines the
    -- "date-time" format for times, which always has an offset, and these
    -- have none, so the codec gives them no format.  The schema's name and
    -- example still show what the string looks like.
    xdescribe "doesn't hold: codec has no format, openapi3 has \"yyyy-mm-ddThh:MM:ss\"" $
      openAPIToSchemaEquivalenceSpec @LocalTime
    -- openapi3 gives it the made-up format "yyyy-mm-ddThh:MM:ssZ".  aeson
    -- writes it with a "Z" offset, and parses any offset, which is what
    -- OpenAPI 3.0's "date-time" format means, so the codec uses that.
    xdescribe "doesn't hold: codec has format \"date-time\", openapi3 has \"yyyy-mm-ddThh:MM:ssZ\"" $
      openAPIToSchemaEquivalenceSpec @UTCTime
    -- See 'LocalTime' above.
    xdescribe "doesn't hold: codec has no format, openapi3 has \"hh:MM:ss\"" $
      openAPIToSchemaEquivalenceSpec @TimeOfDay
    openAPIToSchemaEquivalenceSpec @ZonedTime
    openAPIToSchemaEquivalenceSpec @NominalDiffTime
    -- Records with openapi3's generic instances
    openAPIToSchemaEquivalenceSpec @GenericRecord
    openAPIToSchemaEquivalenceSpec @GenericOptionalRecord
    -- The field does accept null, so its schema is the accurate one, as for 'Maybe'.
    xdescribe "doesn't hold: codec sets nullable True on the or-null field" $
      openAPIToSchemaEquivalenceSpec @GenericOptionalOrNullRecord
  openAPIDocCompositionSpec
  describe "a codec that decodes nothing" $
    it "documents an object with keys and a discriminated union without choices as not anything, with why" $
      let c = object "Pair" ((,) <$> requiredField' "a" .= fst <*> objectCodec .= snd) :: JSONCodec (Text, NoChoice)
          s = openAPISchemaOf c
       in (OpenAPI._schemaNot s, OpenAPI._schemaDescription s)
            `shouldBe` (Just (OpenAPI.Inline mempty), either (Just . renderDocError) (const Nothing) (documentCodec c))
  describe "voidCodec" $
    it "documents no value as not anything" $
      OpenAPI._schemaNot (openAPISchemaOf voidCodec) `shouldBe` Just (OpenAPI.Inline mempty)
  describe "realCodec" $
    it "documents the values that aren't finite that a Double allows as a string enum" $
      fmap (map (inlineField OpenAPI._schemaEnum)) (OpenAPI._schemaOneOf (openAPISchemaOf (realCodec FloatingTypeDouble (NonFiniteOptions True True) emptyBounds)))
        `shouldBe` Just [Nothing, Just ["NaN", "Infinity", "-Infinity"]]

-- | How documentation composes when codecs are wrapped in more than one doc.
--
-- "Inner" is the doc closest to the value codec, "outer" the one applied around it.
openAPIDocCompositionSpec :: Spec
openAPIDocCompositionSpec =
  describe "doc composition" $ do
    it "puts the outer description before the inner one" $
      OpenAPI._schemaDescription (openAPISchemaOf ((textCodec <?> "inner") <?> "outer"))
        `shouldBe` Just "outer\ninner"
    it "uses the outer title" $
      OpenAPI._schemaTitle (openAPISchemaOf (withTitle "outer" (withTitle "inner" textCodec)))
        `shouldBe` Just "outer"
    it "uses the outer example" $
      OpenAPI._schemaExample (openAPISchemaOf (withExample "outer" (withExample "inner" textCodec)))
        `shouldBe` Just "outer"
    -- OpenAPI 3.0 defines "date" and "date-time"; time formats without an
    -- offset have no format there.
    let formatAndExample s = (OpenAPI._schemaFormat s, OpenAPI._schemaExample s)
    it "documents the format of a string" $
      OpenAPI._schemaFormat (openAPISchemaOf (codec @Day))
        `shouldBe` Just "date"
    it "documents a UTCTime as a date-time" $
      formatAndExample (openAPISchemaOf (codec @UTCTime))
        `shouldBe` (Just "date-time", Just "2016-07-22T00:00:00Z")
    it "documents a LocalTime with only its example" $
      formatAndExample (openAPISchemaOf (codec @LocalTime))
        `shouldBe` (Nothing, Just "2016-07-22T07:40:00")
    it "documents a TimeOfDay with only its example" $
      formatAndExample (openAPISchemaOf (codec @TimeOfDay))
        `shouldBe` (Nothing, Just "12:33:15")
    -- Integers get no format, as minimum and maximum already document their range.
    let formatAndRange s = (OpenAPI._schemaFormat s, OpenAPI._schemaMinimum s, OpenAPI._schemaMaximum s)
    it "documents an Int8 with only its range" $
      formatAndRange (openAPISchemaOf (codec @Int8))
        `shouldBe` (Nothing, Just (-128), Just 127)
    it "documents an Int16 with only its range" $
      formatAndRange (openAPISchemaOf (codec @Int16))
        `shouldBe` (Nothing, Just (-32768), Just 32767)
    it "documents a Word8 with only its range" $
      formatAndRange (openAPISchemaOf (codec @Word8))
        `shouldBe` (Nothing, Just 0, Just 255)
    it "documents a Word16 with only its range" $
      formatAndRange (openAPISchemaOf (codec @Word16))
        `shouldBe` (Nothing, Just 0, Just 65535)
    it "documents a Word32 with only its range" $
      formatAndRange (openAPISchemaOf (codec @Word32))
        `shouldBe` (Nothing, Just 0, Just 4294967295)
    it "documents an Int64 with only its range" $
      formatAndRange (openAPISchemaOf (codec @Int64))
        `shouldBe` (Nothing, Just (-9223372036854775808), Just 9223372036854775807)
    it "documents an Int with only its range" $
      formatAndRange (openAPISchemaOf (codec @Int))
        `shouldBe` (Nothing, Just (fromIntegral (minBound :: Int)), Just (fromIntegral (maxBound :: Int)))
    it "documents the multipleOf of number bounds" $
      OpenAPI._schemaMultipleOf (openAPISchemaOf (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-2))) emptyBounds)) :: JSONCodec Scientific))
        `shouldBe` Just 0.01
    it "documents the multipleOf of integer bounds" $
      OpenAPI._schemaMultipleOf (openAPISchemaOf (integralCodecWith IntegralTypeInteger emptyBounds (Just 10)))
        `shouldBe` Just 10
    it "documents the bounds of a bounded list" $
      let s = openAPISchemaOf (listWithBoundsCodec (Bounds (Just 2) (Just 5)) textCodec)
       in (OpenAPI._schemaMinItems s, OpenAPI._schemaMaxItems s) `shouldBe` (Just 2, Just 5)
    it "does not document missing array bounds" $
      let s = openAPISchemaOf (listCodec textCodec)
       in (OpenAPI._schemaMinItems s, OpenAPI._schemaMaxItems s) `shouldBe` (Nothing, Nothing)
    it "documents that a non-empty list has at least one item" $
      OpenAPI._schemaMinItems (openAPISchemaOf (nonEmptyCodec textCodec))
        `shouldBe` Just 1
    it "keeps docs of different kinds" $
      let s = openAPISchemaOf (withExample "e" (withTitle "t" textCodec <?> "d"))
       in (OpenAPI._schemaExample s, OpenAPI._schemaTitle s, OpenAPI._schemaDescription s)
            `shouldBe` (Just "e", Just "t", Just "d")
    it "puts a field's doc before the doc of its value" $
      let c = object "Field" (requiredFieldWith "key" (textCodec <?> "value doc") "field doc")
       in case toList (OpenAPI._schemaProperties (openAPISchemaOf c)) of
            [OpenAPI.Inline p] -> OpenAPI._schemaDescription p `shouldBe` Just "field doc\nvalue doc"
            ps -> expectationFailure $ "Expected one inline property, got: " <> show ps

    describe "field docs on named types" $ do
      -- A named type's property is a '$ref', and OpenAPI 3.0 ignores anything
      -- next to a '$ref', so a field's own doc goes on an 'allOf' around it.
      let dayRef = OpenAPI.Ref (OpenAPI.Reference "Day")
      it "puts a field's doc on an allOf around the reference" $
        openAPIPropertiesOf (object "Field" (requiredFieldWith "key" (codec @Day) "field doc"))
          `shouldBe` [OpenAPI.Inline mempty {OpenAPI._schemaDescription = Just "field doc", OpenAPI._schemaAllOf = Just [dayRef]}]
      it "leaves the named type's definition alone" $
        let (defs, _) = openAPIDeclarationOf (object "Field" (requiredFieldWith "key" (codec @Day) "field doc"))
         in (\s -> (OpenAPI._schemaDescription s, OpenAPI._schemaFormat s)) <$> lookup "Day" (Exts.toList defs)
              `shouldBe` Just (Nothing, Just "date")
      it "keeps a field's doc for a time type" $
        openAPIPropertiesOf (object "Field" (requiredFieldWith "key" (codec @UTCTime) "when"))
          `shouldBe` [OpenAPI.Inline mempty {OpenAPI._schemaDescription = Just "when", OpenAPI._schemaAllOf = Just [OpenAPI.Ref (OpenAPI.Reference "UTCTime")]}]
      it "puts a field's default on an allOf around the reference" $
        openAPIPropertiesOf (object "Field" (optionalFieldWithDefaultWith' "key" (named "Name" textCodec) "dflt"))
          `shouldBe` [OpenAPI.Inline mempty {OpenAPI._schemaDefault = Just "dflt", OpenAPI._schemaAllOf = Just [OpenAPI.Ref (OpenAPI.Reference "Name")]}]
      it "leaves an undocumented field as a plain reference" $
        openAPIPropertiesOf (object "Field" (requiredFieldWith' "key" (codec @Day)))
          `shouldBe` [dayRef]

    describe "named schemas" $ do
      -- Every named schema is declared once, the root's own included, and
      -- every use of it is a '$ref'.
      let dayRef = OpenAPI.Ref (OpenAPI.Reference "Day")
          nullableRef r = mempty {OpenAPI._schemaAllOf = Just [r], OpenAPI._schemaNullable = Just True}
      it "declares the definition of a named root" $
        let (defs, _) = openAPIDeclarationOf (codec @Day)
         in OpenAPI._schemaFormat <$> lookup "Day" (Exts.toList defs)
              `shouldBe` Just (Just "date")
      -- OpenAPI 3.0 ignores anything next to a '$ref', so 'nullable' goes on
      -- an 'allOf' around it.
      it "puts nullable on an allOf around the reference" $
        openAPISchemaOf (maybeCodec (codec @Day))
          `shouldBe` nullableRef dayRef
      it "puts nullable on an allOf around a reference to a schema that refers to itself" $
        let (defs, _) = openAPIDeclarationOf nodeCodec
         in fmap (toList . OpenAPI._schemaProperties) (lookup "Node" (Exts.toList defs))
              `shouldBe` Just [OpenAPI.Inline (nullableRef (OpenAPI.Ref (OpenAPI.Reference "Node")))]
      it "lists the choices of a discriminated union in the order of their values" $
        let (defs, _) = openAPIDeclarationOf (codec @Expression)
            ref = OpenAPI.Ref . OpenAPI.Reference
         in (OpenAPI._schemaOneOf =<< lookup "Expression" (Exts.toList defs))
              `shouldBe` Just [ref "LiteralExpression", ref "ProductExpression", ref "SumExpression"]

    describe "unions" $ do
      -- A choice is only combined with the other ones when combining it
      -- loses nothing.
      let innerUnion = disjointEitherCodec textCodec boolCodec
          choicesOf :: JSONCodec a -> [OpenAPI.Referenced OpenAPI.Schema]
          choicesOf c = fromMaybe [] (OpenAPI._schemaOneOf (openAPISchemaOf c))
      it "adds the choices of a choice that is a union with nothing else" $
        length (choicesOf (disjointEitherCodec boolCodec innerUnion)) `shouldBe` 3
      it "keeps the docs of a choice that is a union" $
        map (inlineField OpenAPI._schemaDescription) (choicesOf (disjointEitherCodec boolCodec (innerUnion <?> "inner")))
          `shouldBe` [Nothing, Just "inner"]
      it "keeps a choice that is a nullable union" $
        map (inlineField OpenAPI._schemaNullable) (choicesOf (disjointEitherCodec boolCodec (maybeCodec innerUnion)))
          `shouldBe` [Nothing, Just True]
      it "keeps the docs of a choice that is a literal" $
        map (inlineField OpenAPI._schemaDescription) (choicesOf (disjointEitherCodec (literalTextCodec "a" <?> "doc a") (literalTextCodec "b")))
          `shouldBe` [Just "doc a", Nothing]

-- | A field of an inline schema, or 'Nothing' for a '$ref'.
inlineField :: (OpenAPI.Schema -> Maybe b) -> OpenAPI.Referenced OpenAPI.Schema -> Maybe b
inlineField f = \case
  OpenAPI.Inline s -> f s
  OpenAPI.Ref _ -> Nothing

-- | A codec of a named object that refers to itself, through a nullable field.
nodeCodec :: JSONCodec Int
nodeCodec = object "Node" $ fromMaybe 0 <$> requiredFieldWith' "next" (maybeCodec nodeCodec) .= Just

-- | The properties of the object schema that a codec documents.
openAPIPropertiesOf :: forall a. JSONCodec a -> [OpenAPI.Referenced OpenAPI.Schema]
openAPIPropertiesOf = toList . OpenAPI._schemaProperties . openAPISchemaOf

-- | The definitions and schema that a codec documents.
openAPIDeclarationOf :: forall a. JSONCodec a -> (OpenAPI.Definitions OpenAPI.Schema, OpenAPI.Schema)
openAPIDeclarationOf c =
  OpenAPI._namedSchemaSchema
    <$> OpenAPI.runDeclare (declareNamedSchemaVia c (Proxy :: Proxy a)) mempty

-- | The schema that a codec documents, without its name or definitions.
openAPISchemaOf :: forall a. JSONCodec a -> OpenAPI.Schema
openAPISchemaOf c =
  OpenAPI._namedSchemaSchema . snd $
    OpenAPI.runDeclare (declareNamedSchemaVia c (Proxy :: Proxy a)) mempty

-- | Check that the 'OpenAPI.ToSchema' instance that is defined for @a@ outside
-- of autodocodec produces exactly the same output as the codec-based one.
openAPIToSchemaEquivalenceSpec ::
  forall a.
  (HasCodec a, OpenAPI.ToSchema a) =>
  Spec
openAPIToSchemaEquivalenceSpec =
  describe ("openAPIToSchemaEquivalenceSpec @" <> nameOf @a) $ do
    -- Only the schema: the codec also declares the definition of a named
    -- type itself, where openapi3 leaves that to the caller.  The definitions
    -- are compared through 'declareSchemaRef' below.
    it "has the same declareNamedSchema" $
      let native = OpenAPI.runDeclare (OpenAPI.declareNamedSchema (Proxy :: Proxy a)) mempty
          viaCodec = OpenAPI.runDeclare (declareNamedSchemaViaCodec (Proxy :: Proxy a)) mempty
       in snd viaCodec `shouldBe` snd native
    it "has the same declareSchemaRef" $
      let native = OpenAPI.runDeclare (OpenAPI.declareSchemaRef (Proxy :: Proxy a)) mempty
          viaCodec = OpenAPI.runDeclare (OpenAPI.declareSchemaRef (Proxy :: Proxy (AutodocodecOpenApi a))) mempty
       in viaCodec `shouldBe` native

-- | Like the first half of 'openAPIToSchemaEquivalenceSpec', for a codec of a
-- type that has no 'HasCodec' instance.  The second half needs one.
openAPINamedSchemaEquivalenceSpecVia :: forall a. (OpenAPI.ToSchema a) => JSONCodec a -> Spec
openAPINamedSchemaEquivalenceSpecVia c =
  describe ("openAPIToSchemaEquivalenceSpec @" <> nameOf @a) $
    it "has the same declareNamedSchema" $
      let native = OpenAPI.runDeclare (OpenAPI.declareNamedSchema (Proxy :: Proxy a)) mempty
          viaCodec = OpenAPI.runDeclare (declareNamedSchemaVia c (Proxy :: Proxy a)) mempty
       in snd viaCodec `shouldBe` snd native

openAPISchemaSpec :: forall a. (Show a, Typeable a, GenValid a, HasCodec a) => FilePath -> Spec
openAPISchemaSpec = openAPISchemaSpecVia (codec @a) (const False)

-- | Like 'openAPISchemaSpec', for a codec, without checking the values that
-- the predicate holds for.
openAPISchemaSpecVia :: forall a. (Show a, Typeable a, GenValid a) => JSONCodec a -> (a -> Bool) -> FilePath -> Spec
openAPISchemaSpecVia c skip filePath =
  describe ("openAPISchemaSpec @" <> nameOf @a) $ do
    openAPISchemaGoldenSpecVia c filePath
    let (definitions, s) = OpenAPI.runDeclare (OpenAPI._namedSchemaSchema <$> declareNamedSchemaVia c (Proxy :: Proxy a)) mempty
    it "validates all encoded values" $
      forAllValid $ \(a :: a) ->
        let encoded = toJSONVia c a
         in -- openapi3's validator ignores 'nullable', so it rejects a null
            -- that the schema allows: see
            -- https://github.com/biocad/openapi3/issues/50.  So values that
            -- encode to a null somewhere are skipped, until it handles
            -- 'nullable'.
            not (skip a || containsNull encoded) ==> case OpenAPI.validateJSON definitions s encoded of
              [] -> pure ()
              errors ->
                expectationFailure $
                  unlines
                    [ "Generated value did not pass the OpenAPI Schema validation, but it should have",
                      unwords ["value", ppShow a],
                      unwords ["encoded", ppShow encoded],
                      unwords ["schema", ppShow s],
                      unwords ["codec", showCodecABit c],
                      show errors
                    ]

-- | Like 'openAPISchemaSpec', with only the golden test, for a type that has
-- no values to generate.
openAPISchemaSpec' :: forall a. (Typeable a, HasCodec a) => FilePath -> Spec
openAPISchemaSpec' filePath =
  describe ("openAPISchemaSpec @" <> nameOf @a) $
    openAPISchemaGoldenSpec @a filePath

openAPISchemaGoldenSpec :: forall a. (Typeable a, HasCodec a) => FilePath -> Spec
openAPISchemaGoldenSpec = openAPISchemaGoldenSpecVia (codec @a)

openAPISchemaGoldenSpecVia :: forall a. (Typeable a) => JSONCodec a -> FilePath -> Spec
openAPISchemaGoldenSpecVia c filePath = do
  let (definitions, _) = flip OpenAPI.runDeclare mempty $ do
        OpenAPI.NamedSchema mName schema <- declareNamedSchemaVia c (Proxy :: Proxy a)
        OpenAPI.declare [(fromMaybe (T.pack $ nameOf @a) mName, schema)]
        pure schema
  it "outputs the same schema as before" $
    let openAPI = mempty {_openApiComponents = mempty {_componentsSchemas = definitions}}
     in pureGoldenJSONFile
          ("test_resources/openapi-schema/" <> filePath <> ".json")
          (JSON.toJSON openAPI)

openAPISchemaSpecViaDeclareSchemaRef ::
  forall a.
  (Typeable a, HasCodec a) =>
  FilePath ->
  Spec
openAPISchemaSpecViaDeclareSchemaRef filePath =
  describe ("openAPISchemaSpecViaDeclareSchemaRef @" <> nameOf @a) $ do
    it "outputs the same schema as before" $
      let (definitions, reference) = OpenAPI.runDeclare (OpenAPI.declareSchemaRef (Proxy :: Proxy (AutodocodecOpenApi a))) mempty
          json =
            JSON.object
              [ "definitions" JSON..= definitions,
                "reference" JSON..= reference
              ]
       in pureGoldenJSONFile
            ("test_resources/openapi-schema/declareSchemaRef/" <> filePath <> ".json")
            (JSON.toJSON json)
