{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.Yaml.SchemaSpec (spec) where

import Autodocodec
import Autodocodec.Schema (jsonObjectSchemaViaCodec, jsonSchemaViaCodec)
import Autodocodec.Usage
import Autodocodec.Yaml
import qualified Data.Aeson as JSON
import Data.Data
import Data.Int
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Scientific
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text.Lazy as LT
import Data.Time
import Data.Void
import Data.Word
import Numeric.Natural
import Test.Syd
import Test.Syd.Validity.Utils
import Text.Colour

spec :: Spec
spec = do
  yamlSchemaSpec @NullUnit "null"
  yamlSchemaSpec @Bool "bool"
  yamlSchemaSpec @Void "void"
  yamlSchemaSpec @(Either Void Bool) "either-void-bool"
  yamlSchemaSpec @Ordering "ordering"
  yamlSchemaSpec @Char "char"
  yamlSchemaSpec @Text "text"
  yamlSchemaSpec @LT.Text "lazy-text"
  yamlSchemaSpec @String "string"
  yamlSchemaSpec @StringWithBounds "string-with-bounds"
  yamlSchemaSpec @Scientific "scientific"
  yamlSchemaSpecVia doubleCodec "double"
  yamlSchemaSpecVia floatCodec "float"
  yamlSchemaSpec @JSON.Object "object"
  yamlSchemaSpec @JSON.Value "value"
  yamlSchemaSpec @Int "int"
  yamlSchemaSpec @Int8 "int8"
  yamlSchemaSpec @Int16 "int16"
  yamlSchemaSpec @Int32 "int32"
  yamlSchemaSpec @Int64 "int64"
  yamlSchemaSpec @Integer "integer"
  yamlSchemaSpec @Word "word"
  yamlSchemaSpec @Word8 "word8"
  yamlSchemaSpec @Word16 "word16"
  yamlSchemaSpec @Word32 "word32"
  yamlSchemaSpec @Word64 "word64"
  yamlSchemaSpec @Natural "natural"
  yamlSchemaSpec @(Maybe Text) "maybe-text"
  yamlSchemaSpec @(Either Bool Text) "either-bool-text"
  yamlSchemaSpec @(Either (Either Bool Scientific) Text) "either-either-bool-scientific-text"
  yamlSchemaSpec @[Text] "list-text"
  yamlSchemaSpec @(NonEmpty Text) "nonempty-text"
  yamlSchemaSpec @(Set Text) "set-text"
  yamlSchemaSpec @(Map Text Int) "map-text-int"
  yamlSchemaSpec @Day "day"
  yamlSchemaSpec @LocalTime "local-time"
  yamlSchemaSpec @UTCTime "utc-time"
  yamlSchemaSpec @TimeOfDay "time-of-day"
  yamlSchemaSpec @ZonedTime "zoned-time"
  yamlSchemaSpec @DiffTime "difftime"
  yamlSchemaSpec @NominalDiffTime "nominal-difftime"
  yamlSchemaSpec @Fruit "fruit"
  yamlSchemaSpec @Shape "shape"
  yamlSchemaSpec @Example "example"
  yamlSchemaSpec @Derived "derived"
  yamlSchemaSpec @Recursive "recursive"
  yamlSchemaSpec @ListsExample "lists-example"
  yamlSchemaSpec @MutuallyRecursiveA "mutually-recursive"
  yamlSchemaSpec @Via "via"
  yamlSchemaSpec @VeryComment "very-comment"
  yamlSchemaSpec @LegacyValue "legacy-value"
  yamlSchemaSpec @LegacyObject "legacy-object"
  yamlSchemaSpec @Ainur "ainur"
  yamlSchemaSpec @War "war"
  yamlSchemaSpec @These "these"
  yamlSchemaSpec @Expression "expression"
  yamlSchemaSpec @MultilineDefault "multiline-default"
  yamlSchemaSpec @Overlap "overlap"

  yamlObjectSchemaSpec @Example "example"
  yamlObjectSchemaSpec @ListsExample "lists-example"
  yamlObjectSchemaSpec @Via "via"
  yamlObjectSchemaSpec @CommentedFields "commented-fields"
  yamlSchemaSpec @KeyDocs "key-docs"
  yamlObjectSchemaSpec @LegacyValue "legacy-value"
  yamlObjectSchemaSpec @LegacyObject "legacy-object"
  yamlObjectSchemaSpec @These "these"
  yamlObjectSchemaSpec @Expression "expression"
  yamlObjectSchemaSpec @Overlap "overlap"
  yamlSchemaSpec @OptionalFields "optional-fields"
  yamlObjectSchemaSpec @OptionalFields "optional-fields"

  describe "renderPlainSchemaVia" $ do
    it "shows the size and the bounds of a sized integer with narrower bounds" $
      renderPlainSchemaVia (integralCodecWith IntegralTypeInt8 (Bounds (Just 0) (Just 10)) Nothing)
        `shouldBe` "<integer> # 8 bit signed integer, between 0 and 10\n"
    it "shows the size and the bounds of a bounded double" $
      renderPlainSchemaVia (realCodec FloatingTypeDouble defaultNonFiniteOptions (Bounds $$(toFiniteLowerBoundTH 0) $$(toFiniteUpperBoundTH 1.5)))
        `shouldBe` "<number> # 64 bit floating point number, between 0.0 and 1.5\n"
    it "shows the values that aren't finite that a double allows" $
      renderPlainSchemaVia (realCodec FloatingTypeDouble (NonFiniteOptions True False) emptyBounds)
        `shouldBe` renderPlainSchemaVia (disjointEitherCodec doubleCodec (literalTextCodec "NaN"))

  describe "jsonSchemaChunks" $ do
    it "shows the bounds of an integer, but not its size" $
      renderChunksText WithoutColours (jsonSchemaChunks (jsonSchemaViaCodec @Int8))
        `shouldBe` "<integer> # between -128 and 127\n"
    -- These have no integers, numbers or times, which only the codec can say more about.
    sameAsJSONSchemaSpec @Bool
    sameAsJSONSchemaSpec @(Either Void Bool)
    sameAsJSONSchemaSpec @Ordering
    sameAsJSONSchemaSpec @Char
    sameAsJSONSchemaSpec @StringWithBounds
    sameAsJSONSchemaSpec @Scientific
    sameAsJSONSchemaSpec @JSON.Value
    sameAsJSONSchemaSpec @Integer
    sameAsJSONSchemaSpec @(Maybe Text)
    sameAsJSONSchemaSpec @(Either (Either Bool Scientific) Text)
    sameAsJSONSchemaSpec @(NonEmpty Text)
    sameAsJSONSchemaSpec @(Map Text Text)
    sameAsJSONSchemaSpec @Fruit
    sameAsJSONSchemaSpec @Shape
    sameAsJSONSchemaSpec @MutuallyRecursiveA
    sameAsJSONSchemaSpec @VeryComment
    sameAsJSONSchemaSpec @LegacyValue
    sameAsJSONSchemaSpec @Ainur
    sameAsJSONSchemaSpec @MultilineDefault
    sameObjectAsJSONSchemaSpec @CommentedFields
    sameObjectAsJSONSchemaSpec @OptionalFields

-- | Rendering the codec and rendering its 'JSONSchema' give the same schema.
sameAsJSONSchemaSpec :: forall a. (Typeable a, HasCodec a) => Spec
sameAsJSONSchemaSpec =
  it ("renders the same schema from the codec and its JSONSchema for " <> nameOf @a) $
    renderChunksText With24BitColours (jsonSchemaChunks (jsonSchemaViaCodec @a))
      `shouldBe` renderColouredSchemaViaCodec @a

-- | Like 'sameAsJSONSchemaSpec', for an object codec.
sameObjectAsJSONSchemaSpec :: forall a. (Typeable a, HasObjectCodec a) => Spec
sameObjectAsJSONSchemaSpec =
  it ("renders the same object schema from the codec and its JSONSchema for " <> nameOf @a) $
    renderChunksText With24BitColours (jsonObjectSchemaChunks (jsonObjectSchemaViaCodec @a))
      `shouldBe` renderColouredObjectSchemaViaCodec @a

yamlSchemaSpec ::
  forall a.
  ( Typeable a,
    HasCodec a
  ) =>
  FilePath ->
  Spec
yamlSchemaSpec = yamlSchemaSpecVia (codec @a)

-- | Like 'yamlSchemaSpec', for a codec of a type that has no 'HasCodec' instance.
yamlSchemaSpecVia :: forall a. (Typeable a) => JSONCodec a -> FilePath -> Spec
yamlSchemaSpecVia c filePath = do
  it ("outputs the same schema as before for " <> nameOf @a) $
    pureGoldenTextFile
      ("test_resources/yaml-schema/" <> filePath <> ".txt")
      (renderChunksText With24BitColours (schemaChunksVia c))
  it ("outputs the same plain schema as before for " <> nameOf @a) $
    pureGoldenTextFile
      ("test_resources/yaml-schema-plain/" <> filePath <> ".txt")
      (renderPlainSchemaVia c)
  it ("renders the schema's chunks in colour for " <> nameOf @a) $
    renderColouredSchemaVia c `shouldBe` renderChunksText With24BitColours (schemaChunksVia c)

yamlObjectSchemaSpec ::
  forall a.
  ( Typeable a,
    HasObjectCodec a
  ) =>
  FilePath ->
  Spec
yamlObjectSchemaSpec filePath = do
  it ("outputs the same object schema as before for " <> nameOf @a) $
    pureGoldenTextFile
      ("test_resources/yaml-object-schema/" <> filePath <> ".txt")
      (renderChunksText With24BitColours (objectSchemaChunksViaCodec @a))
  it ("outputs the same plain object schema as before for " <> nameOf @a) $
    pureGoldenTextFile
      ("test_resources/yaml-object-schema-plain/" <> filePath <> ".txt")
      (renderPlainObjectSchemaViaCodec @a)
  it ("renders the object schema's chunks in colour for " <> nameOf @a) $
    renderColouredObjectSchemaViaCodec @a `shouldBe` renderChunksText With24BitColours (objectSchemaChunksViaCodec @a)
