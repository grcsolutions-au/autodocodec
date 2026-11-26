{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.SwaggerSpec (spec) where

import Autodocodec
import Autodocodec.Swagger
import Autodocodec.Swagger.DerivingVia (AutodocodecSwagger)
import Autodocodec.TestJSON
import Autodocodec.Usage
import qualified Data.Aeson as JSON
import Data.DList (DList)
import Data.DList.DNonEmpty (DNonEmpty)
import Data.Data
import Data.Foldable (toList)
import Data.Functor.Const (Const)
import Data.Functor.Identity (Identity)
import Data.GenValidity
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
import Data.Scientific
import Data.Semigroup (Dual)
import qualified Data.Semigroup as Semigroup
import Data.Set (Set)
import Data.Swagger (Swagger (..))
import qualified Data.Swagger as Swagger
import qualified Data.Swagger.Declare as Swagger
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
import Test.Syd.Validity
import Test.Syd.Validity.Utils

spec :: Spec
spec = do
  -- Only the golden: every value encodes to null, which the property skips.
  swaggerSchemaSpec' @NullUnit "null"
  swaggerSchemaSpec' @Void "void"
  swaggerSchemaSpec' @NoChoice "no-choice"
  swaggerSchemaSpec' @(Either Void Bool) "either-void-bool"
  swaggerSchemaSpec @Bool "bool"
  swaggerSchemaSpec @Ordering "ordering"
  swaggerSchemaSpec @Char "char"
  swaggerSchemaSpec @Text "text"
  swaggerSchemaSpec @LT.Text "lazy-text"
  swaggerSchemaSpec @String "string"
  swaggerSchemaSpec @StringWithBounds "string-with-bounds"
  swaggerSchemaSpec @Scientific "scientific"
  -- Only the golden: the infinities and NaN are strings, which the number schema doesn't allow.
  swaggerSchemaGoldenSpecVia doubleCodec "double"
  swaggerSchemaGoldenSpecVia floatCodec "float"
  swaggerSchemaSpec @JSON.Object "object"
  swaggerSchemaSpec @JSON.Value "value"
  swaggerSchemaSpec @Int "int"
  swaggerSchemaSpec @Int8 "int8"
  swaggerSchemaSpec @Int16 "int16"
  swaggerSchemaSpec @Int32 "int32"
  swaggerSchemaSpec @Int64 "int64"
  swaggerSchemaSpec @Integer "integer"
  swaggerSchemaSpec @Word "word"
  swaggerSchemaSpec @Word8 "word8"
  swaggerSchemaSpec @Word16 "word16"
  swaggerSchemaSpec @Word32 "word32"
  swaggerSchemaSpec @Word64 "word64"
  swaggerSchemaSpec @Natural "natural"
  swaggerSchemaSpec @(Maybe Text) "maybe-text"
  swaggerSchemaSpec @(Either Bool Text) "either-bool-text"
  swaggerSchemaSpec @(Either (Either Bool Scientific) Text) "either-either-bool-scientific-text"
  swaggerSchemaSpec @(Vector Text) "vector-text"
  swaggerSchemaSpec @[Text] "list-text"
  swaggerSchemaSpec @(DList Text) "dlist-text"
  swaggerSchemaSpec @(NonEmpty Text) "nonempty-text"
  swaggerSchemaSpec @(DNonEmpty Text) "dnonempty-text"
  swaggerSchemaSpec @(Set Text) "set-text"
  swaggerSchemaSpec @(Map Text Int) "map-text-int"
  swaggerSchemaSpec @Day "day"
  swaggerSchemaSpec @UUID "uuid"
  swaggerSchemaSpec @LocalTime "local-time"
  swaggerSchemaSpec @UTCTime "utc-time"
  swaggerSchemaSpec @TimeOfDay "time-of-day"
  swaggerSchemaSpec' @ZonedTime "zoned-time"
  swaggerSchemaSpec @DiffTime "difftime"
  swaggerSchemaSpec @NominalDiffTime "nominal-difftime"
  swaggerSchemaSpec @Fruit "fruit"
  swaggerSchemaSpec @Shape "shape"
  swaggerSchemaSpec @Example "example"
  swaggerSchemaSpec @Derived "derived"
  swaggerSchemaSpec @Recursive "recursive"
  swaggerSchemaSpec @ListsExample "lists-example"
  swaggerSchemaSpec @OptionalFields "optional-fields"

  describe "AutodocodecSwagger" $
    it "declares the schema that the type's codec declares" $
      Swagger.runDeclare
        (Swagger.declareNamedSchema (Proxy :: Proxy (AutodocodecSwagger Example)))
        mempty
        `shouldBe` Swagger.runDeclare
          (declareNamedSchemaViaCodec (Proxy :: Proxy Example))
          mempty
  swaggerSchemaSpec @MutuallyRecursiveA "mutually-recursive"
  swaggerSchemaSpec @DocumentedNamedFields "documented-named-fields"
  swaggerSchemaSpec @Via "via"
  swaggerSchemaSpec @KeyDocs "key-docs"
  -- Only the golden: every value encodes to null, which the property skips.
  swaggerSchemaSpec' @VeryComment "very-comment"
  swaggerSchemaSpec @LegacyValue "legacy-value"
  swaggerSchemaSpec @LegacyObject "legacy-object"
  swaggerSchemaSpec @Ainur "ainur"
  swaggerSchemaSpec @War "war"
  swaggerSchemaSpec @These "these"
  swaggerSchemaSpec @Expression "expression"
  swaggerSchemaSpec @(Identity Text) "identity"
  swaggerSchemaSpec @(Dual Text) "dual"
  swaggerSchemaSpec @(Semigroup.First Text) "semigroup-first"
  swaggerSchemaSpec @(Semigroup.Last Text) "semigroup-last"
  swaggerSchemaSpec @(Monoid.First Text) "monoid-first"
  swaggerSchemaSpec @(Monoid.Last Text) "monoid-last"
  swaggerSchemaSpec @(Const Text Void) "const"
  xdescribe "does not hold because of overlap" $ swaggerSchemaSpec @Overlap "overlap"
  swaggerDocCompositionSpec
  swaggerNullableSpec
  -- Swagger 2 has no 'oneOf', so a Double is documented as a number, whatever
  -- it decodes.
  -- Swagger 2 has no 'not', so no value is documented as any value, with why
  -- as its description.
  describe "a codec that decodes nothing" $ do
    it "documents an object with keys and a discriminated union without choices as any value, with why" $
      let c = object "Pair" ((,) <$> requiredField' "a" .= fst <*> objectCodec .= snd) :: JSONCodec (Text, NoChoice)
       in swaggerSchemaOf c `shouldBe` mempty {Swagger._schemaDescription = either (Just . renderDocError) (const Nothing) (documentCodec c)}
    it "documents a void codec as any value, with why" $
      swaggerSchemaOf voidCodec `shouldBe` mempty {Swagger._schemaDescription = Just "No value can be decoded:\n  decodes nothing: it is a void codec"}
    it "documents a value that may be null or decodes nothing as null" $
      Swagger._paramSchemaType (Swagger._schemaParamSchema (swaggerSchemaOf (maybeCodec voidCodec)))
        `shouldBe` Just Swagger.SwaggerNull
  describe "realCodec" $
    it "documents a Double that decodes NaN and the infinities as a number" $
      swaggerSchemaOf (realCodec FloatingTypeDouble (NonFiniteOptions True True) emptyBounds)
        `shouldBe` swaggerSchemaOf doubleCodec

-- | How documentation composes when codecs are wrapped in more than one doc.
--
-- "Inner" is the doc closest to the value codec, "outer" the one applied around it.
swaggerDocCompositionSpec :: Spec
swaggerDocCompositionSpec =
  describe "doc composition" $ do
    it "puts the outer description before the inner one" $
      Swagger._schemaDescription (swaggerSchemaOf ((textCodec <?> "inner") <?> "outer"))
        `shouldBe` Just "outer\ninner"
    it "uses the outer title" $
      Swagger._schemaTitle (swaggerSchemaOf (withTitle "outer" (withTitle "inner" textCodec)))
        `shouldBe` Just "outer"
    it "uses the outer example" $
      Swagger._schemaExample (swaggerSchemaOf (withExample "outer" (withExample "inner" textCodec)))
        `shouldBe` Just "outer"
    -- Swagger 2 defines "date" and "date-time"; time formats without an
    -- offset have no format there.
    let formatAndExample s = (Swagger._paramSchemaFormat (Swagger._schemaParamSchema s), Swagger._schemaExample s)
    it "documents the format of a string" $
      Swagger._paramSchemaFormat (Swagger._schemaParamSchema (swaggerSchemaOf (codec @Day)))
        `shouldBe` Just "date"
    it "documents a UTCTime as a date-time" $
      formatAndExample (swaggerSchemaOf (codec @UTCTime))
        `shouldBe` (Just "date-time", Just "2016-07-22T00:00:00Z")
    it "documents a UUID as the swagger2 library does" $
      formatAndExample (swaggerSchemaOf (codec @UUID))
        `shouldBe` formatAndExample (Swagger.toSchema (Proxy :: Proxy UUID))
    it "documents a LocalTime with only its example" $
      formatAndExample (swaggerSchemaOf (codec @LocalTime))
        `shouldBe` (Nothing, Just "2016-07-22T07:40:00")
    it "documents a TimeOfDay with only its example" $
      formatAndExample (swaggerSchemaOf (codec @TimeOfDay))
        `shouldBe` (Nothing, Just "12:33:15")
    it "documents a 32 bit integer type with only its range" $
      let ps = Swagger._schemaParamSchema (swaggerSchemaOf (codec @Word32))
       in (Swagger._paramSchemaFormat ps, Swagger._paramSchemaMinimum ps, Swagger._paramSchemaMaximum ps)
            `shouldBe` (Nothing, Just 0, Just 4294967295)
    it "documents a 16 bit integer type with only its range" $
      let ps = Swagger._schemaParamSchema (swaggerSchemaOf (codec @Int16))
       in (Swagger._paramSchemaFormat ps, Swagger._paramSchemaMinimum ps, Swagger._paramSchemaMaximum ps)
            `shouldBe` (Nothing, Just (-32768), Just 32767)
    it "documents the multipleOf of number bounds" $
      Swagger._paramSchemaMultipleOf (Swagger._schemaParamSchema (swaggerSchemaOf (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-2))) emptyBounds)) :: JSONCodec Scientific)))
        `shouldBe` Just 0.01
    it "documents the multipleOf of integer bounds" $
      Swagger._paramSchemaMultipleOf (Swagger._schemaParamSchema (swaggerSchemaOf (integralCodecWith IntegralTypeInteger emptyBounds (Just 10))))
        `shouldBe` Just 10
    it "documents the bounds of a bounded list" $
      let ps = Swagger._schemaParamSchema (swaggerSchemaOf (listWithBoundsCodec (Bounds (Just 2) (Just 5)) textCodec))
       in (Swagger._paramSchemaMinItems ps, Swagger._paramSchemaMaxItems ps) `shouldBe` (Just 2, Just 5)
    it "does not document missing array bounds" $
      let ps = Swagger._schemaParamSchema (swaggerSchemaOf (listCodec textCodec))
       in (Swagger._paramSchemaMinItems ps, Swagger._paramSchemaMaxItems ps) `shouldBe` (Nothing, Nothing)
    it "documents that a non-empty list has at least one item" $
      Swagger._paramSchemaMinItems (Swagger._schemaParamSchema (swaggerSchemaOf (nonEmptyCodec textCodec)))
        `shouldBe` Just 1
    it "puts a field's doc before the doc of its value" $
      let c = object "Field" (requiredFieldWith "key" (textCodec <?> "value doc") "field doc")
       in case toList (Swagger._schemaProperties (swaggerSchemaOf c)) of
            [Swagger.Inline p] -> Swagger._schemaDescription p `shouldBe` Just "field doc\nvalue doc"
            ps -> expectationFailure $ "Expected one inline property, got: " <> show ps

    describe "field docs on named types" $ do
      -- A named type's property is a '$ref' to a definition that every use of
      -- the type shares.  Swagger 2 ignores anything next to a '$ref', and the
      -- swagger2 library's validator doesn't support wrapping it in an 'allOf',
      -- so a field's own doc isn't documented here, unlike in OpenAPI.
      let dayRef = Swagger.Ref (Swagger.Reference "Day")
      it "leaves the named type's definition alone" $
        let (defs, _) = swaggerDeclarationOf (object "Field" (requiredFieldWith "key" (codec @Day) "field doc"))
         in (\s -> (Swagger._schemaDescription s, Swagger._paramSchemaFormat (Swagger._schemaParamSchema s))) <$> lookup "Day" (Exts.toList defs)
              `shouldBe` Just (Nothing, Just "date")
      it "leaves an undocumented field as a plain reference" $
        swaggerPropertiesOf (object "Field" (requiredFieldWith' "key" (codec @Day)))
          `shouldBe` [dayRef]

    describe "named schemas" $ do
      -- Every named schema is declared once, the root's own included.
      it "declares the definition of a named root" $
        let (defs, _) = swaggerDeclarationOf (codec @Day)
         in Swagger._paramSchemaFormat . Swagger._schemaParamSchema <$> lookup "Day" (Exts.toList defs)
              `shouldBe` Just (Just "date")
      -- Swagger 2 has no 'oneOf', so a union is made from the contents of its
      -- choices, named or not.
      -- A named schema that is being inlined isn't inlined again inside itself.
      it "documents a schema that refers to itself through a nullable field" $
        let (defs, _) = swaggerDeclarationOf nodeCodec
         in fmap (toList . Swagger._schemaProperties) (lookup "Node" (Exts.toList defs))
              `shouldBe` Just [Swagger.Ref (Swagger.Reference "Node")]
      it "puts a field's default on its property" $
        let s = swaggerSchemaOf (object "Field" (optionalFieldWithDefaultWith' "key" textCodec "dflt"))
            defaultOf = Swagger._paramSchemaDefault . Swagger._schemaParamSchema
         in (defaultOf s, [defaultOf p | Swagger.Inline p <- toList (Swagger._schemaProperties s)])
              `shouldBe` (Nothing, [Just "dflt"])
      it "combines the enums of named choices of a union" $
        let c = eitherCodec (named "A" (literalTextCodec "a")) (named "B" (literalTextCodec "b"))
         in Swagger._paramSchemaEnum (Swagger._schemaParamSchema (swaggerSchemaOf c))
              `shouldBe` Just ["a", "b"]
      -- The choices of a discriminated union are combined into one object, in
      -- which the discriminator property has the values of all of them.
      it "documents the values of a discriminator" $
        let (defs, _) = swaggerDeclarationOf (codec @Expression)
            paramSchema = Swagger._schemaParamSchema
            discriminator = do
              s <- lookup "Expression" (Exts.toList defs)
              p <- lookup "type" (Exts.toList (Swagger._schemaProperties s))
              pure
                ( "type" `elem` Swagger._schemaRequired s,
                  Swagger._paramSchemaType . paramSchema <$> p,
                  Swagger._paramSchemaEnum . paramSchema <$> p
                )
         in discriminator
              `shouldBe` Just (True, Swagger.Inline (Just Swagger.SwaggerString), Swagger.Inline (Just ["literal", "product", "sum"]))
      it "documents a discriminated union with no choices as any value, with why" $
        let c = object "Empty" (discriminatedUnionCodec "type" absurd mempty) :: JSONCodec Void
         in swaggerSchemaOf c `shouldBe` mempty {Swagger._schemaDescription = either (Just . renderDocError) (const Nothing) (documentCodec c)}

-- | Swagger 2 has no 'nullable' and no 'oneOf', so a value that may be null is
-- documented as its other choice.  This is stricter than the codec, which
-- still accepts null.
swaggerNullableSpec :: Spec
swaggerNullableSpec =
  describe "nullable values" $ do
    it "documents a nullable value as its other choice" $
      swaggerSchemaOf (maybeCodec textCodec) `shouldBe` swaggerSchemaOf textCodec
    it "documents nested nullable values as the value" $
      swaggerSchemaOf (maybeCodec (maybeCodec textCodec)) `shouldBe` swaggerSchemaOf textCodec
    it "documents a nullable value with null second as its other choice" $
      swaggerSchemaOf (possiblyJointEitherCodec textCodec nullCodec) `shouldBe` swaggerSchemaOf textCodec
    it "keeps the docs of a nullable value" $
      Swagger._schemaDescription (swaggerSchemaOf (maybeCodec textCodec <?> "d"))
        `shouldBe` Just "d"
    it "documents a nullable named value as a reference" $
      swaggerPropertiesOf (object "Field" (requiredFieldWith' "key" (maybeCodec (codec @Day))))
        `shouldBe` [Swagger.Ref (Swagger.Reference "Day")]
    it "keeps a required nullable key required" $
      Swagger._schemaRequired (swaggerSchemaOf (object "Field" (requiredFieldWith' "key" (maybeCodec textCodec))))
        `shouldBe` ["key"]
    it "keeps an optional nullable key optional" $
      let s = swaggerSchemaOf (object "Field" (optionalFieldOrNullWith' "key" textCodec))
       in ( Swagger._schemaRequired s,
            [Swagger._paramSchemaType (Swagger._schemaParamSchema p) | Swagger.Inline p <- toList (Swagger._schemaProperties s)]
          )
            `shouldBe` ([], [Just Swagger.SwaggerString])

-- | A codec of a named object that refers to itself, through a nullable field.
nodeCodec :: JSONCodec Int
nodeCodec = object "Node" $ fromMaybe 0 <$> requiredFieldWith' "next" (maybeCodec nodeCodec) .= Just

-- | The properties of the object schema that a codec documents.
swaggerPropertiesOf :: forall a. JSONCodec a -> [Swagger.Referenced Swagger.Schema]
swaggerPropertiesOf = toList . Swagger._schemaProperties . swaggerSchemaOf

-- | The definitions and schema that a codec documents.
swaggerDeclarationOf :: forall a. JSONCodec a -> (Swagger.Definitions Swagger.Schema, Swagger.Schema)
swaggerDeclarationOf c =
  Swagger._namedSchemaSchema
    <$> Swagger.runDeclare (declareNamedSchemaVia c (Proxy :: Proxy a)) mempty

-- | The schema that a codec documents, without its name or definitions.
swaggerSchemaOf :: forall a. JSONCodec a -> Swagger.Schema
swaggerSchemaOf c =
  Swagger._namedSchemaSchema . snd $
    Swagger.runDeclare (declareNamedSchemaVia c (Proxy :: Proxy a)) mempty

swaggerSchemaSpec :: forall a. (Show a, Typeable a, GenValid a, HasCodec a) => FilePath -> Spec
swaggerSchemaSpec filePath =
  describe ("swaggerSchemaSpec @" <> nameOf @a) $ do
    swaggerSchemaSpec' @a filePath

    let (definitions, s) = flip Swagger.runDeclare mempty $ do
          Swagger.NamedSchema mName schema <- declareNamedSchemaViaCodec (Proxy :: Proxy a)
          Swagger.declare [(fromMaybe (T.pack $ nameOf @a) mName, schema)]
          pure schema
    it "validates all encoded values" $
      forAllValid $ \(a :: a) ->
        let encoded = toJSONViaCodec a
         in -- Swagger 2 has no 'nullable', so a value that may be null is
            -- documented as its other choice, as the swagger2 library's own
            -- 'Maybe' instance does, and the schema rejects the null that the
            -- codec writes.  So values that encode to a null somewhere are
            -- skipped.
            not (containsNull encoded) ==> case Swagger.validateJSON definitions s encoded of
              [] -> pure ()
              errors ->
                expectationFailure $
                  unlines
                    [ "Generated value did not pass the Swagger Schema validation, but it should have",
                      unwords
                        [ "value",
                          ppShow a
                        ],
                      unwords
                        [ "encoded",
                          ppShow encoded
                        ],
                      unwords
                        [ "schema",
                          ppShow s
                        ],
                      unwords
                        [ "codec",
                          showCodecABit (codec @a)
                        ],
                      show errors
                    ]

swaggerSchemaSpec' :: forall a. (Typeable a, HasCodec a) => FilePath -> Spec
swaggerSchemaSpec' = swaggerSchemaGoldenSpecVia (codec @a)

-- | Like 'swaggerSchemaSpec'', for a codec of a type that has no 'HasCodec' instance.
swaggerSchemaGoldenSpecVia :: forall a. (Typeable a) => JSONCodec a -> FilePath -> Spec
swaggerSchemaGoldenSpecVia c filePath = do
  let (definitions, _) = flip Swagger.runDeclare mempty $ do
        Swagger.NamedSchema mName schema <- declareNamedSchemaVia c (Proxy :: Proxy a)
        Swagger.declare [(fromMaybe (T.pack $ nameOf @a) mName, schema)]
        pure schema

  it "outputs the same schema as before" $
    let swagger = mempty {_swaggerDefinitions = definitions}
     in pureGoldenJSONFile
          ("test_resources/swagger-schema/" <> filePath <> ".json")
          (JSON.toJSON swagger)
