{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Autodocodec.Aeson.SchemaSpec (spec) where

import Autodocodec
import Autodocodec.Schema
import Autodocodec.Usage
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as JSON
import Data.DList (DList)
import Data.DList.DNonEmpty (DNonEmpty)
import Data.Data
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
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import Data.Int
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import Data.Maybe (fromJust, mapMaybe)
import Data.Monoid (Dual)
import qualified Data.Monoid as Monoid
import Data.Scientific
import qualified Data.Semigroup as Semigroup
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Time
import Data.UUID.Types (UUID)
import Data.Void
import Data.Word
import Numeric.Natural
import Test.QuickCheck
import Test.Syd hiding (Assertion)
import Test.Syd.Aeson
import Test.Syd.Validity
import Test.Syd.Validity.Utils

spec :: Spec
spec = do
  jsonSchemaSpec @NullUnit "null"
  jsonSchemaSpec' @Void "void"
  jsonSchemaSpec' @NoChoice "no-choice"
  jsonObjectSchemaGoldenSpec @NoChoice "no-choice"
  describe "a discriminated union without choices" $
    it "has no schema" $
      case jsonObjectSchemaViaCodec @NoChoice of
        Left (DocErrorNoChoices "type" []) -> pure ()
        d -> expectationFailure $ "Unexpected schema: " <> show d
  jsonSchemaSpec @Bool "bool"
  jsonSchemaSpec @Ordering "ordering"
  jsonSchemaSpec @Char "char"
  jsonSchemaSpec @Text "text"
  jsonSchemaSpec @LT.Text "lazy-text"
  jsonSchemaSpec @String "string"
  jsonSchemaSpec @StringWithBounds "string-with-bounds"
  jsonSchemaSpec @Scientific "scientific"
  -- NaN and the infinities are encoded, but aren't documented, so they aren't checked.
  jsonSchemaSpecVia doubleCodec (\d -> isNaN d || isInfinite d) "double"
  jsonSchemaSpecVia floatCodec (\f -> isNaN f || isInfinite f) "float"
  jsonSchemaSpec @JSON.Object "object"
  jsonSchemaSpec @JSON.Value "value"
  jsonSchemaSpec @Int "int"
  jsonSchemaSpec @Int8 "int8"
  jsonSchemaSpec @Int16 "int16"
  jsonSchemaSpec @Int32 "int32"
  jsonSchemaSpec @Int64 "int64"
  jsonSchemaSpec @Integer "integer"
  jsonSchemaSpec @Word "word"
  jsonSchemaSpec @Word8 "word8"
  jsonSchemaSpec @Word16 "word16"
  jsonSchemaSpec @Word32 "word32"
  jsonSchemaSpec @Word64 "word64"
  jsonSchemaSpec @Natural "natural"
  jsonSchemaSpec @(Maybe Text) "maybe-text"
  jsonSchemaSpec @(Either Bool Text) "either-bool-text"
  jsonSchemaSpec @(Either (Either Bool Scientific) Text) "either-either-bool-scientific-text"
  jsonSchemaSpec @[Text] "list-text"
  jsonSchemaSpec @(DList Text) "dlist-text"
  jsonSchemaSpec @(NonEmpty Text) "nonempty-text"
  jsonSchemaSpec @(DNonEmpty Text) "nonempty-text"
  jsonSchemaSpec @(Set Text) "set-text"
  jsonSchemaSpec @(Map Text Int) "map-text-ind"
  jsonSchemaSpec @Day "day"
  jsonSchemaSpec @UUID "uuid"
  jsonSchemaSpec @LocalTime "local-time"
  jsonSchemaSpec @UTCTime "utc-time"
  jsonSchemaSpec @TimeOfDay "time-of-day"
  jsonSchemaSpec @NominalDiffTime "nominal-difftime"
  jsonSchemaSpec @DiffTime "difftime"
  jsonSchemaSpec @Fruit "fruit"
  jsonSchemaSpec @Shape "shape"
  jsonSchemaSpec @Example "example"
  jsonSchemaSpec @Derived "derived"
  jsonSchemaSpec @Recursive "recursive"
  jsonSchemaSpec @ListsExample "lists-example"
  jsonSchemaSpec @MutuallyRecursiveA "mutually-recursive"
  jsonSchemaSpec @Via "via"
  jsonSchemaSpec @VeryComment "very-comment"
  jsonSchemaSpec @LegacyValue "legacy-value"
  jsonSchemaSpec @LegacyObject "legacy-object"
  jsonSchemaSpec @Ainur "ainur"
  jsonSchemaSpec @War "war"
  jsonSchemaSpec @These "these"
  jsonSchemaSpec @Expression "expression"
  jsonSchemaSpec @(Identity Text) "identity"
  jsonSchemaSpec @(Dual Text) "dual"
  jsonSchemaSpec @(Semigroup.First Text) "semigroup-first"
  jsonSchemaSpec @(Semigroup.Last Text) "semigroup-last"
  jsonSchemaSpec @(Monoid.First Text) "monoid-first"
  jsonSchemaSpec @(Monoid.Last Text) "monoid-last"
  jsonSchemaSpec @(Const Text Void) "const"
  jsonSchemaSpec @Overlap "overlap"

  jsonObjectSchemaSpec @Example "example"
  jsonObjectSchemaSpec @ListsExample "lists-example"
  jsonObjectSchemaSpec @Via "via"
  jsonObjectSchemaSpec @CommentedFields "commented-fields"
  jsonSchemaSpec @KeyDocs "key-docs"
  jsonObjectSchemaSpec @LegacyValue "legacy-value"
  jsonObjectSchemaSpec @LegacyObject "legacy-object"
  jsonObjectSchemaSpec @These "these"
  jsonObjectSchemaSpec @Expression "expression"
  jsonObjectSchemaSpec @Overlap "overlap"
  jsonSchemaSpec @OptionalFields "optional-fields"
  jsonObjectSchemaSpec @OptionalFields "optional-fields"

  describe "JSONSchema" $ do
    genValidSpec @JSONSchema
    eqSpec @JSONSchema
    xdescribe "does not hold because this property does not hold for Scientific values like -7.85483897507979979e17" $
      it "roundtrips through json and back" $
        forAllValid $ \jsonSchema ->
          -- We use the reencode version to survive the ordering change through map
          let encoded = JSON.encode (jsonSchema :: JSONSchema)
              encodedCtx = unwords ["encoded: ", show encoded]
           in context encodedCtx $ case JSON.eitherDecode encoded of
                Left err -> expectationFailure err
                Right decoded ->
                  let decodedCtx = unwords ["decoded: ", show decoded]
                   in context decodedCtx $
                        let encodedAgain = JSON.encode (decoded :: JSONSchema)
                         in encodedAgain `shouldBe` encoded
  describe "ObjectSchema" $ do
    genValidSpec @ObjectSchema
    eqSpec @ObjectSchema
    it "roundtrips through object and back" $
      forAllValid $ \objectSchema ->
        -- We use the reencode version to survive the ordering change through map
        let encoded = JSON.encode (objectSchema :: ObjectSchema)
            encodedCtx = unwords ["encoded: ", show encoded]
         in context encodedCtx $ case JSON.eitherDecode encoded of
              Left err -> expectationFailure err
              Right decoded ->
                let decodedCtx = unwords ["decoded: ", show decoded]
                 in context decodedCtx $
                      let encodedAgain = JSON.encode (decoded :: ObjectSchema)
                       in encodedAgain `shouldBe` encoded

  describe "Bounds Word" $ do
    genValidSpec @(Bounds Word)
    eqSpec @(Bounds Word)
    ordSpec @(Bounds Word)

  describe "Bounds" $ do
    genValidSpec @(Bounds Scientific)
    eqSpec @(Bounds Scientific)
    ordSpec @(Bounds Scientific)

  describe "MultipleOf" $ do
    genValidSpec @MultipleOf
    ordSpec @MultipleOf

instance GenValid JSONSchema where
  shrinkValid (JSONSchema annotations assertion) =
    [JSONSchema annotations' assertion' | (annotations', assertion') <- shrinkValid (annotations, assertion)]
  genValid = sized $ \n -> do
    (a, b) <- genSplit n
    JSONSchema <$> resize a genValid <*> resize b genValid

instance GenValid Annotations where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid DefinitionName where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance GenValid StringFormat where
  genValid = elements [minBound .. maxBound]
  shrinkValid _ = []

instance GenValid MultipleOf where
  genValid =
    oneof
      [ genValid `suchThatMap` multipleOf,
        fromJust . multipleOf . scientific 1 <$> choose (-20, 20)
      ]
  shrinkValid = mapMaybe multipleOf . shrinkValid . unMultipleOf

instance GenValid Assertion where
  shrinkValid = \case
    AnySchema -> []
    NotSchema s -> AnySchema : schemaAssertion s : (NotSchema <$> shrinkValid s)
    NullSchema -> [AnySchema]
    BoolSchema -> [AnySchema]
    StringSchema mBounds mf -> AnySchema : (uncurry StringSchema <$> shrinkValid (mBounds, mf))
    IntegerSchema mBounds mm -> AnySchema : (uncurry IntegerSchema <$> shrinkValid (mBounds, mm))
    NumberSchema mBounds mm -> AnySchema : (uncurry NumberSchema <$> shrinkValid (mBounds, mm))
    MapSchema s -> AnySchema : schemaAssertion s : (MapSchema <$> shrinkValid s)
    ArraySchema ab s -> AnySchema : schemaAssertion s : (uncurry ArraySchema <$> shrinkValid (ab, s))
    ObjectSchema os -> AnySchema : (ObjectSchema <$> shrinkValid os)
    ValueSchema v -> AnySchema : (ValueSchema <$> shrinkValid v)
    AnyOfSchema ss -> case ss of
      s :| _ -> schemaAssertion s : filter isValid (AnyOfSchema <$> shrinkValid ss)
    OneOfSchema ss -> case ss of
      s :| _ -> schemaAssertion s : filter isValid (OneOfSchema <$> shrinkValid ss)
    RefSchema name -> RefSchema <$> shrinkValid name
  genValid = sized $ \n ->
    if n <= 1
      then elements [AnySchema, NotSchema (JSONSchema mempty AnySchema), NullSchema, BoolSchema]
      else
        oneof
          [ IntegerSchema <$> genValid <*> genValid,
            StringSchema <$> genValid <*> genValid,
            NumberSchema <$> genValid <*> genValid,
            ArraySchema <$> genValid <*> resize (n - 1) genValid,
            MapSchema <$> resize (n - 1) genValid,
            NotSchema <$> resize (n - 1) genValid,
            ObjectSchema <$> resize (n - 1) genValid,
            ValueSchema <$> genValid,
            do
              (a, b, c) <- genSplit3 (n - 1)
              choice1 <- resize a genValid
              choice2 <- resize b genValid
              rest <- resize c genValid
              pure $
                AnyOfSchema $
                  choice1 :| (choice2 : rest),
            do
              (a, b, c) <- genSplit3 (n - 1)
              choice1 <- resize a genValid
              choice2 <- resize b genValid
              rest <- resize c genValid
              pure $
                OneOfSchema $
                  choice1 :| (choice2 : rest),
            RefSchema <$> genValid
          ]

instance GenValid ObjectSchema where
  shrinkValid os = case os of
    ObjectProperties ps -> ObjectProperties . InsOrdHashMap.fromList <$> shrinkValid (InsOrdHashMap.toList ps)
    ObjectAnyOfSchema ne@(s :| _) -> s : (ObjectAnyOfSchema <$> shrinkValid ne)
    ObjectOneOfSchema ne@(s :| _) -> s : (ObjectOneOfSchema <$> shrinkValid ne)
    ObjectAllOfSchema ne@(s :| _) -> s : (ObjectAllOfSchema <$> shrinkValid ne)
    ObjectNotSchema s -> s : (ObjectNotSchema <$> shrinkValid s)
  genValid = sized $ \n ->
    if n <= 1
      then pure (ObjectProperties InsOrdHashMap.empty)
      else
        oneof
          [ ObjectProperties . InsOrdHashMap.fromList <$> resize (n - 1) genValid,
            ObjectAnyOfSchema <$> resize (n - 1) genValid,
            ObjectOneOfSchema <$> resize (n - 1) genValid,
            ObjectAllOfSchema <$> resize (n - 1) genValid,
            ObjectNotSchema <$> resize (n - 1) genValid
          ]

instance GenValid PropertySchema where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

instance (GenValid a) => GenValid (Bounds a) where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

jsonObjectSchemaSpec ::
  forall a.
  ( Show a,
    Typeable a,
    GenValid a,
    HasObjectCodec a
  ) =>
  FilePath ->
  Spec
jsonObjectSchemaSpec filePath =
  describe ("jsonObjectSchemaSpec @" <> nameOf @a) $ do
    jsonObjectSchemaGoldenSpec @a filePath
    it "validates all encoded values" $
      forAllValid $ \(a :: a) ->
        let schema = documented (jsonObjectSchemaViaCodec @a)
            encoded = JSON.Object (toJSONObjectViaCodec a)
         in if validateObjectAccordingTo encoded schema
              then pure ()
              else
                expectationFailure $
                  unlines
                    [ "Generated value did not pass the JSON Schema validation, but it should have",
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
                          ppShow schema
                        ]
                    ]

-- | The golden test of 'jsonObjectSchemaSpec', and reading it back, for a
-- type that may have no values to generate.
jsonObjectSchemaGoldenSpec :: forall a. (HasObjectCodec a) => FilePath -> Spec
jsonObjectSchemaGoldenSpec filePath = do
  it "outputs the same object schema as before" $
    pureGoldenJSONFile
      ("test_resources/json-object-schema/" <> filePath <> ".json")
      (jsonObjectSchemaJSON (jsonObjectSchemaViaCodec @a))
  -- A codec that decodes nothing has no schema to read back.
  it "reads back the object schema it outputs" $
    either (const (pure ())) readsBack (jsonObjectSchemaViaCodec @a)

jsonSchemaSpec ::
  forall a.
  ( Show a,
    Typeable a,
    GenValid a,
    HasCodec a
  ) =>
  FilePath ->
  Spec
jsonSchemaSpec = jsonSchemaSpecVia (codec @a) (const False)

-- | Like 'jsonSchemaSpec', for a codec, without checking the values that the
-- predicate holds for.
jsonSchemaSpecVia ::
  forall a.
  ( Show a,
    Typeable a,
    GenValid a
  ) =>
  JSONCodec a ->
  (a -> Bool) ->
  FilePath ->
  Spec
jsonSchemaSpecVia c skip filePath =
  describe ("jsonSchemaSpec @" <> nameOf @a) $ do
    jsonSchemaGoldenSpecVia c filePath
    it "validates all encoded values" $
      forAllValid $ \(a :: a) ->
        let schema = documented (jsonSchemaVia c)
            encoded = toJSONVia c a
         in not (skip a) ==>
              if validateAccordingTo encoded schema
                then pure ()
                else
                  expectationFailure $
                    unlines
                      [ "Generated value did not pass the JSON Schema validation, but it should have",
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
                            ppShow schema
                          ]
                      ]

jsonSchemaSpec' ::
  forall a.
  (HasCodec a) =>
  FilePath ->
  Spec
jsonSchemaSpec' = jsonSchemaGoldenSpecVia (codec @a)

jsonSchemaGoldenSpecVia :: ValueCodec input output -> FilePath -> Spec
jsonSchemaGoldenSpecVia c filePath = do
  it "outputs the same schema as before" $
    pureGoldenJSONFile
      ("test_resources/json-schema/" <> filePath <> ".json")
      (jsonSchemaJSON (jsonSchemaVia c))
  -- A codec that decodes nothing has no schema to read back.
  it "reads back the schema it outputs" $
    either (const (pure ())) readsBack (jsonSchemaVia c)

-- | The schema of a codec that decodes something.
documented :: Either DocError a -> a
documented = either (error . T.unpack . renderDocError) id

-- | Check that a document reads back from its JSON as one with the same JSON.
--
-- Its JSON is compared, instead of the document, because the properties of
-- an 'ObjectAllOfSchema' are written, and read back, as one 'ObjectProperties'.
readsBack :: forall d. (ToJSON d, FromJSON d) => d -> IO ()
readsBack document =
  case JSON.fromJSON (JSON.toJSON document) of
    JSON.Error err -> expectationFailure err
    JSON.Success (decoded :: d) -> JSON.toJSON decoded `shouldBe` JSON.toJSON document
