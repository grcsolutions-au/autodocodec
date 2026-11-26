{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.ExactSpec (spec) where

import Autodocodec
import qualified Autodocodec.Aeson.Compat as Compat
import Autodocodec.Exact
import Autodocodec.Usage
import Data.Aeson (ToJSON (..))
import qualified Data.Aeson as JSON
import Data.DList (DList)
import Data.DList.DNonEmpty (DNonEmpty)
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
import Data.Monoid (Dual)
import qualified Data.Monoid as Monoid
import Data.Scientific
import qualified Data.Semigroup as Semigroup
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text.Lazy as LT
import Data.Time
import Data.UUID.Types (UUID)
import Data.Vector (Vector)
import qualified Data.Vector as Vector
import Data.Void (Void)
import Data.Word
import Numeric.Natural
import Test.Syd
import Test.Syd.Validity

spec :: Spec
spec = do
  exactCodecSpec @NullUnit
  exactCodecErrorSpec @NullUnit "null-error-string" (JSON.String "hi")
  exactCodecErrorSpec @NullUnit "null-error-number" (JSON.Number 5)
  exactCodecSpec @Bool
  exactCodecErrorSpec @Bool "bool-error-string" (JSON.String "hi")
  exactCodecErrorSpec @Bool "bool-error-number" (JSON.Number 5)
  exactCodecSpec @Ordering
  exactCodecErrorSpec @Ordering "ordering-error-string" (JSON.String "hi")
  exactCodecErrorSpec @Ordering "ordering-error-number" (JSON.Number 6)
  xdescribe "does not hold" $ exactCodecSpec @Char
  exactCodecSpec @Text
  exactCodecErrorSpec @Text "text-error-null" JSON.Null
  exactCodecErrorSpec @Text "text-error-number" (JSON.Number 7)
  exactCodecSpec @LT.Text
  exactCodecSpec @StringWithBounds
  exactCodecErrorSpec @StringWithBounds "string-with-bounds-error-too-short" (JSON.String "a")
  exactCodecErrorSpec @StringWithBounds "string-with-bounds-error-too-long" (JSON.String "aaaaaaaaaaa")
  xdescribe "does not hold" $ exactCodecSpec @String
  exactCodecSpec @Scientific
  -- NaN and the infinities are encoded, but don't decode.
  exactCodecErrorSpecVia doubleCodec "double-error-null" JSON.Null
  exactCodecErrorSpecVia doubleCodec "double-error-big" (JSON.Number (scientific 1 400))
  exactCodecErrorSpecVia doubleCodec "double-error-nan" (JSON.String "NaN")
  exactCodecErrorSpec @Scientific "scientific-error-null" JSON.Null
  exactCodecErrorSpec @Scientific "scientific-error-string" (JSON.String "hi")
  exactCodecSpec @JSON.Object
  exactCodecSpec @JSON.Value
  exactCodecSpec @Int
  -- As aeson parses 1E10000 from text: a literal would be the coefficient
  -- 10 ^ 10000 with an exponent of 0.
  exactCodecErrorSpec @Int "int-error-unsafe" (JSON.Number (scientific 1 10000))
  exactCodecErrorSpec @Integer "integer-error-unsafe" (JSON.Number (scientific 1 10000))
  exactCodecSpec @Int8
  exactCodecErrorSpec @Int8 "int8-error-200" (JSON.Number 200)
  exactCodecErrorSpec @Int8 "int8-error-fraction" (JSON.Number 1.5)
  exactCodecErrorSpecVia (integralCodecWith IntegralTypeInt (Bounds (Just 2) (Just 4)) Nothing) "int-with-bounds-error-5" (JSON.Number 5)
  exactCodecSpec @Int16
  exactCodecSpec @Int32
  exactCodecSpec @Int64
  exactCodecSpec @Integer
  exactCodecSpec @Word
  exactCodecSpec @Word8
  exactCodecSpec @Word16
  exactCodecSpec @Word32
  exactCodecSpec @Word64
  exactCodecSpec @Natural
  exactCodecErrorSpec @Natural "natural-error-negative" (JSON.Number (-3))
  exactCodecSpec @(Maybe Text)
  exactCodecSpec @(Either Bool Text)
  exactCodecSpec @(Either (Either Bool Scientific) Text)
  exactCodecSpec @(Vector Text)
  exactCodecSpec @[Text]
  exactCodecErrorSpec @[Text] "list-text-number" (JSON.Array (Vector.fromList [JSON.String "hi", JSON.Number 5]))
  exactCodecSpec @(DList Text)
  exactCodecSpec @(NonEmpty Text)
  exactCodecErrorSpec @(NonEmpty Text) "non-empty-text-empty" (JSON.Array mempty)
  exactCodecSpec @(DNonEmpty Text)
  exactCodecSpec @(Set Text)
  exactCodecSpec @(Map Text Int)
  exactCodecSpec @Day
  exactCodecSpec @UUID
  exactCodecErrorSpec @UUID "uuid-error-not-a-uuid" (JSON.String "x")
  exactCodecSpec @LocalTime
  exactCodecSpec @UTCTime
  exactCodecSpec @TimeOfDay
  exactCodecSpec @DiffTime
  exactCodecSpec @NominalDiffTime
  exactCodecSpec @Fruit
  exactCodecSpec @Shape
  exactCodecSpec @Example
  exactCodecErrorSpec @Example "example-error-string" (JSON.String "hi")
  exactCodecErrorSpec @Example "example-error-missing-required" (JSON.Object (Compat.fromList []))
  exactCodecErrorSpec @Example "example-error-context-field" (JSON.Object (Compat.fromList [("text", JSON.Number 5)]))
  exactCodecSpec @Derived
  exactCodecSpec @Recursive
  exactCodecErrorSpec @Recursive "recursive-error-long-context" (JSON.Object (Compat.fromList [("recurse", JSON.Object (Compat.fromList [("recurse", JSON.String "hi")]))]))
  exactCodecWarningsSpec @Recursive "recursive-error-unrecognised" (JSON.Object (Compat.fromList [("recurse", JSON.Object (Compat.fromList [("recurse", JSON.Number 5), ("foo", JSON.Null)])), ("bar", JSON.Null), ("baz", JSON.Null)]))
  exactCodecSpec @ListsExample
  exactCodecSpec @OptionalFields

  describe "parseExactJSONObjectViaCodec" $ do
    it "parses an object that the codec encoded" $
      forAllValid $ \(a :: Example) ->
        parseExactJSONObjectViaCodec (toJSONObjectViaCodec a) `shouldBe` Right (a, [])

    it "says which required key is missing, and where" $
      ( parseExactJSONObjectViaCodec (Compat.fromList []) ::
          Either ExactParseError (Example, [ExactParseWarning])
      )
        `shouldBe` Left
          ExactParseError
            { exactParseErrorMessage = ExactParseErrorMissingRequiredKey "text" (Compat.fromList []),
              exactParseErrorContext = ExactParseContext []
            }

  describe "parseExactJSONObjectVia" $
    it "parses an object that the codec encoded" $
      forAllValid $ \(a :: Example) ->
        parseExactJSONObjectVia (objectCodec @Example) (toJSONObjectViaCodec a)
          `shouldBe` Right (a, [])

  describe "ExactParseContext" $ do
    it "appends the pieces of both contexts, outermost first" $
      ExactParseContext [ExactParseContextPieceArrayIndex 0]
        <> ExactParseContext [ExactParseContextPieceArrayIndex 1]
        `shouldBe` ExactParseContext
          [ ExactParseContextPieceArrayIndex 0,
            ExactParseContextPieceArrayIndex 1
          ]

    it "is empty when it has no pieces" $
      (mempty :: ExactParseContext) `shouldBe` ExactParseContext []
  exactCodecSpec @MutuallyRecursiveA
  exactCodecSpec @Via
  exactCodecSpec @VeryComment
  exactCodecSpec @LegacyValue
  exactCodecSpec @LegacyObject
  exactCodecSpec @Ainur
  exactCodecSpec @War
  exactCodecSpec @These
  exactCodecErrorSpec @These "these-error-missing-discriminator" (JSON.Object (Compat.fromList [("this", JSON.String "hi")]))
  exactCodecErrorSpec @These "these-error-unknown-discriminator" (JSON.Object (Compat.fromList [("type", JSON.String "huh")]))
  exactCodecErrorSpec @These "these-error-invalid-discriminator" (JSON.Object (Compat.fromList [("type", JSON.Number 5)]))
  exactCodecSpec @Expression
  exactCodecSpec @(Identity Text)
  exactCodecSpec @(Dual Text)
  exactCodecSpec @(Semigroup.First Text)
  exactCodecSpec @(Semigroup.Last Text)
  exactCodecSpec @(Monoid.First Text)
  exactCodecSpec @(Monoid.Last Text)
  exactCodecSpec @(Const Text Void)
  exactCodecSpec @Overlap
  exactCodecErrorSpec @Day "day-error-not-a-date" (JSON.String "tomorrow")
  exactCodecErrorSpec @(Either Bool Text) "either-bool-text-error-neither" (JSON.Object mempty)
  describe "voidCodec" $
    it "parses no value" $
      map (either (Just . exactParseErrorMessage) (const Nothing) . parseExactJSONVia voidCodec) [JSON.Null, JSON.Number 1]
        `shouldBe` [Just ExactParseErrorVoid, Just ExactParseErrorVoid]
  describe "number bounds" $ do
    let parsed :: ValueCodec void a -> JSON.Value -> Maybe a
        parsed c = either (const Nothing) (Just . fst) . parseExactJSONVia c
    it "parses an integer that is a multiple of its multipleOf" $
      parsed (integralCodecWith IntegralTypeInteger emptyBounds (Just 10)) (JSON.Number 20)
        `shouldBe` Just 20
    it "does not parse an integer that is not a multiple of its multipleOf" $
      parsed (integralCodecWith IntegralTypeInteger emptyBounds (Just 10)) (JSON.Number 7)
        `shouldBe` Nothing
    it "does not parse a number that is not a multiple of its multipleOf" $
      parsed (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-1))) emptyBounds)) :: JSONCodec Scientific) (JSON.Number 1.25)
        `shouldBe` Nothing
    it "does not parse an infinity" $
      parsed doubleCodec (JSON.String "-Infinity") `shouldBe` Nothing
    it "parses NaN when the codec allows it" $
      fmap isNaN (parsed (realCodec FloatingTypeDouble (NonFiniteOptions True False) emptyBounds) (JSON.String "NaN"))
        `shouldBe` Just True
    it "does not parse NaN" $
      parsed doubleCodec (JSON.String "NaN") `shouldBe` Nothing
  describe "integer types" $ do
    let parsed :: ValueCodec void a -> JSON.Value -> Maybe a
        parsed c = either (const Nothing) (Just . fst) . parseExactJSONVia c
    it "parses an integer within the range of its type" $
      parsed (codec @Int16) (JSON.Number 32767)
        `shouldBe` Just 32767
    it "does not parse an integer outside the range of its type" $
      parsed (codec @Int16) (JSON.Number 32768)
        `shouldBe` Nothing
  describe "array bounds" $ do
    let c = listWithBoundsCodec (Bounds (Just 1) (Just 2)) (codec @Int)
        parsed xs = either (const Nothing) (Just . fst) $ parseExactJSONVia c (toJSON (xs :: [Int]))
    it "parses lists with as many items as the bounds allow" $ do
      parsed [1] `shouldBe` Just [1]
      parsed [1, 2] `shouldBe` Just [1, 2]
    it "does not parse a list with fewer items than the lower bound" $
      parsed [] `shouldBe` Nothing
    it "does not parse a list with more items than the upper bound" $
      parsed [1, 2, 3] `shouldBe` Nothing

exactCodecErrorSpec ::
  forall a.
  (HasCodec a) =>
  FilePath ->
  JSON.Value ->
  Spec
exactCodecErrorSpec filePath encoded =
  it "shows the same error as before" $
    goldenStringFile ("test_resources/exact-error/" <> filePath <> ".txt") $ do
      case parseExactJSONViaCodec encoded of
        Left err -> pure $ prettyExactParseError err
        Right (_ :: a, _) -> expectationFailure "Should not have succeeded."

-- | Like 'exactCodecErrorSpec', for a codec of a type that has no 'HasCodec' instance.
exactCodecErrorSpecVia :: JSONCodec a -> FilePath -> JSON.Value -> Spec
exactCodecErrorSpecVia c filePath encoded =
  it "shows the same error as before" $
    goldenStringFile ("test_resources/exact-error/" <> filePath <> ".txt") $ do
      case parseExactJSONVia c encoded of
        Left err -> pure $ prettyExactParseError err
        Right _ -> expectationFailure "Should not have succeeded."

exactCodecWarningsSpec ::
  forall a.
  (HasCodec a) =>
  FilePath ->
  JSON.Value ->
  Spec
exactCodecWarningsSpec filePath encoded =
  it "shows the same error as before" $
    goldenStringFile ("test_resources/exact-error/" <> filePath <> ".txt") $ do
      case parseExactJSONViaCodec encoded of
        Left err -> expectationFailure $ prettyExactParseError err
        Right (_ :: a, ws) -> case ws of
          [] -> expectationFailure "Should have had warnings."
          _ -> pure $ unlines $ map prettyExactParseWarning ws

exactCodecSpec :: forall a. (Show a, Eq a, GenValid a, ToJSON a, HasCodec a) => Spec
exactCodecSpec = do
  it "roundtrips through json" $
    forAllValid $ \(a :: a) ->
      let encoded = toJSONViaCodec a
          errOrDecoded = parseExactJSONViaCodec encoded
          ctx =
            unlines
              [ "Encoded to this value:",
                ppShow encoded,
                "with this codec",
                showCodecABit (codec @a)
              ]
       in context ctx $ case errOrDecoded of
            Left err -> expectationFailure $ prettyExactParseError err
            Right (actual, warnings) -> do
              actual `shouldBe` a
              warnings `shouldBe` []
  it "roundtrips through json and back" $
    forAllValid $ \(a :: a) ->
      let encoded = toJSONViaCodec a
          errOrDecoded = parseExactJSONViaCodec encoded
          ctx =
            unlines
              [ "Encoded to this value:",
                ppShow encoded,
                "with this codec",
                showCodecABit (codec @a)
              ]
       in context ctx $ case errOrDecoded of
            Left err -> expectationFailure $ prettyExactParseError err
            Right (actual, warnings) -> do
              warnings `shouldBe` []
              JSON.toJSON (actual :: a) `shouldBe` toJSONViaCodec a
