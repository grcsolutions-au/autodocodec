{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# OPTIONS_GHC -fno-warn-orphans #-}

module Autodocodec.CodecSpec (spec) where

import Autodocodec
import Autodocodec.IntegerExtremes
import Autodocodec.Schema
import Autodocodec.TestJSON
import Control.Exception (IOException, try)
import Control.Monad ((>=>))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encoding as JSON
import qualified Data.Aeson.RFC8785 as RFC8785
import qualified Data.Aeson.Types as JSON
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString.Lazy.Char8 as LB8
import Data.Coerce (coerce)
import Data.Either (isRight)
import Data.Functor.Identity (Identity (..))
import Data.GenValidity
import Data.GenValidity.Containers ()
import Data.GenValidity.Scientific ()
import Data.GenValidity.Text ()
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Int (Int16, Int8)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import qualified Data.Map as M
import Data.Scientific (Scientific, scientific, toRealFloat)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (Day, TimeOfDay)
import Data.Typeable
import qualified Data.Vector as V
import Data.Void (Void)
import Data.Word (Word64, Word8)
import Language.Haskell.TH.Syntax (Code, Q, runQ, unTypeCode)
import Numeric.Natural
import Test.QuickCheck ((==>))
import Test.Syd hiding (Assertion)
import Test.Syd.Validity
import Test.Syd.Validity.Utils

spec :: Spec
spec = do
  describe "Union" $ do
    genValidSpec @Union
    eqSpec @Union

  describe "singleOrNonEmptyCodec" $ do
    valueCodecRoundtripSpec @(NonEmpty Text) (singleOrNonEmptyCodec codec)
    it "encodes a one-element list as the element on its own" $
      toJSONVia (singleOrNonEmptyCodec (codec @Text)) ("hi" :| [])
        `shouldBe` JSON.String "hi"
    it "parses an element on its own as a one-element list" $
      JSON.parseMaybe (parseJSONVia (singleOrNonEmptyCodec (codec @Text))) (JSON.String "hi")
        `shouldBe` Just ("hi" :| [])

  describe "stringWithBoundsCodec" $ do
    it "parses a string within the bounds" $
      JSON.parseMaybe
        (parseJSONVia (stringWithBoundsCodec (Bounds (Just 1) (Just 4))))
        (JSON.String "hi")
        `shouldBe` Just "hi"
    it "does not parse a string longer than the upper bound" $
      JSON.parseMaybe
        (parseJSONVia (stringWithBoundsCodec (Bounds (Just 1) (Just 4))))
        (JSON.String "hello")
        `shouldBe` (Nothing :: Maybe String)
    it "does not parse a string shorter than the lower bound" $
      JSON.parseMaybe
        (parseJSONVia (stringWithBoundsCodec (Bounds (Just 2) (Just 4))))
        (JSON.String "a")
        `shouldBe` (Nothing :: Maybe String)
    it "carries its bounds into the schema" $
      rootAssertion (stringWithBoundsCodec (Bounds (Just 2) (Just 4)))
        `shouldBe` StringSchema (Bounds (Just 2) (Just 4)) Nothing

  describe "checkStringBounds" $ do
    let allows b s = isRight (checkStringBounds b s)
    it "allows only the empty string with an upper bound of 0" $ do
      allows (Bounds Nothing (Just 0)) "" `shouldBe` True
      allows (Bounds Nothing (Just 0)) "a" `shouldBe` False
    it "allows any string with a lower bound of 0" $
      allows (Bounds (Just 0) Nothing) "" `shouldBe` True
    -- The largest 'Word' doesn't fit in the 'Int' that 'T.compareLength' takes.
    it "compares a string with a bound larger than any length" $ do
      allows (Bounds Nothing (Just maxBound)) "abc" `shouldBe` True
      allows (Bounds (Just maxBound) Nothing) "abc" `shouldBe` False

  describe "the canonical form of numbers" $ do
    let encoded c = JSON.encodingToLazyByteString . toEncodingVia c
        decoded c = JSON.eitherDecode >=> JSON.parseEither (parseJSONVia c)
    it "writes a Double in the canonical form of RFC 8785" $
      map (encoded doubleCodec) [0, -0.0, 1, -5, 1.5, 1e20, 1e21, 1.5e300, 1e-6, 1e-7]
        `shouldBe` ["0", "0", "1", "-5", "1.5", "100000000000000000000", "1e+21", "1.5e+300", "0.000001", "1e-7"]
    it "writes a Float with its own digits" $
      encoded floatCodec 0.1 `shouldBe` "0.1"
    it "writes every integer type in decimal" $
      integerExtremes (encoded codec) `shouldBe` integerExtremes (LB8.pack . show)
    it "writes every integer type in decimal through a JSON value" $
      integerExtremes (JSON.encode . toJSONVia codec) `shouldBe` integerExtremes (LB8.pack . show)
    it "writes a Scientific in the canonical form of RFC 8785" $
      map (encoded scientificCodec) [5, scientific 50 (-1), scientific 1 1000000000, scientific 1 (-1000000000)]
        `shouldBe` ["5", "5", "1e+1000000000", "1e-1000000000"]
    it "writes a Scientific as aeson's encodeCanonical does" $
      forAllValid $ \(s :: Scientific) ->
        numberText NumberTextCanonical s `shouldBe` TE.decodeUtf8 (LB.toStrict (RFC8785.encodeCanonical s))
    it "writes the styles with a decimal point where they need one" $
      [map (`numberText` x) [minBound .. maxBound] | x <- [0, 5, -5, 1.5, 1e20, 1e21, -1e21, 1e-7, scientific 15 299]]
        `shouldBe` [ ["0", "0", "0.0"],
                     ["5", "5", "5.0"],
                     ["-5", "-5", "-5.0"],
                     ["1.5", "1.5", "1.5"],
                     ["100000000000000000000", "100000000000000000000", "100000000000000000000.0"],
                     ["1e+21", "1.0e+21", "1.0e+21"],
                     ["-1e+21", "-1.0e+21", "-1.0e+21"],
                     ["1e-7", "1.0e-7", "1.0e-7"],
                     ["1.5e+300", "1.5e+300", "1.5e+300"]
                   ]
    it "writes an integer as aeson does" $
      map (encoded (codec @Int)) [5, -5] `shouldBe` ["5", "-5"]
    it "reads back the Double it writes" $
      forAllValid $ \(d :: Double) ->
        not (isNaN d || isInfinite d) ==> decoded doubleCodec (encoded doubleCodec d) `shouldBe` Right d
    it "reads back the Float it writes" $
      forAllValid $ \(f :: Float) ->
        not (isNaN f || isInfinite f) ==> decoded floatCodec (encoded floatCodec f) `shouldBe` Right f
    it "reads back the Scientific it writes" $
      forAllValid $ \(s :: Scientific) ->
        decoded scientificCodec (encoded scientificCodec s) `shouldBe` Right s

  describe "checkArrayBounds" $ do
    let allows b xs = isRight (checkArrayBounds b (V.fromList (xs :: [Int])))
    it "allows only the empty array with an upper bound of 0" $ do
      allows (Bounds Nothing (Just 0)) [] `shouldBe` True
      allows (Bounds Nothing (Just 0)) [1] `shouldBe` False
    it "compares an array with a bound larger than any length" $ do
      allows (Bounds Nothing (Just maxBound)) [1, 2, 3] `shouldBe` True
      allows (Bounds (Just maxBound) Nothing) [1, 2, 3] `shouldBe` False

  describe "containsNull" $ do
    it "finds a null at the top level" $
      containsNull JSON.Null `shouldBe` True
    it "finds a null in an array" $
      containsNull (JSON.toJSON [Just (1 :: Int), Nothing]) `shouldBe` True
    it "finds a null in an object" $
      containsNull (JSON.object ["k" JSON..= JSON.Null]) `shouldBe` True
    it "finds no null in a value without one" $
      containsNull (JSON.object ["k" JSON..= [1 :: Int, 2]]) `shouldBe` False

  describe "scientificWithBoundsCodec" $ do
    valueCodecRoundtripSpec @Scientific (scientificWithBoundsCodec emptyBounds)
    it "parses a number within the bounds" $
      JSON.parseMaybe
        (parseJSONVia (scientificWithBoundsCodec (Bounds (Just 2) (Just 4))))
        (JSON.Number 3)
        `shouldBe` Just 3
    it "does not parse a number above the upper bound" $
      JSON.parseMaybe
        (parseJSONVia (scientificWithBoundsCodec (Bounds (Just 2) (Just 4))))
        (JSON.Number 5)
        `shouldBe` (Nothing :: Maybe Scientific)
    it "carries its bounds into the schema" $
      rootAssertion (scientificWithBoundsCodec (Bounds (Just 2) (Just 4)))
        `shouldBe` NumberSchema (Bounds (Just 2) (Just 4)) Nothing
    it "parses a number that is a multiple of its multipleOf" $
      JSON.parseMaybe
        (parseJSONVia (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-1))) emptyBounds)) :: JSONCodec Scientific))
        (JSON.Number 1.5)
        `shouldBe` Just 1.5
    it "does not parse a number that is not a multiple of its multipleOf" $
      JSON.parseMaybe
        (parseJSONVia (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-1))) emptyBounds)) :: JSONCodec Scientific))
        (JSON.Number 1.25)
        `shouldBe` (Nothing :: Maybe Scientific)
    it "parses a number with a huge exponent that is a multiple of its multipleOf" $
      JSON.parseMaybe
        (parseJSONVia (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-1))) emptyBounds)) :: JSONCodec Scientific))
        (JSON.Number (scientific 1 1000000000))
        `shouldBe` Just (scientific 1 1000000000)
    it "does not parse a number with a tiny exponent that is not a multiple of its multipleOf" $
      JSON.parseMaybe
        (parseJSONVia (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-1))) emptyBounds)) :: JSONCodec Scientific))
        (JSON.Number (scientific 1 (-1000000000)))
        `shouldBe` (Nothing :: Maybe Scientific)
    it "carries its multipleOf into the schema" $
      rootAssertion (PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific (Just (-1))) emptyBounds)) :: JSONCodec Scientific)
        `shouldBe` NumberSchema emptyBounds (multipleOf 0.1)

  describe "integerWithBoundsCodec" $ do
    it "parses an integer that is a multiple of its multipleOf" $
      JSON.parseMaybe
        (parseJSONVia (integralCodecWith IntegralTypeInteger emptyBounds (Just 10)))
        (JSON.Number 20)
        `shouldBe` Just 20
    it "does not parse an integer that is not a multiple of its multipleOf" $
      JSON.parseMaybe
        (parseJSONVia (integralCodecWith IntegralTypeInteger emptyBounds (Just 10)))
        (JSON.Number 7)
        `shouldBe` (Nothing :: Maybe Integer)
    it "carries its multipleOf into the schema" $
      rootAssertion (integralCodecWith IntegralTypeInteger emptyBounds (Just 10))
        `shouldBe` IntegerSchema emptyBounds (multipleOf 10)
    it "does not check a multipleOf of 0" $
      JSON.parseMaybe (parseJSONVia (integralCodecWith IntegralTypeInteger emptyBounds (Just 0))) (JSON.Number 7)
        `shouldBe` Just 7

  describe "isMultipleOfPowerOfTen" $ do
    it "accepts zero for any power" $
      isMultipleOfPowerOfTen 5 0 `shouldBe` True
    it "accepts a number whose coefficient has trailing zeros" $
      isMultipleOfPowerOfTen 1 (scientific 1500 (-1)) `shouldBe` True
    it "rejects a number with too many decimal places" $
      isMultipleOfPowerOfTen (-2) 1.255 `shouldBe` False
    it "accepts a negative multiple" $
      isMultipleOfPowerOfTen 1 (-20) `shouldBe` True
    it "checks a number with a huge exponent" $
      isMultipleOfPowerOfTen 0 (scientific 1 1000000000) `shouldBe` True
    it "checks a number with a tiny exponent" $
      isMultipleOfPowerOfTen 0 (scientific 1 (-1000000000)) `shouldBe` False

  describe "checkMinimumExponent" $ do
    it "accepts any number when there is no minimum exponent" $
      checkMinimumExponent Nothing (scientific 1 (-1000000000))
        `shouldBe` Right (scientific 1 (-1000000000))
    it "says which multiple a number isn't a multiple of" $
      checkMinimumExponent (Just (-12)) (scientific 1 (-13))
        `shouldBe` Left "number 1.0e-13 is not a multiple of 1.0e-12"

  describe "checkMultipleOf" $ do
    it "accepts a multiple" $
      checkMultipleOf (Just 3) (9 :: Integer) `shouldBe` Right 9
    it "accepts a negative multiple" $
      checkMultipleOf (Just 3) (-9 :: Integer) `shouldBe` Right (-9)
    it "says which number a value isn't a multiple of" $
      checkMultipleOf (Just 3) (7 :: Integer) `shouldBe` Left "number 7 is not a multiple of 3"

  describe "validateAccordingTo" $ do
    it "accepts an integer that is a multiple of the schema's multipleOf" $
      validateAccordingTo (JSON.Number 20) (bareDocument (IntegerSchema emptyBounds (multipleOf 10)))
        `shouldBe` True
    it "rejects an integer that is not a multiple of the schema's multipleOf" $
      validateAccordingTo (JSON.Number 7) (bareDocument (IntegerSchema emptyBounds (multipleOf 10)))
        `shouldBe` False
    it "rejects a number that isn't an integer for an integer schema" $
      validateAccordingTo (JSON.Number 1.5) (bareDocument (IntegerSchema emptyBounds Nothing))
        `shouldBe` False
    it "rejects a number that is not a multiple of the schema's multipleOf" $
      validateAccordingTo (JSON.Number 1.25) (bareDocument (NumberSchema emptyBounds (multipleOf 0.1)))
        `shouldBe` False
    it "accepts an array with as many items as the schema's bounds allow" $
      validateAccordingTo (JSON.toJSON [1, 2 :: Int]) (bareDocument (ArraySchema (Bounds (Just 1) (Just 2)) (bare AnySchema)))
        `shouldBe` True
    it "rejects an array with fewer items than the schema's lower bound" $
      validateAccordingTo (JSON.toJSON ([] :: [Int])) (bareDocument (ArraySchema (Bounds (Just 1) (Just 2)) (bare AnySchema)))
        `shouldBe` False
    it "rejects an array with more items than the schema's upper bound" $
      validateAccordingTo (JSON.toJSON [1, 2, 3 :: Int]) (bareDocument (ArraySchema (Bounds (Just 1) (Just 2)) (bare AnySchema)))
        `shouldBe` False

  describe "jsonSchemaVia with a title, example or format" $ do
    it "keeps descriptions together around a title" $
      JSON.toJSON (rootSchema (withTitle "t" (textCodec <?> "inner") <?> "outer"))
        `shouldBe` JSON.object [("$comment", "outer\ninner"), ("title", "t"), ("type", "string")]
    it "uses the outer title" $
      JSON.toJSON (rootSchema (withTitle "outer" (withTitle "inner" textCodec)))
        `shouldBe` JSON.object [("title", "outer"), ("type", "string")]
    it "parses a title and example back" $
      JSON.fromJSON (JSON.object [("title", "t"), ("examples", JSON.toJSON ["e" :: Text]), ("type", "string")])
        `shouldBe` JSON.Success (JSONSchema mempty {annotationTitle = Just "t", annotationExamples = ["e"]} (StringSchema emptyBounds Nothing))
    it "outputs the format of a date" $
      JSON.toJSON (rootSchema (PrimitiveCodec mempty Nothing (PrimitiveTypeTime TimeTypeDay) :: JSONCodec Day))
        `shouldBe` JSON.object [("format", "date"), ("type", "string")]
    it "outputs no format for a time of day, which has no offset from UTC" $
      JSON.toJSON (rootSchema (PrimitiveCodec mempty Nothing (PrimitiveTypeTime TimeTypeTimeOfDay) :: JSONCodec TimeOfDay))
        `shouldBe` JSON.object [("type", "string")]
    it "parses a format back" $
      JSON.fromJSON (JSON.object [("format", "date-time"), ("type", "string")])
        `shouldBe` JSON.Success (bare (StringSchema emptyBounds (Just StringFormatDateTime)))
    it "does not parse a format that it doesn't know" $
      (JSON.fromJSON (JSON.object [("format", "dat"), ("type", "string")]) :: JSON.Result JSONSchema)
        `shouldBe` JSON.Error "Unsupported format: \"dat\""
    it "parses a multipleOf that is a power of ten" $
      JSON.fromJSON (JSON.object [("type", "number"), ("multipleOf", JSON.Number 0.01)])
        `shouldBe` JSON.Success (bare (NumberSchema emptyBounds (multipleOf 0.01)))
    it "parses a multipleOf that is not a power of ten" $
      JSON.fromJSON (JSON.object [("type", "number"), ("multipleOf", JSON.Number 1.5)])
        `shouldBe` JSON.Success (bare (NumberSchema emptyBounds (multipleOf 1.5)))
    it "does not parse a multipleOf that is not positive" $
      case JSON.fromJSON (JSON.object [("type", "number"), ("multipleOf", JSON.Number 0)]) :: JSON.Result JSONSchema of
        JSON.Error _ -> pure ()
        JSON.Success s -> expectationFailure $ "Parsed a schema: " <> show s
    it "documents an integer type with its range" $
      rootAssertion (codec @Int16)
        `shouldBe` IntegerSchema (Bounds (Just (-32768)) (Just 32767)) Nothing
    it "documents an integer type with its range narrowed by its bounds" $
      rootAssertion (integralCodecWith IntegralTypeInt16 (Bounds (Just 0) Nothing) Nothing)
        `shouldBe` IntegerSchema (Bounds (Just 0) (Just 32767)) Nothing

  describe "integralCodecWith" $ do
    let c = integralCodecWith IntegralTypeInt8 (Bounds (Just 0) Nothing) Nothing
        parse :: Integer -> Maybe Int8
        parse = JSON.parseMaybe (parseJSONVia c) . JSON.toJSON
    it "parses an integer within both the type and the bounds" $
      parse 127 `shouldBe` Just 127
    it "does not parse an integer outside the range of the type" $
      parse 128 `shouldBe` Nothing
    it "does not parse an integer outside the bounds" $
      parse (-1) `shouldBe` Nothing
    it "keeps the multipleOf of the bounds" $
      JSON.parseMaybe (parseJSONVia (integralCodecWith IntegralTypeInt8 emptyBounds (Just 10))) (JSON.Number 7)
        `shouldBe` (Nothing :: Maybe Int8)
    it "does not parse a negative Word8" $
      JSON.parseMaybe (parseJSONVia (codec @Word8)) (JSON.Number (-1))
        `shouldBe` Nothing
    it "does not parse a negative Natural" $
      JSON.parseMaybe (parseJSONVia (codec @Natural)) (JSON.Number (-1))
        `shouldBe` Nothing
    it "can be coerced to a codec for a newtype" $
      toJSONVia (coerce (codec @Int8) :: JSONCodec (Identity Int8)) (Identity 5)
        `shouldBe` JSON.Number 5
    it "roundtrips the largest Word64" $
      JSON.parseMaybe (parseJSONVia (codec @Word64)) (toJSONVia (codec @Word64) maxBound)
        `shouldBe` Just maxBound

  describe "doubleCodec" $ do
    let parse :: JSON.Value -> Maybe Double
        parse = JSON.parseMaybe (parseJSONVia doubleCodec)
    it "roundtrips finite doubles" $
      forAllValid $ \(d :: Double) ->
        not (isNaN d || isInfinite d || isNegativeZero d) ==>
          parse (toJSONVia doubleCodec d) `shouldBe` Just d
    it "encodes a finite double like aeson" $
      forAllValid $ \(d :: Double) ->
        not (isNaN d || isInfinite d) ==>
          toJSONVia doubleCodec d `shouldBe` JSON.toJSON d
    -- JSON has no number for them, so they are written as their JSON5 names.
    it "encodes the infinities and NaN by their JSON5 names" $
      map (toJSONVia doubleCodec) [1 / 0, -(1 / 0), 0 / 0]
        `shouldBe` [JSON.String "Infinity", JSON.String "-Infinity", JSON.String "NaN"]
    it "encodes the infinities and NaN by their JSON5 names in an encoding" $
      map (JSON.encodingToLazyByteString . toEncodingVia doubleCodec) [1 / 0, -(1 / 0), 0 / 0]
        `shouldBe` ["\"Infinity\"", "\"-Infinity\"", "\"NaN\""]
    -- They are encoded, but aren't documented, and don't parse.
    it "does not parse the infinities, NaN or other strings" $
      map parse [JSON.String "Infinity", JSON.String "-Infinity", JSON.String "NaN", JSON.String "+inf"]
        `shouldBe` [Nothing, Nothing, Nothing, Nothing]
    it "encodes an infinity whatever its bounds" $
      toJSONVia (realCodec FloatingTypeDouble defaultNonFiniteOptions (Bounds $$(toFiniteLowerBoundTH 0) $$(toFiniteUpperBoundTH 10))) (1 / 0)
        `shouldBe` JSON.String "Infinity"
    it "does not parse null" $
      parse JSON.Null `shouldBe` Nothing
    it "does not parse a number outside the range of Double" $
      parse (JSON.Number (scientific 1 400)) `shouldBe` Nothing
    it "parses a number too small for Double as 0" $
      parse (JSON.Number (scientific 1 (-400))) `shouldBe` Just 0
    it "checks the bounds of a Double" $
      JSON.parseMaybe (parseJSONVia (realCodec FloatingTypeDouble defaultNonFiniteOptions (Bounds $$(toFiniteLowerBoundTH 0) Nothing))) (JSON.Number (-1))
        `shouldBe` Nothing

  describe "floatCodec" $ do
    let parse :: JSON.Value -> Maybe Float
        parse = JSON.parseMaybe (parseJSONVia floatCodec)
    it "roundtrips finite floats" $
      forAllValid $ \(f :: Float) ->
        not (isNaN f || isInfinite f || isNegativeZero f) ==>
          parse (toJSONVia floatCodec f) `shouldBe` Just f
    it "does not parse a number outside the range of Float" $
      parse (JSON.Number (scientific 1 39)) `shouldBe` Nothing
    it "encodes the infinities and NaN by their JSON5 names" $
      map (toJSONVia floatCodec) [1 / 0, -(1 / 0), 0 / 0]
        `shouldBe` [JSON.String "Infinity", JSON.String "-Infinity", JSON.String "NaN"]
    it "does not parse the infinities or NaN" $
      map parse [JSON.String "Infinity", JSON.String "-Infinity", JSON.String "NaN"]
        `shouldBe` [Nothing, Nothing, Nothing]

  describe "realCodec" $ do
    let withOptions nan inf = realCodec FloatingTypeDouble (NonFiniteOptions nan inf)
        parseWith c = JSON.parseMaybe (parseJSONVia c) :: JSON.Value -> Maybe Double
        names = [JSON.String "NaN", JSON.String "Infinity", JSON.String "-Infinity"]
    it "encodes the same way whatever the options" $
      forAllValid $ \(d :: Double) ->
        [toJSONVia (withOptions nan inf emptyBounds) d | nan <- [False, True], inf <- [False, True]]
          `shouldBe` replicate 4 (toJSONVia doubleCodec d)
    it "parses NaN if the options allow it" $
      map (fmap isNaN . parseWith (withOptions True False emptyBounds)) names
        `shouldBe` [Just True, Nothing, Nothing]
    it "parses the infinities if the options allow them" $
      map (parseWith (withOptions False True emptyBounds)) (drop 1 names)
        `shouldBe` [Just (1 / 0), Just (-(1 / 0))]
    it "parses only the infinities that the bounds allow" $ do
      map (parseWith (withOptions False True (Bounds Nothing $$(toFiniteUpperBoundTH 10)))) (drop 1 names) `shouldBe` [Nothing, Just (-(1 / 0))]
      map (parseWith (withOptions False True (Bounds $$(toFiniteLowerBoundTH 0) Nothing))) (drop 1 names) `shouldBe` [Just (1 / 0), Nothing]
    it "has no bound for an infinity on the side of the bound" $
      map (parseWith (withOptions False True (Bounds $$(toFiniteLowerBoundTH (-(1 / 0))) $$(toFiniteUpperBoundTH (1 / 0))))) (drop 1 names)
        `shouldBe` [Just (1 / 0), Just (-(1 / 0))]
    it "parses finite numbers as before" $
      parseWith (withOptions True True emptyBounds) (JSON.Number 1.5) `shouldBe` Just 1.5
    it "documents the values that the options allow" $
      rootAssertion (withOptions True True emptyBounds)
        `shouldBe` OneOfSchema (bare (NumberSchema emptyBounds Nothing) :| map (bare . ValueSchema) names)
    it "says that a value that isn't finite isn't allowed" $ do
      JSON.parseEither (parseJSONVia (withOptions False True emptyBounds)) (JSON.String "NaN")
        `shouldBe` (Left "Error in $: \"NaN\" isn't allowed for this Double" :: Either String Double)
      JSON.parseEither (parseJSONVia (withOptions False True (Bounds Nothing $$(toFiniteUpperBoundTH 10)))) (JSON.String "Infinity")
        `shouldBe` (Left "Error in $: \"Infinity\" isn't allowed for this Double" :: Either String Double)
    it "is a number with the default options" $
      rootAssertion (withOptions False False emptyBounds) `shouldBe` NumberSchema emptyBounds Nothing
    it "documents an infinity on the side of the bound as no bound" $
      rootSchema (withOptions False False (Bounds $$(toFiniteLowerBoundTH (-(1 / 0))) $$(toFiniteUpperBoundTH (1 / 0))))
        `shouldBe` rootSchema (withOptions False False emptyBounds)

  describe "voidCodec" $ do
    it "decodes no value" $
      map (JSON.parseEither (parseJSONVia voidCodec)) [JSON.Null, JSON.Bool True, JSON.Number 1, JSON.String "", JSON.object []]
        `shouldBe` replicate 5 (Left "Error in $: Cannot decode a Void." :: Either String Void)
    it "is the codec of Void" $
      showCodecABit (codec @Void) `shouldBe` "VoidCodec"
    it "is documented as matching no value, with why" $
      jsonSchemaJSON (jsonSchemaVia voidCodec)
        `shouldBe` JSON.object
          [ "$comment" JSON..= ("No value can be decoded:\n  decodes nothing: it is a void codec" :: Text),
            "$schema" JSON..= ("https://json-schema.org/draft/2020-12/schema" :: Text),
            "not" JSON..= JSON.object []
          ]
    it "has no schema" $
      case jsonSchemaVia voidCodec of
        Left (DocErrorVoid _) -> pure ()
        d -> expectationFailure $ "Unexpected schema: " <> show d
    it "reads back the schema that matches no value" $
      JSON.parseEither JSON.parseJSON (JSON.object ["not" JSON..= JSON.object []]) `shouldBe` Right (bare (NotSchema (bare AnySchema)))
    it "validates no value against the schema that matches no value" $
      map (`validateAccordingTo` bareDocument (NotSchema (bare AnySchema))) [JSON.Null, JSON.Number 1, JSON.object []]
        `shouldBe` [False, False, False]
    it "reads and validates the schemas of not any other schema" $ do
      let notString = NotSchema (bare (StringSchema emptyBounds Nothing))
      JSON.parseEither JSON.parseJSON (JSON.object ["not" JSON..= JSON.object ["type" JSON..= ("string" :: Text)]])
        `shouldBe` Right (bare notString)
      map (`validateAccordingTo` bareDocument notString) [JSON.Number 1, JSON.Null, JSON.String "a"]
        `shouldBe` [True, True, False]
      map (`validateAccordingTo` bareDocument (NotSchema (bare (NotSchema (bare AnySchema))))) [JSON.Null, JSON.Number 1, JSON.object []]
        `shouldBe` [True, True, True]
    it "documents a union with a void branch as its other branch" $
      rootAssertion (disjointEitherCodec voidCodec (codec @Bool))
        `shouldBe` BoolSchema
    it "validates the booleans that a union with a void branch encodes" $
      forAllValid $ \b ->
        validateAccordingTo (toJSONVia (codec @(Either Void Bool)) (Right b)) (documented (jsonSchemaViaCodec @(Either Void Bool)))
          `shouldBe` True

  describe "jsonSchemaVia with a named codec" $ do
    let named' = named "a/b~c d" textCodec
    it "escapes the name of the definition in its reference" $
      JSON.toJSON (rootSchema named')
        `shouldBe` JSON.object [("$ref", "#/$defs/a~1b~0c%20d")]
    it "reads the escaped reference back" $
      JSON.fromJSON (JSON.toJSON (documented (jsonSchemaVia named')))
        `shouldBe` JSON.Success (documented (jsonSchemaVia named'))
    it "validates a value through the reference" $
      map (`validateAccordingTo` documented (jsonSchemaVia named')) [JSON.String "a", JSON.Null]
        `shouldBe` [True, False]
  describe "FromJSON JSONSchema" $ do
    let parseSchema :: JSON.Value -> Either String JSONSchema
        parseSchema = JSON.parseEither JSON.parseJSON
        failsNaming :: [String] -> JSON.Value -> IO ()
        failsNaming names v = case parseSchema v of
          Right s -> expectationFailure $ "Parsed a schema: " <> show s
          Left err -> mapM_ (\name -> err `shouldSatisfy` (name `isInfixOf`)) names
    it "reads the annotations of any schema" $
      parseSchema (JSON.object [("$comment", "c"), ("title", "t"), ("examples", JSON.toJSON [1 :: Int]), ("default", JSON.Number 2), ("type", "integer")])
        `shouldBe` Right (JSONSchema (Annotations (Just "c") (Just "t") [JSON.Number 1] (Just (JSON.Number 2))) (IntegerSchema emptyBounds Nothing))
    it "reads a schema with only annotations as any value" $
      parseSchema (JSON.object [("$comment", "c")])
        `shouldBe` Right (JSONSchema mempty {annotationComment = Just "c"} AnySchema)
    it "names a key that a schema of a type doesn't support" $
      failsNaming ["pattern"] (JSON.object [("type", "string"), ("pattern", "a")])
    it "names the keys of more than one assertion" $
      failsNaming ["const", "not"] (JSON.object [("const", JSON.Number 1), ("not", JSON.object [])])
    it "names an unknown key without a type" $
      failsNaming ["$id"] (JSON.object [("$id", "x")])
    it "fails for a reference that isn't to a definition" $
      failsNaming ["#/definitions/A"] (JSON.object [("$ref", "#/definitions/A")])
    it "fails for a required property without a schema" $
      failsNaming ["b"] (JSON.object [("type", "object"), ("properties", JSON.object [("a", JSON.object [])]), ("required", JSON.toJSON ["a", "b" :: Text])])
    it "names a key next to the properties of an object" $
      failsNaming ["additionalItems"] (JSON.object [("type", "object"), ("properties", JSON.object []), ("additionalItems", JSON.Bool True)])
    it "fails for a document of another draft" $
      case JSON.parseEither JSON.parseJSON (JSON.object [("$schema", "http://json-schema.org/draft-07/schema#")]) :: Either String (JSONSchemaDocument JSONSchema) of
        Right d -> expectationFailure $ "Parsed a document: " <> show d
        Left err -> err `shouldSatisfy` ("draft-07" `isInfixOf`)
  describe "Finite" $ do
    it "refuses NaN and the infinities as a finite number" $ do
      map (fmap unFinite . toFinite) [1 / 0, -(1 / 0), 0 / 0 :: Double]
        `shouldBe` [Left BoundErrorInvalidInfinity, Left BoundErrorInvalidInfinity, Left BoundErrorNaN]
      map (fmap unFinite . toFinite) [1 / 0, -(1 / 0), 0 / 0 :: Float]
        `shouldBe` [Left BoundErrorInvalidInfinity, Left BoundErrorInvalidInfinity, Left BoundErrorNaN]
    it "has no lower bound for negative infinity, and refuses positive infinity and NaN" $ do
      map (fmap (fmap unFinite) . toFiniteLowerBound) [-(1 / 0), 1 / 0, 0 / 0 :: Double]
        `shouldBe` [Right Nothing, Left BoundErrorInvalidInfinity, Left BoundErrorNaN]
      map (fmap (fmap unFinite) . toFiniteLowerBound) [-(1 / 0), 1 / 0, 0 / 0 :: Float]
        `shouldBe` [Right Nothing, Left BoundErrorInvalidInfinity, Left BoundErrorNaN]
    it "has no upper bound for positive infinity, and refuses negative infinity and NaN" $ do
      map (fmap (fmap unFinite) . toFiniteUpperBound) [1 / 0, -(1 / 0), 0 / 0 :: Double]
        `shouldBe` [Right Nothing, Left BoundErrorInvalidInfinity, Left BoundErrorNaN]
      map (fmap (fmap unFinite) . toFiniteUpperBound) [1 / 0, -(1 / 0), 0 / 0 :: Float]
        `shouldBe` [Right Nothing, Left BoundErrorInvalidInfinity, Left BoundErrorNaN]
    it "keeps a finite number as it is" $
      forAllValid $ \(d :: Double) ->
        not (isNaN d || isInfinite d) ==>
          (fmap unFinite (toFinite d), fmap (fmap unFinite) (toFiniteLowerBound d), fmap (fmap unFinite) (toFiniteUpperBound d))
            `shouldBe` (Right d, Right (Just d), Right (Just d))
    it "converts to a Scientific that is the same number" $
      forAllValid $ \(d :: Double) ->
        fmap (toRealFloat . finiteToScientific) (toFinite d) `shouldBe` fmap unFinite (toFinite d)

  describe "checking finite numbers and bounds when compiling" $ do
    -- 'fail' in 'Q' run in IO throws an 'IOException'.
    let compiles :: Code Q a -> IO Bool
        compiles c = either (\(_ :: IOException) -> False) (const True) <$> try (runQ (unTypeCode c))
    it "compiles finite numbers, and the infinities on the side of their bound" $ do
      results <-
        sequence
          [ compiles (toFiniteTH (1.5 :: Double)),
            compiles (toFiniteLowerBoundTH (0 :: Float)),
            compiles (toFiniteLowerBoundTH (-(1 / 0) :: Double)),
            compiles (toFiniteUpperBoundTH (1 / 0 :: Double))
          ]
      results `shouldBe` replicate 4 True
    it "doesn't compile NaN, or an infinity that isn't a bound" $ do
      results <-
        sequence
          [ compiles (toFiniteTH (1 / 0 :: Double)),
            compiles (toFiniteTH (0 / 0 :: Float)),
            compiles (toFiniteLowerBoundTH (1 / 0 :: Double)),
            compiles (toFiniteLowerBoundTH (0 / 0 :: Double)),
            compiles (toFiniteUpperBoundTH (-(1 / 0) :: Double)),
            compiles (toFiniteUpperBoundTH (0 / 0 :: Float))
          ]
      results `shouldBe` replicate 6 False

  describe "listWithBoundsCodec" $ do
    let c = listWithBoundsCodec (Bounds (Just 1) (Just 2)) (codec @Int)
        parse xs = JSON.parseMaybe (parseJSONVia c) (JSON.toJSON (xs :: [Int]))
    it "parses lists with as many items as the bounds allow" $ do
      parse [1] `shouldBe` Just [1]
      parse [1, 2] `shouldBe` Just [1, 2]
    it "does not parse a list with fewer items than the lower bound" $
      parse [] `shouldBe` Nothing
    it "does not parse a list with more items than the upper bound" $
      parse [1, 2, 3] `shouldBe` Nothing
    it "parses a list of any length with emptyBounds" $
      JSON.parseMaybe (parseJSONVia (listWithBoundsCodec emptyBounds (codec @Int))) (JSON.toJSON [1 .. 100 :: Int])
        `shouldBe` Just [1 .. 100]
    it "carries its bounds into the schema" $
      case rootAssertion c of
        ArraySchema ab _ -> ab `shouldBe` Bounds (Just 1) (Just 2)
        s -> expectationFailure $ "Expected an array schema, got " <> show s

  describe "nonEmptyCodec" $
    it "does not parse an empty list" $
      JSON.parseMaybe (parseJSONVia (nonEmptyCodec (codec @Int))) (JSON.toJSON ([] :: [Int]))
        `shouldBe` Nothing

  describe "unsafeUnboundedIntegerCodec" $ do
    valueCodecRoundtripSpec @Integer unsafeUnboundedIntegerCodec
    it "parses an integer that does not fit in an Int64" $
      JSON.parseMaybe (parseJSONVia unsafeUnboundedIntegerCodec) (JSON.Number 1e20)
        `shouldBe` Just (10 ^ (20 :: Int))
    it "does not parse a number that is not an integer" $
      JSON.parseMaybe (parseJSONVia unsafeUnboundedIntegerCodec) (JSON.Number 1.5)
        `shouldBe` Nothing

  describe "unsafeUnboundedNaturalCodec" $ do
    valueCodecRoundtripSpec @Natural unsafeUnboundedNaturalCodec
    it "parses a natural that does not fit in a Word64" $
      JSON.parseMaybe (parseJSONVia unsafeUnboundedNaturalCodec) (JSON.Number 1e20)
        `shouldBe` Just (10 ^ (20 :: Int))
    it "does not parse a number that is not an integer" $
      JSON.parseMaybe (parseJSONVia unsafeUnboundedNaturalCodec) (JSON.Number 1.5)
        `shouldBe` Nothing
    it "does not parse a negative number" $
      JSON.parseMaybe (parseJSONVia unsafeUnboundedNaturalCodec) (JSON.Number (-1))
        `shouldBe` Nothing

  describe "codecViaAeson" $ do
    valueCodecRoundtripSpec @Ordering (codecViaAeson "Ordering")
    it "encodes what aeson encodes" $
      forAllValid $ \ordering ->
        toJSONVia (codecViaAeson "Ordering") (ordering :: Ordering)
          `shouldBe` JSON.toJSON ordering
    it "names the codec in the schema" $
      rootSchema (codecViaAeson "Ordering" :: JSONCodec Ordering)
        `shouldBe` JSONSchema mempty {annotationComment = Just "Ordering"} AnySchema

  describe "HasCodec (HashMap k v)" $
    it "roundtrips through json" $
      forAllValid $ \m ->
        let hashMap :: HashMap Text Int
            hashMap = HashMap.fromList (M.toList (m :: Map Text Int))
            encoded = toJSONViaCodec hashMap
         in JSON.parseEither parseJSONViaCodec encoded `shouldBe` Right hashMap

  describe "matchChoicesCodec" $ do
    it "encodes with the first codec whose matcher matches" $
      toJSONVia (zeroOrOneOrNumberCodec matchChoicesCodec) 1 `shouldBe` JSON.String "one"
    it "encodes with the fallback codec when no matcher matches" $
      toJSONVia (zeroOrOneOrNumberCodec matchChoicesCodec) 5 `shouldBe` JSON.Number 5
    it "parses what each of its codecs encodes" $
      map
        (JSON.parseMaybe (parseJSONVia (zeroOrOneOrNumberCodec matchChoicesCodec)))
        [JSON.String "zero", JSON.String "one", JSON.Number 5]
        `shouldBe` [Just 0, Just 1, Just 5]
    it "renders an any-of schema" $
      rootAssertion (matchChoicesCodecAs PossiblyJointUnion [(matchOn 0, literalTextValueCodec (0 :: Int) "zero")] codec)
        `shouldBe` AnyOfSchema (bare (ValueSchema (JSON.String "zero")) :| [rootSchema (codec @Int)])

  describe "disjointMatchChoicesCodec" $ do
    it "encodes like matchChoicesCodec does" $
      map
        (toJSONVia (zeroOrOneOrNumberCodec disjointMatchChoicesCodec))
        [0, 1, 5]
        `shouldBe` [JSON.String "zero", JSON.String "one", JSON.Number 5]
    it "renders a one-of schema" $
      rootAssertion (matchChoicesCodecAs DisjointUnion [(matchOn 0, literalTextValueCodec (0 :: Int) "zero")] codec)
        `shouldBe` OneOfSchema (bare (ValueSchema (JSON.String "zero")) :| [rootSchema (codec @Int)])

instance GenValid Union where
  genValid = genValidStructurallyWithoutExtraChecking
  shrinkValid = shrinkValidStructurallyWithoutExtraFiltering

-- | The assertion of the root schema of a codec.
rootAssertion :: ValueCodec input output -> Assertion
rootAssertion = schemaAssertion . rootSchema

-- | The root schema of a codec that decodes something.
rootSchema :: ValueCodec input output -> JSONSchema
rootSchema = documentRoot . documented . jsonSchemaVia

-- | The schema of a codec that decodes something.
documented :: Either DocError a -> a
documented = either (error . T.unpack . renderDocError) id

-- | A schema without annotations.
bare :: Assertion -> JSONSchema
bare = JSONSchema mempty

-- | A document of a schema without annotations, and without definitions.
bareDocument :: Assertion -> JSONSchemaDocument JSONSchema
bareDocument = JSONSchemaDocument M.empty . bare

-- | A matcher for 'matchChoicesCodec' that matches exactly one value.
matchOn :: Int -> Int -> Maybe Int
matchOn wanted i = if i == wanted then Just i else Nothing

-- | A codec that spells @0@ and @1@ out as words and renders every other
-- number as a number, built with whichever of the match-choices combinators
-- is given.
zeroOrOneOrNumberCodec ::
  ([(Int -> Maybe Int, JSONCodec Int)] -> JSONCodec Int -> JSONCodec Int) ->
  JSONCodec Int
zeroOrOneOrNumberCodec match =
  match
    [ (matchOn 0, literalTextValueCodec 0 "zero"),
      (matchOn 1, literalTextValueCodec 1 "one")
    ]
    codec

valueCodecRoundtripSpec ::
  forall a.
  (Show a, Eq a, GenValid a, Typeable a) =>
  JSONCodec a ->
  Spec
valueCodecRoundtripSpec c =
  it ("roundtrips through json for " <> nameOf @a) $
    forAllValid $ \(a :: a) ->
      let encoded = toJSONVia c a
       in context (ppShow encoded) $ case JSON.parseEither (parseJSONVia c) encoded of
            Left err -> expectationFailure err
            Right actual -> actual `shouldBe` a
