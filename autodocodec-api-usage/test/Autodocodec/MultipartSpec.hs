{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Autodocodec.MultipartSpec (spec) where

import Autodocodec
import Autodocodec.IntegerExtremes
import Autodocodec.Multipart
import Autodocodec.Usage
import Data.Data
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Servant.Multipart.API
import Test.Syd
import Test.Syd.Validity
import Test.Syd.Validity.Utils

deriving instance (Show (MultipartResult tag)) => Show (MultipartData tag)

deriving instance (Eq (MultipartResult tag)) => Eq (MultipartData tag)

spec :: Spec
spec = do
  describe "decoding errors" $ do
    it "names the key that is missing" $
      (fromMultipartViaCodec memptyMultipartData :: Either String Via)
        `shouldBe` Left "Failed to parse key \"one\": expected exactly one value, found none."
    it "names the key that has too many values and says how many" $
      ( fromMultipartViaCodec
          (MultipartData [Input "one" "a", Input "one" "b", Input "two" "c"] []) ::
          Either String Via
      )
        `shouldBe` Left "Failed to parse key \"one\": expected exactly one value, found 2."
    it "checks the length bounds of a string" $ do
      let boundedCodec :: ObjectCodec String String
          boundedCodec = requiredFieldWith' "k" (stringWithBoundsCodec (Bounds Nothing (Just 2)))
          input :: Text -> MultipartData Tmp
          input v = MultipartData [Input "k" v] []
      fromMultipartVia boundedCodec (input "ab") `shouldBe` Right "ab"
      fromMultipartVia boundedCodec (input "abc") `shouldSatisfy` isLeft

  describe "numbers" $ do
    let doubleField :: ObjectCodec Double Double
        doubleField = requiredFieldWith' "k" doubleCodec
        encoded :: Double -> MultipartData Tmp
        encoded = toMultipartVia doubleField
    it "writes a number in its canonical form" $
      map (map iValue . inputs . encoded) [1, 1.5, 0 / 0] `shouldBe` [["1"], ["1.5"], ["NaN"]]
    it "reads back the numbers it writes" $
      map (fromMultipartVia doubleField . encoded) [1, 1.5] `shouldBe` [Right 1, Right 1.5]
    it "writes every integer type in decimal" $
      integerExtremes (\a -> map iValue (inputs (toMultipartVia (requiredFieldWith' "k" codec) a :: MultipartData Tmp)))
        `shouldBe` integerExtremes (\a -> [T.pack (show a)])

  xdescribe "does not hold." $ multipartCodecSpec @Example
  multipartCodecSpec @Via
  multipartCodecSpec @LegacyValue
  multipartCodecSpec @LegacyObject
  multipartCodecSpec @These
  multipartCodecSpec @Expression
  multipartCodecSpec @ListsExample
  multipartCodecSpec @Overlap

multipartCodecSpec ::
  forall a.
  ( Show a,
    Eq a,
    Typeable a,
    GenValid a,
    ToMultipart Tmp a,
    FromMultipart Tmp a,
    HasObjectCodec a
  ) =>
  Spec
multipartCodecSpec =
  describe ("multipartCodecSpec " <> nameOf @a) $ do
    it "matches the encoding" $
      forAllValid $ \(a :: a) ->
        let ctx =
              unlines
                [ "Encoded with this codec",
                  showCodecABit (objectCodec @a)
                ]
            encodedViaInstance = toMultipart a :: MultipartData Tmp
            encodedViaCodec = toMultipartViaCodec a :: MultipartData Tmp
         in context ctx $ encodedViaCodec `shouldBe` encodedViaInstance
    it "matches the decoding" $
      forAllValid $ \(a :: a) ->
        let encoded = toMultipart a :: MultipartData Tmp
            ctx =
              unlines
                [ "Encoded to this value:",
                  ppShow encoded,
                  "with this codec",
                  showCodecABit (objectCodec @a)
                ]
            decodedWithAeson = fromMultipart encoded :: Either String a
            decodedWithAutodocodec = fromMultipartViaCodec encoded :: Either String a
         in context ctx $ decodedWithAutodocodec `shouldBe` decodedWithAeson
    codecSpec @a

codecSpec ::
  forall a.
  ( Show a,
    Eq a,
    GenValid a,
    HasObjectCodec a
  ) =>
  Spec
codecSpec = do
  it "roundtrips through MultiPartData Tmp via the codec" $
    forAllValid $ \(a :: a) ->
      let encoded = toMultipartViaCodec a :: MultipartData Tmp
          errOrDecoded = fromMultipartViaCodec encoded
          ctx =
            unlines
              [ "Encoded to this value:",
                ppShow encoded,
                "with this codec",
                showCodecABit (objectCodec @a)
              ]
       in context ctx $ case errOrDecoded of
            Left err -> expectationFailure err
            Right actual -> actual `shouldBe` a
