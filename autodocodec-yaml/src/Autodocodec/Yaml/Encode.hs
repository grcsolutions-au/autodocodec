{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -fno-warn-partial-type-signatures #-}

module Autodocodec.Yaml.Encode where

import qualified Autodocodec.Aeson.Compat as Compat
import Autodocodec.Aeson.Encode
import Autodocodec.Class
import Autodocodec.Codec
import Control.Arrow (first)
import qualified Data.ByteString as SB
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as LB
import Data.Coerce (Coercible, coerce)
import Data.Scientific
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Void (Void, absurd)
import qualified Data.Yaml as JSON
import Data.Yaml.Builder as Yaml
import Text.Libyaml (Event (..), Style (..), Tag (..))

-- | Implement 'Yaml.toYaml' using a type's codec
toYamlViaCodec :: (HasCodec a) => a -> YamlBuilder
toYamlViaCodec = toYamlVia codec

-- | Implement 'Yaml.toYaml' using a given codec
toYamlVia :: ValueCodec a void -> a -> YamlBuilder
toYamlVia = flip go
  where
    -- We use type-annotations here for readability of type information that is
    -- gathered to case-matching on GADTs, they aren't strictly necessary.
    go :: a -> ValueCodec a void -> YamlBuilder
    go a = \case
      PrimitiveCodec _ _ t -> case t of
        PrimitiveTypeNull -> Yaml.null
        PrimitiveTypeBool -> Yaml.bool (coerce a)
        PrimitiveTypeString p _ -> Yaml.string (plainStringToText p (coerce a))
        PrimitiveTypeTime tt -> Yaml.string (timeTypeToText tt (coerce a))
        PrimitiveTypeNumber nt -> yamlNumberOfType nt (coerceToNumber nt a)
      VoidCodec _ -> absurd (coerce a :: Void)
      ArrayOfCodec _ _ _ c -> Yaml.array (map (`go` c) (V.toList (coerce a :: Vector _)))
      ObjectOfCodec _ _ oc -> Yaml.mapping (goObject a oc)
      c@(HashMapCodec {}) -> go (toJSONVia c a) valueCodec -- This may be optimisable?
      c@(MapCodec {}) -> go (toJSONVia c a) valueCodec -- This may be optimisable?
      ValueCodec _ -> yamlValue (coerce a :: JSON.Value)
      EqCodec _ value c -> go value c
      BimapCodec _ g c -> go (g a) c
      EitherCodec _ _ c1 c2 -> case (coerce a :: Either _ _) of
        Left a1 -> go a1 c1
        Right a2 -> go a2 c2
      ReferenceCodec _ c -> go a c

    goObject :: a -> ObjectCodec a void -> [(Text, YamlBuilder)]
    goObject a = \case
      RequiredKeyCodec (KeyName k) c _ -> [(k, go (coerce a) c)]
      OptionalKeyCodec (KeyName k) c _ -> case (coerce a :: Maybe _) of
        Nothing -> []
        Just b -> [k Yaml..= go b c]
      OptionalKeyWithDefaultCodec k c _ _ -> goObject (Just a) (optionalKeyCodec (unKeyName k) c Nothing)
      OptionalKeyWithOmittedDefaultCodec k c defaultValue _ ->
        if coerce a == defaultValue
          then []
          else goObject a (optionalKeyWithDefaultCodec (unKeyName k) (coerce c) (coerce defaultValue) Nothing)
      BimapCodec _ g c -> goObject (g a) c
      EitherCodec _ _ c1 c2 -> case (coerce a :: Either _ _) of
        Left a1 -> goObject a1 c1
        Right a2 -> goObject a2 c2
      DiscriminatedUnionCodec (KeyName propertyName) m _ ->
        case m a of
          (discriminatorValue, c) ->
            (propertyName, Yaml.string discriminatorValue) : goObject a c
      PureCodec _ -> []
      ApCodec oc1 oc2 -> goObject a oc1 <> goObject a oc2

    -- Encode a 'Scientific' as a plain scalar of its text: see 'NumberTextYaml'.
    --
    -- 'Yaml.scientific' writes a number with a positive exponent with all of
    -- its digits, so @1e1000000000@ would be a billion zeros.
    yamlNumber :: Scientific -> YamlBuilder
    yamlNumber = yamlPlainScalar . TE.encodeUtf8 . numberText NumberTextYaml

    -- A plain scalar, without a tag or quotes, of the given UTF-8 text.
    yamlPlainScalar :: SB.ByteString -> YamlBuilder
    yamlPlainScalar t = YamlBuilder (EventScalar t NoTag PlainNoTag Nothing :)

    -- Encode a number of the type that a 'NumberType' stands for.
    -- @NaN@ and the infinities of a 'Double' or 'Float' are strings, as they
    -- are in JSON: see 'numberTypeToJSON'.
    yamlNumberOfType :: NumberType n -> n -> YamlBuilder
    yamlNumberOfType t n = case t of
      NumberTypeIsScientific (ScientificTypeIntegral it _) _ -> yamlPlainScalar (LB.toStrict (BB.toLazyByteString (integralTypeBuilder it n)))
      NumberTypeIsScientific (ScientificTypeScientific _) _ -> yamlNumber n
      NumberTypeIEEE754 ft _ _ ->
        withFloatingType ft $ either (Yaml.string . nonFiniteText) yamlNumber (floatToScientific n)

    -- An integer in decimal, with the builder for its type.
    integralTypeBuilder :: IntegralType i -> i -> BB.Builder
    integralTypeBuilder = \case
      IntegralTypeInteger -> BB.integerDec
      -- bytestring has no builder for a 'Natural'.
      IntegralTypeNatural -> BB.integerDec . toInteger
      IntegralTypeInt -> BB.intDec
      IntegralTypeInt8 -> BB.int8Dec
      IntegralTypeInt16 -> BB.int16Dec
      IntegralTypeInt32 -> BB.int32Dec
      IntegralTypeInt64 -> BB.int64Dec
      IntegralTypeWord -> BB.wordDec
      IntegralTypeWord8 -> BB.word8Dec
      IntegralTypeWord16 -> BB.word16Dec
      IntegralTypeWord32 -> BB.word32Dec
      IntegralTypeWord64 -> BB.word64Dec

    -- Encode a 'JSON.Object'
    yamlObject :: JSON.Object -> YamlBuilder
    yamlObject a = Yaml.mapping $ map (first Compat.fromKey) $ Compat.toList (Compat.map yamlValue (a :: JSON.Object))

    -- Encode a 'JSON.Value'
    yamlValue :: JSON.Value -> YamlBuilder
    yamlValue = \case
      JSON.Null -> Yaml.null
      JSON.Bool b -> Yaml.bool b
      JSON.String s -> Yaml.string s
      JSON.Number s -> yamlNumber s
      JSON.Object o -> yamlObject o
      JSON.Array v -> Yaml.array $ map yamlValue $ V.toList v

newtype AutodocodecYaml a = AutodocodecYaml {unAutodocodecYaml :: a}

instance (HasCodec a) => ToYaml (AutodocodecYaml a) where
  toYaml = toYamlViaCodec . unAutodocodecYaml

-- | Coerce a value to the type that a 'NumberType' stands for.
coerceToNumber :: (Coercible a n) => NumberType n -> a -> n
coerceToNumber _ = coerce
