{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -fno-warn-partial-type-signatures #-}

module Autodocodec.Aeson.Encode
  ( -- * Encoding JSON Values
    toJSONViaCodec,
    toJSONVia,
    toEncodingViaCodec,
    toEncodingVia,

    -- * Encoding JSON Objects
    toJSONObjectViaCodec,
    toJSONObjectVia,
    toSeriesViaCodec,
    toSeriesVia,
  )
where

import qualified Autodocodec.Aeson.Compat as Compat
import Autodocodec.Class
import Autodocodec.Codec
import Data.Aeson (toJSON)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Encoding as JSON
import Data.Coerce (Coercible, coerce)
import Data.HashMap.Strict (HashMap)
import Data.Map (Map)
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Void (Void, absurd)

-- | Implement 'JSON.toJSON' via a type's codec.
toJSONViaCodec :: (HasCodec a) => a -> JSON.Value
toJSONViaCodec = toJSONVia codec

toJSONObjectViaCodec :: (HasObjectCodec a) => a -> JSON.Object
toJSONObjectViaCodec = toJSONObjectVia objectCodec

toJSONObjectVia :: ObjectCodec a void -> a -> JSON.Object
toJSONObjectVia = flip go
  where
    go :: a -> ObjectCodec a void -> JSON.Object
    go a = \case
      RequiredKeyCodec k c _ -> Compat.toKey (unKeyName k) JSON..= toJSONVia c (coerce a)
      OptionalKeyCodec k c _ -> case (coerce a :: Maybe _) of
        Nothing -> mempty
        Just b -> Compat.toKey (unKeyName k) JSON..= toJSONVia c b
      OptionalKeyWithDefaultCodec k c _ _ -> go (Just a) (optionalKeyCodec (unKeyName k) c Nothing)
      OptionalKeyWithOmittedDefaultCodec k c defaultValue _ ->
        if coerce a == defaultValue
          then mempty
          else go a (optionalKeyWithDefaultCodec (unKeyName k) (coerce c) (coerce defaultValue) Nothing)
      BimapCodec _ g c -> go (g a) c
      PureCodec _ -> mempty
      EitherCodec _ _ c1 c2 -> case (coerce a :: Either _ _) of
        Left a1 -> go a1 c1
        Right a2 -> go a2 c2
      DiscriminatedUnionCodec propertyName mapping _ ->
        case mapping a of
          (discriminatorValue, c) ->
            Compat.insert (Compat.toKey (unKeyName propertyName)) (JSON.String discriminatorValue) $ go a c
      ApCodec oc1 oc2 -> go a oc1 <> go a oc2

-- | Implement 'JSON.toJSON' via a given codec.
toJSONVia :: ValueCodec a void -> a -> JSON.Value
toJSONVia = flip go
  where
    -- We use type-annotations here for readability of type information that is
    -- gathered to case-matching on GADTs, they aren't strictly necessary.
    go :: a -> ValueCodec a void -> JSON.Value
    go a = \case
      PrimitiveCodec _ _ t -> primitiveToJSON t (coerceToPrimitive t a)
      VoidCodec _ -> absurd (coerce a :: Void)
      ArrayOfCodec _ _ _ c -> toJSON (fmap (`go` c) (coerce a :: Vector _))
      ObjectOfCodec _ _ oc -> JSON.Object (toJSONObjectVia oc a)
      HashMapCodec _ _ c -> Compat.liftToJSON (`go` c) (`go` listCodec c) (coerce a :: HashMap _ _)
      MapCodec _ _ c -> Compat.liftToJSON (`go` c) (`go` listCodec c) (coerce a :: Map _ _)
      ValueCodec _ -> (coerce a :: JSON.Value)
      EqCodec _ value c -> go value c
      BimapCodec _ g c -> go (g a) c
      EitherCodec _ _ c1 c2 -> case (coerce a :: Either _ _) of
        Left a1 -> go a1 c1
        Right a2 -> go a2 c2
      ReferenceCodec _ c -> go a c

-- | Implement 'JSON.toEncoding' via a type's codec.
toEncodingViaCodec :: (HasCodec a) => a -> JSON.Encoding
toEncodingViaCodec = toEncodingVia codec

toSeriesViaCodec :: (HasObjectCodec a) => a -> JSON.Series
toSeriesViaCodec = toSeriesVia objectCodec

toSeriesVia :: ObjectCodec a void -> a -> JSON.Series
toSeriesVia = flip goObject
  where
    goObject :: a -> ObjectCodec a void -> JSON.Series
    goObject a = \case
      RequiredKeyCodec k c _ -> JSON.pair (Compat.toKey (unKeyName k)) (toEncodingVia c (coerce a))
      OptionalKeyCodec k c _ -> case (coerce a :: Maybe _) of
        Nothing -> mempty :: JSON.Series
        Just b -> JSON.pair (Compat.toKey (unKeyName k)) (toEncodingVia c b)
      OptionalKeyWithDefaultCodec k c _ _ -> goObject (Just a) (optionalKeyCodec (unKeyName k) c Nothing)
      OptionalKeyWithOmittedDefaultCodec k c defaultValue _ ->
        if coerce a == defaultValue
          then mempty
          else goObject a (optionalKeyWithDefaultCodec (unKeyName k) (coerce c) (coerce defaultValue) Nothing)
      PureCodec _ -> mempty :: JSON.Series
      BimapCodec _ g c -> goObject (g a) c
      EitherCodec _ _ c1 c2 -> case (coerce a :: Either _ _) of
        Left a1 -> goObject a1 c1
        Right a2 -> goObject a2 c2
      DiscriminatedUnionCodec propertyName mapping _ ->
        case mapping a of
          (discriminatorValue, c) ->
            JSON.pair (Compat.toKey (unKeyName propertyName)) (JSON.toEncoding discriminatorValue) <> goObject a c
      ApCodec oc1 oc2 -> goObject a oc1 <> goObject a oc2

-- | Implement 'JSON.toEncoding' via the given codec.
toEncodingVia :: ValueCodec a void -> a -> JSON.Encoding
toEncodingVia = flip go
  where
    go :: a -> ValueCodec a void -> JSON.Encoding
    go a = \case
      PrimitiveCodec _ _ t -> primitiveToEncoding t (coerceToPrimitive t a)
      VoidCodec _ -> absurd (coerce a :: Void)
      ArrayOfCodec _ _ _ c -> JSON.list (`go` c) (V.toList (coerce a :: Vector _))
      ObjectOfCodec _ _ oc -> JSON.pairs (toSeriesVia oc a)
      HashMapCodec _ _ c -> Compat.liftToEncoding (`go` c) (`go` listCodec c) (coerce a :: HashMap _ _)
      MapCodec _ _ c -> Compat.liftToEncoding (`go` c) (`go` listCodec c) (coerce a :: Map _ _)
      ValueCodec _ -> JSON.value (coerce a :: JSON.Value)
      EqCodec _ value c -> go value c
      BimapCodec _ g c -> go (g a) c
      EitherCodec _ _ c1 c2 -> case (coerce a :: Either _ _) of
        Left a1 -> go a1 c1
        Right a2 -> go a2 c2
      ReferenceCodec _ c -> go a c

-- | Coerce a value to the type that a 'PrimitiveType' stands for.
coerceToPrimitive :: (Coercible a p) => PrimitiveType p -> a -> p
coerceToPrimitive _ = coerce

-- | The JSON of a primitive value.
primitiveToJSON :: PrimitiveType p -> p -> JSON.Value
primitiveToJSON t p = case t of
  PrimitiveTypeNull -> JSON.Null
  PrimitiveTypeBool -> toJSON p
  PrimitiveTypeString s _ -> withPlainStringType s (toJSON p)
  PrimitiveTypeTime tt -> withTimeType tt (toJSON p)
  PrimitiveTypeNumber nt -> numberTypeToJSON nt p

-- | The encoding of a primitive value: see 'primitiveToJSON'.
primitiveToEncoding :: PrimitiveType p -> p -> JSON.Encoding
primitiveToEncoding t p = case t of
  PrimitiveTypeNull -> JSON.null_
  PrimitiveTypeBool -> JSON.bool p
  PrimitiveTypeString s _ -> withPlainStringType s (JSON.toEncoding p)
  PrimitiveTypeTime tt -> withTimeType tt (JSON.toEncoding p)
  PrimitiveTypeNumber nt -> numberTypeToEncoding nt p
