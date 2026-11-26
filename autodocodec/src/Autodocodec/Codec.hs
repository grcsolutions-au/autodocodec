{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TypeApplications #-}
-- Because Eq is a superclass of Hashable in newer versions.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

module Autodocodec.Codec where

import Autodocodec.Finite
import Control.Applicative ((<|>))
import Control.Monad
import Control.Monad.State
import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import qualified Data.Aeson as JSON
import Data.Aeson.Encoding (unsafeToEncoding)
import qualified Data.Aeson.Types as JSON
import Data.Bifunctor (first)
import Data.Coerce (Coercible, coerce)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Hashable
import Data.Int (Int16, Int32, Int64, Int8)
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Scientific as Scientific
import Data.Set (Set)
import qualified Data.Set as S
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as LT
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Builder.Int as TB
import Data.Text.Lazy.Builder.Scientific (formatScientificBuilder)
import Data.Time (Day, LocalTime, TimeOfDay, UTCTime, ZonedTime)
import Data.UUID.Types (UUID)
import Data.Validity
import Data.Validity.Scientific ()
import Data.Vector (Vector)
import qualified Data.Vector as V
import Data.Void
import Data.Word
import GHC.Generics (Generic)
import Math.NumberTheory.Logarithms (integerLog10)
import Numeric.Natural
#if MIN_VERSION_aeson(2,0,0)
import Data.Aeson.KeyMap (KeyMap)
import qualified Data.Aeson.KeyMap as KM
#endif

-- $setup
-- >>> import Autodocodec.Aeson (toJSONVia, toJSONViaCodec, toJSONObjectVia, toJSONObjectViaCodec, parseJSONVia, parseJSONViaCodec, parseJSONObjectVia, parseJSONObjectViaCodec)
-- >>> import qualified Autodocodec.Aeson.Compat as Compat
-- >>> import Autodocodec.Class (HasCodec(codec), requiredField)
-- >>> import qualified Data.Aeson as JSON
-- >>> import qualified Data.HashMap.Strict as HM
-- >>> import Data.Aeson (Value(..))
-- >>> import qualified Data.Vector as Vector
-- >>> import Data.Int
-- >>> import Data.Word
-- >>> :set -XOverloadedStrings
-- >>> :set -XOverloadedLists
-- >>> :set -XLambdaCase

-- | A Self-documenting encoder and decoder,
--
-- also called an "Autodocodec".
--
-- In an ideal situation, this type would have only one type parameter: 'Codec value'.
-- This does not work very well because we want to be able to implement 'Functor' and 'Applicative', which each require a kind '* -> *'.
-- So instead we use two type parameters.
--
-- The two type parameters correspond to the phase in which they are used:
--
-- * The @input@ parameter is used for the type that is used during encoding of a value, so it's the @input@ to the codec.
-- * The @output@ parameter is used for the type that is used during decoding of a value, so it's the @output@ of the codec.
-- * Both parameters are unused during documentation.

-- | The name of the type that a decoder expects, which it puts in its error
-- messages: "parsing Example failed, expected Object, but encountered String".
--
-- Without one, the error names the type that aeson parses, like @KeyMap@ or
-- @Text@.  It isn't documentation: see 'SchemaName' for the name of a schema.
newtype Label = Label {unLabel :: Text}
  deriving stock (Eq, Ord, Generic)
  deriving newtype (Show, IsString, Hashable)

-- | The name of a schema, which is what references to it use: see 'ReferenceCodec'.
newtype SchemaName = SchemaName {unSchemaName :: Text}
  deriving stock (Eq, Ord, Generic)
  deriving newtype (Show, IsString, Hashable)

-- | The name of a key in a JSON object.
newtype KeyName = KeyName {unKeyName :: Text}
  deriving stock (Eq, Ord, Generic)
  deriving newtype (Show, IsString, Hashable)

type role Codec _ representational representational

data Codec context input output where
  -- | Encode a value of the primitive JSON type that the 'PrimitiveType'
  -- stands for, and decode one as it: @null@, a @boolean@, a @string@ or a
  -- @number@.
  --
  -- The type @p@ doesn't appear in the result, so interpreters can't see it.
  -- The 'PrimitiveType' is a runtime witness to it: matching on it tells the
  -- compiler which type @p@ is.
  PrimitiveCodec ::
    (Coercible a p, Coercible b p) =>
    -- | Documentation: see 'Docs'.
    Docs a ->
    -- | The name of the type, for error messages: see 'Label'.
    Maybe Label ->
    -- | The type of the value, with its bounds, which are checked and
    -- documented
    PrimitiveType p ->
    ValueCodec a b
  -- | Decode no value: a codec of a type with no values, like 'Void'.
  --
  -- There is nothing to encode, and every value fails to decode.  It is
  -- documented as matching no value.
  VoidCodec ::
    (Coercible a Void) =>
    -- | Documentation: see 'Docs'.
    Docs a ->
    ValueCodec a b
  -- | Encode a 'Map' or 'HashMap' as an object, and decode any object as one.
  KeyValueCodec ::
    (FromJSONKey k, ToJSONKey k, Coercible a (f k v), Coercible b (f k v)) =>
    -- | Documentation: see 'Docs'.
    Docs a ->
    -- | The name of the type, for error messages: see 'Label'.
    Maybe Label ->
    -- | Codec for the values
    JSONCodec v ->
    -- | Which container the keys and values are in
    KeyValueType f k ->
    ValueCodec a b
  -- | Encode a 'JSON.Value', and decode any 'JSON.Value'.
  ValueCodec ::
    (Coercible JSON.Value a, Coercible JSON.Value b) =>
    -- | Documentation: see 'Docs'.
    Docs a ->
    ValueCodec a b
  -- | Encode a 'Vector' of values as an @array@ value, and decode an @array@ value as a 'Vector' of values.
  ArrayOfCodec ::
    (Coercible a (Vector input), Coercible b (Vector output)) =>
    -- | Documentation: see 'Docs'.
    Docs a ->
    -- | The name of the type, for error messages: see 'Label'.
    Maybe Label ->
    -- | Bounds on the number of items, these are checked and documented
    ArrayBounds ->
    ValueCodec input output ->
    ValueCodec a b
  -- | Encode a value as a an @object@ value using the given 'ObjectCodec', and decode an @object@ value as a value using the given 'ObjectCodec'.
  ObjectOfCodec ::
    -- | Documentation: see 'Docs'.
    Docs input ->
    -- | The name of the type, for error messages: see 'Label'.
    Maybe Label ->
    ObjectCodec input output ->
    ValueCodec input output
  -- | Match a given value using its 'Eq' instance during decoding, and encode exactly that value during encoding.
  EqCodec ::
    (Show value, Eq value, Coercible a value, Coercible b value) =>
    -- | Documentation: see 'Docs'.
    Docs a ->
    -- | Value to match
    value ->
    -- | Codec for the value
    JSONCodec value ->
    ValueCodec a b
  -- | Map a codec in both directions.
  --
  -- This is not strictly dimap, because the decoding function is allowed to fail,
  -- but we can implement dimap using this function by using a decoding function that does not fail.
  -- Otherwise we would have to have another constructor here.
  BimapCodec ::
    (oldOutput -> Either String newOutput) ->
    (newInput -> oldInput) ->
    Codec context oldInput oldOutput ->
    Codec context newInput newOutput
  -- | Encode/Decode an 'Either' value
  --
  -- During encoding, encode either value of an 'Either' using their own codec.
  -- During decoding, try to parse the 'Left' side first, and the 'Right' side only when that fails.
  --
  --
  -- This codec is used to implement choice.
  --
  -- Note that this codec works for both values and objects.
  -- However: due to the complex nature of documentation, the documentation may
  -- not be as good as you would hope when you use this codec.
  -- In particular, you should prefer using it for values rather than objects,
  -- because those docs are easier to generate.
  EitherCodec ::
    (Coercible a (Either input1 input2), Coercible b (Either output1 output2)) =>
    -- | Documentation of the union, which only a union of values can have
    UnionDocs context a ->
    -- | What type of union we encode and decode
    !Union ->
    -- | Codec for the 'Left' side
    Codec context input1 output1 ->
    -- | Codec for the 'Right' side
    Codec context input2 output2 ->
    Codec context a b
  -- | Encode/decode a discriminated union of objects
  --
  -- The type of object being encoded/decoded is discriminated by
  -- a designated "discriminator" property on the object which takes a string value.
  --
  -- When encoding, the provided function is applied to the input to obtain a new encoder
  -- for the input. The function 'mapToEncoder' is provided to assist with building these
  -- encoders.
  --
  -- When decoding, the value of the discriminator property is looked up in the `HashMap`
  -- to obtain a decoder for the output. The function `mapToDecoder' is provided
  -- to assist with building these decoders. See examples in 'Usage.hs'.
  --
  -- The 'HashMap' is also used to generate schemas for the type.
  -- In particular, for OpenAPI 3, it will generate a schema with a 'discriminator', as defined
  -- by https://swagger.io/docs/specification/data-models/inheritance-and-polymorphism/
  DiscriminatedUnionCodec ::
    -- | propertyName to use for discrimination
    KeyName ->
    -- | how to encode the input
    (input -> (Discriminator, ObjectCodec input ())) ->
    -- | how to decode the output
    -- The 'SchemaName' is the name to use for the object schema.
    HashMap Discriminator (SchemaName, ObjectCodec Void output) ->
    ObjectCodec input output
  -- | A reference codec
  --
  -- This is used for naming a codec, so that recursive codecs can have a finite schema.
  --
  -- It has no docs of its own: docs around it are docs of what it names, see 'annotateCodec'.
  --
  -- It doesn't _need_ to be recursive, and you may just have wanted to name the codec, but it _may_ be recursive from here downward.
  --
  -- This value MUST be lazy, otherwise we can never define recursive codecs.
  ReferenceCodec ::
    -- | Name
    SchemaName ->
    ~(ValueCodec input output) ->
    ValueCodec input output
  -- | A key of an object, with the codec of its value.
  --
  -- The 'KeyType' says whether the key is required, optional, or optional
  -- with a default, and so what the field is: the value, or a 'Maybe' of it.
  KeyCodec ::
    (Coercible a fieldInput, Coercible b fieldOutput) =>
    -- | Key
    KeyName ->
    -- | Codec for the value
    ValueCodec input output ->
    -- | Documentation of the key: see 'Docs'.
    Docs input ->
    -- | Whether the key is required, and what the field is
    KeyType input output fieldInput fieldOutput ->
    ObjectCodec a b
  -- | To implement 'pure' from 'Applicative'.
  --
  -- Pure is not available for non-object codecs because there is no 'mempty' for 'JSON.Value', which we would need during encoding.
  PureCodec ::
    output ->
    -- |
    --
    -- We have to use 'void' instead of 'Void' here to be able to implement 'Applicative'.
    ObjectCodec void output
  -- | To implement '<*>' from 'Applicative'.
  --
  -- Ap is not available for non-object codecs because we cannot combine ('mappend') two encoded 'JSON.Value's
  ApCodec ::
    ObjectCodec input (output -> newOutput) ->
    ObjectCodec input output ->
    ObjectCodec input newOutput

-- | Bounds on the length of a string, both inclusive.
--
-- These are checked and documented.
type StringBounds = Bounds Word

-- | Which Haskell text type a 'PrimitiveTypeString' string is: they are all
-- documented the same way, as a string of any text.
data PlainStringType s where
  PlainStringTypeText :: PlainStringType Text
  PlainStringTypeLazyText :: PlainStringType LT.Text
  PlainStringTypeString :: PlainStringType String

deriving stock instance Show (PlainStringType s)

-- | The text of a plain string.
plainStringToText :: PlainStringType s -> s -> Text
plainStringToText = \case
  PlainStringTypeText -> id
  PlainStringTypeLazyText -> LT.toStrict
  PlainStringTypeString -> T.pack

-- | A plain string from its text.
plainStringFromText :: PlainStringType s -> Text -> s
plainStringFromText = \case
  PlainStringTypeText -> id
  PlainStringTypeLazyText -> LT.fromStrict
  PlainStringTypeString -> T.unpack

-- | Which primitive JSON value a 'PrimitiveCodec' encodes and decodes, and
-- which Haskell type it is in.
--
-- Interpreters match on this to find out the type, which 'PrimitiveCodec'
-- hides.  The Aeson decoder and encoder use aeson's instances for the type,
-- and the schema generators use it to document the value.
data PrimitiveType p where
  -- | @null@, as '()'
  PrimitiveTypeNull :: PrimitiveType ()
  -- | A @boolean@, as a 'Bool'
  PrimitiveTypeBool :: PrimitiveType Bool
  -- | A @string@ of any text, as the type that the 'PlainStringType' stands
  -- for, with bounds on its length
  PrimitiveTypeString :: !(PlainStringType s) -> !StringBounds -> PrimitiveType s
  -- | A @string@ with a time, as the type that the 'TimeType' stands for
  PrimitiveTypeTime :: !(TimeType t) -> PrimitiveType t
  -- | A @string@ with a UUID, as a 'UUID', in the format that aeson writes it
  -- in, like @550e8400-e29b-41d4-a716-446655440000@
  PrimitiveTypeUUID :: PrimitiveType UUID
  -- | A @number@, as the type that the 'NumberType' stands for, with its
  -- bounds
  PrimitiveTypeNumber :: !(NumberType n) -> PrimitiveType n

deriving stock instance Show (PrimitiveType p)

-- | Which container the keys and values of a 'KeyValueCodec' are in, with the
-- constraints that it needs on its keys.
data KeyValueType f k where
  KeyValueTypeMap :: (Ord k) => KeyValueType Map k
  KeyValueTypeHashMap :: (Eq k, Hashable k) => KeyValueType HashMap k

deriving stock instance Show (KeyValueType f k)

-- | Use aeson's instances for the container that a 'KeyValueType' stands for.
withKeyValueType :: (FromJSONKey k, ToJSONKey k) => KeyValueType f k -> ((JSON.FromJSON1 (f k), JSON.ToJSON1 (f k)) => r) -> r
withKeyValueType t r = case t of
  KeyValueTypeMap -> r
  KeyValueTypeHashMap -> r

-- | Build the container that a 'KeyValueType' stands for from its keys and
-- values.  A later value for a key replaces an earlier one.
keyValueTypeFromList :: KeyValueType f k -> [(k, v)] -> f k v
keyValueTypeFromList = \case
  KeyValueTypeMap -> Map.fromList
  KeyValueTypeHashMap -> HashMap.fromList

-- | Whether the key of a 'KeyCodec' is required, and what its field is.
--
-- The first two types are those of the codec of the value, and the last two
-- are those of the field.
data KeyType input output fieldInput fieldOutput where
  -- | The key must be there.  The field is the value.
  KeyTypeRequired :: KeyType i o i o
  -- | The key may be missing.  The field is 'Nothing' when it is.
  KeyTypeOptional :: KeyType i o (Maybe i) (Maybe o)
  -- | The key may be missing.  The field is this default value when it is.
  KeyTypeOptionalWithDefault :: v -> !(DefaultEncoding v) -> KeyType v v v v

-- | Whether a 'KeyTypeOptionalWithDefault' key is written when its value is
-- the default.
data DefaultEncoding v where
  -- | The key is always written.
  DefaultEncodingWritten :: DefaultEncoding v
  -- | The key is left out when its value is equal to the default.
  DefaultEncodingOmitted :: (Eq v) => DefaultEncoding v

-- | The value to write for a key, given its field, or 'Nothing' if the key is
-- left out.
--
-- >>> keyValueToEncode (KeyTypeOptionalWithDefault (5 :: Int) DefaultEncodingOmitted) 5
-- Nothing
-- >>> keyValueToEncode (KeyTypeOptionalWithDefault (5 :: Int) DefaultEncodingOmitted) 6
-- Just 6
keyValueToEncode :: KeyType input output fieldInput fieldOutput -> fieldInput -> Maybe input
keyValueToEncode kt a = case kt of
  KeyTypeRequired -> Just a
  KeyTypeOptional -> a
  KeyTypeOptionalWithDefault defaultValue enc -> case enc of
    DefaultEncodingWritten -> Just a
    DefaultEncodingOmitted -> if a == defaultValue then Nothing else Just a

-- | Decode the field of a key from what was found at the key, if anything,
-- with the action for a required key that is missing.
--
-- >>> keyValueToDecode (KeyTypeRequired :: KeyType Int Int Int Int) (Left "missing" :: Either String Int) Right Nothing
-- Left "missing"
-- >>> keyValueToDecode (KeyTypeOptional :: KeyType Int Int (Maybe Int) (Maybe Int)) (Left "missing" :: Either String Int) Right Nothing
-- Right Nothing
keyValueToDecode :: (Applicative f) => KeyType input output fieldInput fieldOutput -> f output -> (raw -> f output) -> Maybe raw -> f fieldOutput
keyValueToDecode kt missingRequired parse mRaw = case kt of
  KeyTypeRequired -> maybe missingRequired parse mRaw
  KeyTypeOptional -> traverse parse mRaw
  KeyTypeOptionalWithDefault defaultValue _ -> maybe (pure defaultValue) parse mRaw

-- | Use the instances of the type that a 'PlainStringType' stands for.
withPlainStringType :: PlainStringType s -> ((Show s, FromJSON s, ToJSON s) => r) -> r
withPlainStringType t r = case t of
  PlainStringTypeText -> r
  PlainStringTypeLazyText -> r
  PlainStringTypeString -> r

-- | Which Haskell time type a 'PrimitiveTypeTime' string is.
--
-- They are in the format that aeson writes them in.
data TimeType t where
  -- | A date, like @2016-07-22@
  TimeTypeDay :: TimeType Day
  -- | A date and time with no offset from UTC, like @2016-07-22T07:40:00@
  TimeTypeLocalTime :: TimeType LocalTime
  -- | A date and time in UTC, like @2016-07-22T00:00:00Z@
  --
  -- aeson accepts any offset when parsing one, and converts it to UTC.
  TimeTypeUTCTime :: TimeType UTCTime
  -- | A time of day with no offset from UTC, like @12:33:15@
  TimeTypeTimeOfDay :: TimeType TimeOfDay
  -- | A date and time with an offset from UTC, like @2016-07-22T07:40:00+03:00@
  TimeTypeZonedTime :: TimeType ZonedTime

deriving stock instance Show (TimeType t)

-- | Use the instances of the type that a 'TimeType' stands for.
withTimeType :: TimeType t -> ((Show t, FromJSON t, ToJSON t) => r) -> r
withTimeType t r = case t of
  TimeTypeDay -> r
  TimeTypeLocalTime -> r
  TimeTypeUTCTime -> r
  TimeTypeTimeOfDay -> r
  TimeTypeZonedTime -> r

-- | Check the text of a string against its length bounds.
--
-- Decoders check the text before turning it into the type that a
-- 'PlainStringType' stands for.
--
-- The length is only looked at if there is a bound, and only as far as the
-- bound, so a long string isn't counted to its end to check a small upper
-- bound.
--
-- >>> either (const False) (const True) (checkStringBounds emptyBounds undefined)
-- True
checkStringBounds :: StringBounds -> Text -> Either String Text
checkStringBounds bounds s = s <$ checkLength bounds (compareLengthWith (T.compareLength s)) ("String " <> show s)

-- | The text of a time, as aeson writes it.
--
-- For interpreters that work with the text of a string rather than JSON, like
-- the YAML encoder.
timeTypeToText :: TimeType t -> t -> Text
timeTypeToText t a = withTimeType t $ case JSON.toJSON a of
  JSON.String text -> text
  -- aeson writes every time type as a string.
  v -> error $ "timeTypeToText: aeson did not write a string, but " <> show v

-- | Read a time of the type that a 'TimeType' stands for from its text, as aeson does.
timeTypeFromText :: TimeType t -> Text -> Either String t
timeTypeFromText t text = withTimeType t $ JSON.parseEither JSON.parseJSON (JSON.String text)

-- | The text of a UUID, as aeson writes it.
--
-- For interpreters that work with the text of a string rather than JSON, like
-- the YAML encoder.
uuidToText :: UUID -> Text
uuidToText u = case JSON.toJSON u of
  JSON.String text -> text
  -- aeson writes a UUID as a string.
  v -> error $ "uuidToText: aeson did not write a string, but " <> show v

-- | Read a UUID from its text, as aeson does.
uuidFromText :: Text -> Either String UUID
uuidFromText text = JSON.parseEither JSON.parseJSON (JSON.String text)

-- | Bounds on the number of items in an array, both inclusive.
--
-- These are checked and documented.
type ArrayBounds = Bounds Word

-- | Check the number of items in an array against its bounds.
checkArrayBounds :: ArrayBounds -> Vector a -> Either String (Vector a)
checkArrayBounds bounds v = v <$ checkLength bounds (compare len) (unwords ["Array of", show len, "items"])
  where
    len = fromIntegral (V.length v) :: Word

-- | Check a length against bounds, without looking at it if there are none.
--
-- The length is given as a function that compares it with a number, so that
-- it is only computed as far as it needs to be.  What has the length is only
-- described in the error.
checkLength :: Bounds Word -> (Word -> Ordering) -> String -> Either String ()
checkLength Bounds {..} compareLengthTo what = do
  case boundsLower of
    Just lo | compareLengthTo lo == LT -> Left $ unwords [what, "is shorter than the lower bound", show lo]
    _ -> Right ()
  case boundsUpper of
    Just hi | compareLengthTo hi == GT -> Left $ unwords [what, "is longer than the upper bound", show hi]
    _ -> Right ()

-- | Compare a length with a number, using a comparison that takes a bounded
-- type, like 'T.compareLength'.
--
-- A number that doesn't fit in that type is more than any length.
compareLengthWith :: forall i. (Integral i, Bounded i) => (i -> Ordering) -> Word -> Ordering
compareLengthWith compareTo n
  | toInteger n > toInteger (maxBound :: i) = LT
  | otherwise = compareTo (fromIntegral n)

-- | The documentation of a value codec: descriptions, a title and an example.
--
-- These are documentation only: they are not checked during decoding.
-- Interpreters that have no place for a kind of doc ignore it.
--
-- Docs combine with '<>', outer docs first:
--
-- * all the descriptions are kept, the outer ones first;
-- * the outer title and example win, because they describe the more specific use.
--
-- The example is a value that the codec encodes when its documentation is
-- made, so it always fits the codec.
--
-- Formats aren't here, because they say what the value looks like: see
-- 'TimeType'.
data Docs a = Docs
  { -- | Human-readable descriptions, outermost first
    docsDescriptions :: [Text],
    -- | A short title for the schema
    docsTitle :: Maybe Text,
    -- | An example value
    docsExample :: Maybe a
  }
  deriving (Show, Eq, Functor, Generic)

instance Semigroup (Docs a) where
  Docs ds1 t1 e1 <> Docs ds2 t2 e2 = Docs (ds1 <> ds2) (t1 <|> t2) (e1 <|> e2)

instance Monoid (Docs a) where
  mempty = Docs [] Nothing Nothing

-- | Docs with one description.
descriptionDocs :: Text -> Docs a
descriptionDocs t = mempty {docsDescriptions = [t]}

-- | The descriptions of docs as one text, one per line, if there are any.
docsDescription :: Docs a -> Maybe Text
docsDescription ds = case docsDescriptions ds of
  [] -> Nothing
  ts -> Just (T.intercalate (T.singleton '\n') ts)

-- | Whether there are no docs.
nullDocs :: Docs a -> Bool
nullDocs (Docs ds t e) = null ds && null t && null e

-- | The docs of an 'EitherCodec'.
--
-- Only a union of values has docs: an object codec has nowhere to show them.
data UnionDocs context a where
  UnionDocs :: Docs a -> UnionDocs JSON.Value a
  NoUnionDocs :: UnionDocs context a

deriving instance (Show a) => Show (UnionDocs context a)

-- | The docs of a union, which are 'mempty' for a union of objects.
unionDocs :: UnionDocs context a -> Docs a
unionDocs = \case
  UnionDocs d -> d
  NoUnionDocs -> mempty

data Bounds a = Bounds
  { -- | Lower bound, inclusive
    boundsLower :: !(Maybe a),
    -- Upper bound, inclusive
    boundsUpper :: !(Maybe a)
  }
  deriving (Show, Eq, Ord, Generic, Functor)

instance (Validity a) => Validity (Bounds a)

emptyBounds :: Bounds a
emptyBounds = Bounds Nothing Nothing

boundedBounds :: (Bounded a) => Bounds a
boundedBounds =
  Bounds
    { boundsLower = Just minBound,
      boundsUpper = Just maxBound
    }

-- | Check if a number falls within given 'NumberBounds'.
checkBounds :: (Show a, Ord a) => Bounds a -> a -> Either String a
checkBounds bounds s = first (\why -> unwords ["Number", show s, why]) (boundsReason bounds s)

-- | Check a value against bounds, with why it is outside them, like
-- @is bigger than the upper bound 127@.
boundsReason :: (Show a, Ord a) => Bounds a -> a -> Either String a
boundsReason Bounds {..} s =
  case boundsLower of
    Just lo | s < lo -> Left $ unwords ["is smaller than the lower bound", show lo]
    _ -> case boundsUpper of
      Just hi | s > hi -> Left $ unwords ["is bigger than the upper bound", show hi]
      _ -> Right s

-- | Check that an integer is a multiple of the given one, if there is one.
--
-- A multiple of @0@ is not checked.
checkMultipleOf :: (Integral i, Show i) => Maybe i -> i -> Either String i
checkMultipleOf mm i = case mm of
  Just m
    | m /= 0,
      i `rem` m /= 0 ->
        Left $ unwords ["number", show i, "is not a multiple of", show m]
  _ -> Right i

-- | Which Haskell integer type a 'ScientificTypeIntegral' number is.
--
-- Interpreters match on this to find out the type: see 'withIntegralType'.
-- The decoders convert a number to the type with 'integralTypeFromScientific',
-- which says why a number isn't of the type.
data IntegralType i where
  IntegralTypeInteger :: IntegralType Integer
  IntegralTypeNatural :: IntegralType Natural
  IntegralTypeInt :: IntegralType Int
  IntegralTypeInt8 :: IntegralType Int8
  IntegralTypeInt16 :: IntegralType Int16
  IntegralTypeInt32 :: IntegralType Int32
  IntegralTypeInt64 :: IntegralType Int64
  IntegralTypeWord :: IntegralType Word
  IntegralTypeWord8 :: IntegralType Word8
  IntegralTypeWord16 :: IntegralType Word16
  IntegralTypeWord32 :: IntegralType Word32
  IntegralTypeWord64 :: IntegralType Word64

deriving instance Show (IntegralType i)

-- | Use the instances of the integer type that an 'IntegralType' stands for.
--
-- Each branch of the @case@ knows the type, so it has its instances.
withIntegralType :: IntegralType i -> ((Integral i, Show i, FromJSON i, ToJSON i) => r) -> r
withIntegralType t r = case t of
  IntegralTypeInteger -> r
  IntegralTypeNatural -> r
  IntegralTypeInt -> r
  IntegralTypeInt8 -> r
  IntegralTypeInt16 -> r
  IntegralTypeInt32 -> r
  IntegralTypeInt64 -> r
  IntegralTypeWord -> r
  IntegralTypeWord8 -> r
  IntegralTypeWord16 -> r
  IntegralTypeWord32 -> r
  IntegralTypeWord64 -> r

-- | The range of the integer type that an 'IntegralType' stands for.
integralTypeBounds :: IntegralType i -> Bounds i
integralTypeBounds = \case
  IntegralTypeInteger -> emptyBounds
  IntegralTypeNatural -> Bounds {boundsLower = Just 0, boundsUpper = Nothing}
  IntegralTypeInt -> boundedBounds
  IntegralTypeInt8 -> boundedBounds
  IntegralTypeInt16 -> boundedBounds
  IntegralTypeInt32 -> boundedBounds
  IntegralTypeInt64 -> boundedBounds
  IntegralTypeWord -> boundedBounds
  IntegralTypeWord8 -> boundedBounds
  IntegralTypeWord16 -> boundedBounds
  IntegralTypeWord32 -> boundedBounds
  IntegralTypeWord64 -> boundedBounds

-- | The name of the integer type that an 'IntegralType' stands for, like
-- @Int8@.
integralTypeName :: IntegralType i -> String
integralTypeName t = drop (length ("IntegralType" :: String)) (show t)

-- | Convert a 'Scientific' read from JSON to the integer type that an
-- 'IntegralType' stands for, or say why it isn't one.
--
-- A bounded type is converted with 'toBoundedIntegerOrErrorReason', which
-- says whether the number isn't an integer, or is outside the range of the
-- type.  An 'Integer' or 'Natural' is converted with aeson's instance, after
-- the checks that it would fail: the number must be an integer, a 'Natural'
-- mustn't be negative, and the exponent of the number must be at most
-- @1024@, as aeson requires, so that a number like @1e1000000000@ isn't
-- turned into an integer with a billion digits.
--
-- This is safe for numbers with any exponent.
--
-- >>> integralTypeFromScientific IntegralTypeInt8 200
-- Left "number 200 is bigger than the upper bound 127"
-- >>> integralTypeFromScientific IntegralTypeInt8 1.5
-- Left "number 1.5 is not an integer"
integralTypeFromScientific :: IntegralType i -> Scientific -> Either String i
integralTypeFromScientific t s = case t of
  IntegralTypeInteger -> unbounded
  IntegralTypeNatural
    | Scientific.isInteger s && s < 0 -> Left $ unwords [number, "is smaller than the lower bound 0"]
    | otherwise -> unbounded
  IntegralTypeInt -> bounded
  IntegralTypeInt8 -> bounded
  IntegralTypeInt16 -> bounded
  IntegralTypeInt32 -> bounded
  IntegralTypeInt64 -> bounded
  IntegralTypeWord -> bounded
  IntegralTypeWord8 -> bounded
  IntegralTypeWord16 -> bounded
  IntegralTypeWord32 -> bounded
  IntegralTypeWord64 -> bounded
  where
    number = "number " <> T.unpack (canonicalNumberText s)
    notAnInteger = unwords [number, "is not an integer"]
    unbounded :: (FromJSON j) => Either String j
    unbounded
      | not (Scientific.isInteger s) = Left notAnInteger
      | Scientific.base10Exponent s > 1024 =
          Left $ unwords [number, "has an exponent of", show (Scientific.base10Exponent s) <> ", but it must not be greater than 1024"]
      | otherwise = case JSON.parse JSON.parseJSON (JSON.Number s) of
          JSON.Success i -> Right i
          JSON.Error err -> Left err
    bounded :: forall j. (Integral j, Bounded j, Show j) => Either String j
    bounded = first reason (Scientific.toBoundedIntegerOrErrorReason s)
      where
        reason = \case
          NotAnInteger -> notAnInteger
          AboveUpperBound -> unwords [number, "is bigger than the upper bound", show (maxBound :: j)]
          BelowLowerBound -> unwords [number, "is smaller than the lower bound", show (minBound :: j)]

-- | Which floating point type a 'NumberTypeIEEE754' number is.
data FloatingType f where
  FloatingTypeDouble :: FloatingType Double
  FloatingTypeFloat :: FloatingType Float

deriving instance Show (FloatingType f)

-- | Use the instances of the floating point type that a 'FloatingType' stands for.
withFloatingType :: FloatingType f -> ((RealFloat f, Show f, FromJSON f, ToJSON f) => r) -> r
withFloatingType t r = case t of
  FloatingTypeDouble -> r
  FloatingTypeFloat -> r

-- | The name of the floating point type that a 'FloatingType' stands for.
floatingTypeName :: FloatingType f -> String
floatingTypeName = \case
  FloatingTypeDouble -> "Double"
  FloatingTypeFloat -> "Float"

-- | Which Haskell type a 'PrimitiveTypeNumber' decodes a @number@ value as,
-- and encodes it from, with its bounds.
--
-- 'PrimitiveCodec' hides the type, so interpreters match on this to find out
-- which type it is: see 'withNumberType'.
data NumberType n where
  -- | A number of a type whose every value is a 'Scientific': an integer
  -- type or 'Scientific'.
  --
  -- Its values and its bounds can always be converted to a 'Scientific':
  -- see 'scientificTypeToScientific'.
  NumberTypeIsScientific ::
    !(ScientificType n) ->
    -- | Bounds for the number, these are checked and documented
    !(Bounds n) ->
    NumberType n
  -- | A 'Double' or 'Float', with the values that aren't finite that it
  -- decodes and documents, and its bounds.
  --
  -- It decodes and documents numbers within the finite range of the type
  -- and its bounds, and the values that aren't finite that its options
  -- allow, as strings: see 'ieee754NonFinite'.  It encodes every value,
  -- whatever the options and the bounds: see 'numberTypeToJSON'.
  --
  -- Its bounds are finite, so they can always be converted to a
  -- 'Scientific', but its values can't: see 'floatToScientific'.
  NumberTypeIEEE754 ::
    !(FloatingType f) ->
    !NonFiniteOptions ->
    -- | Bounds for the number, these are checked and documented: see
    -- 'toFiniteLowerBound' and 'toFiniteUpperBound', or 'toFiniteLowerBoundTH'
    -- and 'toFiniteUpperBoundTH' to check them when the code compiles.  A
    -- bound on a side also stops the infinity on that side from decoding.
    !(Bounds (Finite f)) ->
    NumberType f

-- | Shown as the derived instance would be.  It can't be derived: showing
-- the bounds needs the 'Show' instance that 'withScientificType' or
-- 'withFloatingType' provides.
instance Show (NumberType n) where
  showsPrec d = \case
    NumberTypeIsScientific t bounds ->
      withScientificType t $
        showParen (d > 10) $
          showString "NumberTypeIsScientific " . showsPrec 11 t . showString " " . showsPrec 11 bounds
    NumberTypeIEEE754 t o bounds ->
      withFloatingType t $
        showParen (d > 10) $
          showString "NumberTypeIEEE754 "
            . showsPrec 11 t
            . showString " "
            . showsPrec 11 o
            . showString " "
            . showsPrec 11 bounds

-- | Which Haskell type a 'NumberTypeIsScientific' number is: a type whose
-- every value is a 'Scientific'.
data ScientificType n where
  -- | An integer of the type that the 'IntegralType' stands for
  ScientificTypeIntegral ::
    !(IntegralType i) ->
    -- | multipleOf: the integer must be a multiple of this, if it is given,
    -- and not @0@.  This is checked and documented.
    !(Maybe i) ->
    ScientificType i
  -- | Any number that JSON can hold
  ScientificTypeScientific ::
    -- | minimumExponent: if it is given, the number must be a multiple of
    -- @10 ^ minimumExponent@.
    -- This is the smallest power of ten the number may have a digit for:
    -- @-2@ allows two decimal places.
    -- It is checked, without dividing, see 'isMultipleOfPowerOfTen', and
    -- documented as a @multipleOf@.
    --
    -- Only 'Scientific' has this: 'Double' and 'Float' are binary, so a
    -- decimal like @0.1@ isn't exact in them.
    !(Maybe Int) ->
    ScientificType Scientific

-- | Shown as the derived instance would be.  It can't be derived: showing the
-- @multipleOf@ of a 'ScientificTypeIntegral' needs the 'Show' instance that
-- 'withIntegralType' provides.
instance Show (ScientificType n) where
  showsPrec d = \case
    ScientificTypeIntegral t mm ->
      withIntegralType t $
        showParen (d > 10) $
          showString "ScientificTypeIntegral " . showsPrec 11 t . showString " " . showsPrec 11 mm
    ScientificTypeScientific me ->
      showParen (d > 10) $ showString "ScientificTypeScientific " . showsPrec 11 me

-- | Use the instances of the type that a 'NumberType' stands for.
withNumberType :: NumberType n -> ((Show n, Ord n, ToJSON n) => r) -> r
withNumberType t r = case t of
  NumberTypeIsScientific st _ -> withScientificType st r
  NumberTypeIEEE754 ft _ _ -> withFloatingType ft r

-- | Use the instances of the type that a 'ScientificType' stands for.
withScientificType :: ScientificType n -> ((Show n, Ord n, ToJSON n) => r) -> r
withScientificType t r = case t of
  ScientificTypeIntegral it _ -> withIntegralType it r
  ScientificTypeScientific _ -> r

-- | Check a number against what its type says it must be a multiple of: the
-- @multipleOf@ of an integer, or the minimum exponent of a 'Scientific'.
scientificTypeCheckMultiple :: ScientificType n -> n -> Either String n
scientificTypeCheckMultiple t n = case t of
  ScientificTypeIntegral it mm -> withIntegralType it (checkMultipleOf mm n)
  ScientificTypeScientific me -> checkMinimumExponent me n

-- | The number that a number of this type is documented as a multiple of, if
-- any: the @multipleOf@ of an integer, or @10 ^ minimumExponent@ for a
-- 'Scientific'.
scientificTypeMultipleOf :: ScientificType n -> Maybe n
scientificTypeMultipleOf = \case
  ScientificTypeIntegral it mm -> withIntegralType it (abs <$> mm)
  ScientificTypeScientific me -> minimumExponentMultipleOf me

-- | The range of the type that a 'ScientificType' stands for: the range of
-- an integer type.  A 'Scientific' has none.
scientificTypeRange :: ScientificType n -> Bounds n
scientificTypeRange = \case
  ScientificTypeIntegral it _ -> integralTypeBounds it
  ScientificTypeScientific _ -> emptyBounds

-- | The bounds that a number is documented with: its own bounds, and the
-- range of its type on a side where it has none, see 'scientificTypeRange'.
--
-- Its own bounds are values of its type, so they are always within that range.
effectiveScientificBounds :: ScientificType n -> Bounds n -> Bounds n
effectiveScientificBounds t bounds =
  Bounds
    { boundsLower = boundsLower bounds <|> boundsLower range,
      boundsUpper = boundsUpper bounds <|> boundsUpper range
    }
  where
    range = scientificTypeRange t

-- | A number of the type that a 'ScientificType' stands for, as a 'Scientific'.
scientificTypeToScientific :: ScientificType n -> n -> Scientific
scientificTypeToScientific = \case
  ScientificTypeIntegral t _ -> withIntegralType t fromIntegral
  ScientificTypeScientific _ -> id

-- | The bounds that a number is documented with, as 'Scientific's.
--
-- An integer or a 'Scientific' has the bounds of 'effectiveScientificBounds',
-- and a 'Double' or 'Float' its own bounds, which are finite.
numberTypeScientificBounds :: NumberType n -> Bounds Scientific
numberTypeScientificBounds = \case
  NumberTypeIsScientific t bounds -> scientificTypeToScientific t <$> effectiveScientificBounds t bounds
  NumberTypeIEEE754 t _ bounds -> withFloatingType t (finiteToScientific <$> bounds)

-- | The number that a number of this type is documented as a multiple of, if
-- any, as a 'Scientific': see 'scientificTypeMultipleOf'.  A 'Double' or
-- 'Float' has none.
numberTypeScientificMultipleOf :: NumberType n -> Maybe Scientific
numberTypeScientificMultipleOf = \case
  NumberTypeIsScientific t _ -> scientificTypeToScientific t <$> scientificTypeMultipleOf t
  NumberTypeIEEE754 {} -> Nothing

-- | A 'Double' or 'Float' as a 'Scientific', or which value it is if it isn't
-- finite.
--
-- A finite number is converted with 'fromFloatDigits', which gives the
-- shortest digits that are the same number.
--
-- >>> map floatToScientific [1.5, 0 / 0 :: Double]
-- [Right 1.5,Left NotANumber]
floatToScientific :: (RealFloat f) => f -> Either NonFinite Scientific
floatToScientific f = maybe (Right (Scientific.fromFloatDigits f)) Left (nonFiniteOf f)

-- | Convert a 'Scientific' read from JSON to the type that a 'ScientificType'
-- stands for.
--
-- An integer is converted with 'integralTypeFromScientific', which says why
-- a number isn't of its type.
--
-- This is safe for numbers with any exponent.
scientificTypeFromScientific :: ScientificType n -> Scientific -> Either String n
scientificTypeFromScientific t s = case t of
  ScientificTypeIntegral it _ -> integralTypeFromScientific it s
  ScientificTypeScientific _ -> Right s

-- | Convert a 'Scientific' read from JSON to the floating point type that a
-- 'FloatingType' stands for.
--
-- It is converted as aeson does, with 'toBoundedRealFloat' rather than
-- 'toRealFloat', so that a number outside the finite range of the type,
-- like @1e400@, fails instead of becoming infinity.  A number too small for
-- the type, like @1e-400@, becomes @0@, as it does in aeson.
-- A 'Scientific' has no negative zero, so @-0.0@ becomes @0.0@, as in aeson.
--
-- This is safe for numbers with any exponent.
ieee754FromScientific :: FloatingType f -> Scientific -> Either String f
ieee754FromScientific t s =
  withFloatingType t $
    -- 'toBoundedRealFloat' only checks the exponent, so a number just
    -- above the largest 'Float', like @1e39@, can still come out as infinity.
    case either id id (Scientific.toBoundedRealFloat s) of
      f
        | isInfinite f -> Left $ unwords ["number", T.unpack (canonicalNumberText s), "is outside the range of", floatingTypeName t]
        | otherwise -> Right f

-- | Convert a 'Scientific' read from JSON to the type that a 'NumberType'
-- stands for, and check it against its bounds, and against what it must be
-- a multiple of.
--
-- An error says why, like @number 200 is bigger than the upper bound 127@.
-- The decoders say which type it is about first: see 'parsingFailed'.
numberTypeCheck :: NumberType n -> Scientific -> Either String n
numberTypeCheck t s = case t of
  NumberTypeIsScientific st bounds ->
    withScientificType st $
      scientificTypeFromScientific st s >>= checkNumberBounds bounds >>= scientificTypeCheckMultiple st
  NumberTypeIEEE754 ft _ bounds ->
    withFloatingType ft $
      ieee754FromScientific ft s >>= checkNumberBounds (unFinite <$> bounds)
  where
    checkNumberBounds :: (Show a, Ord a) => Bounds a -> a -> Either String a
    checkNumberBounds bounds n = first (\why -> unwords ["number", show n, why]) (boundsReason bounds n)

-- | The name of the type that a 'NumberType' stands for, like @Int8@, to fail
-- with when the codec has no 'Label'.
numberTypeName :: NumberType n -> Text
numberTypeName = \case
  NumberTypeIsScientific (ScientificTypeIntegral t _) _ -> T.pack (integralTypeName t)
  NumberTypeIsScientific (ScientificTypeScientific _) _ -> T.pack "Scientific"
  NumberTypeIEEE754 t _ _ -> T.pack (floatingTypeName t)

-- | An error about a value of the named type, as aeson writes one:
-- @parsing Int8 failed, number 200 is bigger than the upper bound 127@.
parsingFailed :: Text -> String -> String
parsingFailed name err = "parsing " <> T.unpack name <> " failed, " <> err

-- | Encode a number of the type that a 'NumberType' stands for.
--
-- A finite number is a JSON number.  JSON has no number for @NaN@ or the
-- infinities of a 'Double' or 'Float', so they are the strings @"NaN"@,
-- @"Infinity"@ and @"-Infinity"@, the names that JSON5 uses.  Every codec of
-- a 'Double' or 'Float' encodes them, but only one whose 'NonFiniteOptions'
-- allow them decodes and documents them.
--
-- aeson writes the text of the numbers in a 'JSON.Value' itself, so it may
-- differ from that of 'numberTypeToEncoding' for a 'Scientific', 'Double' or
-- 'Float'.
numberTypeToJSON :: NumberType n -> n -> JSON.Value
numberTypeToJSON t n = case t of
  NumberTypeIsScientific st _ -> JSON.Number (scientificTypeToScientific st n)
  NumberTypeIEEE754 ft _ _ ->
    withFloatingType ft $ either (JSON.String . nonFiniteText) JSON.Number (floatToScientific n)

-- | Like 'numberTypeToJSON', as an encoding.
--
-- An integer is written as aeson writes it.  A 'Scientific', 'Double' or
-- 'Float' is written in the canonical form of RFC 8785: see
-- 'canonicalNumberText'.
numberTypeToEncoding :: NumberType n -> n -> JSON.Encoding
numberTypeToEncoding t n = case t of
  NumberTypeIsScientific (ScientificTypeIntegral it _) _ -> withIntegralType it (JSON.toEncoding n)
  NumberTypeIsScientific (ScientificTypeScientific _) _ -> canonicalNumberEncoding n
  NumberTypeIEEE754 ft _ _ ->
    withFloatingType ft $
      either (JSON.toEncoding . nonFiniteText) canonicalNumberEncoding (floatToScientific n)

-- | How a serialiser writes the text of a number: see 'numberText'.
--
-- The styles only differ in where a decimal point is written.  Every style
-- writes the sign of an exponent, as the canonical form does.
data NumberTextStyle
  = -- | The canonical form of RFC 8785: @5@, @1.5@, @1e+21@
    NumberTextCanonical
  | -- | The canonical form, with a decimal point before an exponent: @5@,
    -- @1.5@, @1.0e+21@.  YAML 1.1 only reads a number with an exponent as a
    -- float when it has a decimal point.
    NumberTextYaml
  | -- | Always with a decimal point: @5.0@, @1.5@, @1.0e+21@.  Nix only reads a
    -- number with a decimal point as a float.
    NumberTextNixFloat
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The text of a number in a 'NumberTextStyle', with all of its digits.
--
-- A number is written out in full when its decimal point is within 21
-- places of its first digit, and otherwise with an exponent, as in the
-- canonical form of RFC 8785.  So this is safe for numbers with any
-- exponent: it never writes out a long run of zeros.
--
-- >>> map (numberText NumberTextCanonical) [0, 5, 1.5, 1e20, 1e21, 1e-6, 1e-7, -2.5e300]
-- ["0","5","1.5","100000000000000000000","1e+21","0.000001","1e-7","-2.5e+300"]
-- >>> map (numberText NumberTextYaml) [0, 5, 1.5, 1e21, 1e-7, -2.5e300]
-- ["0","5","1.5","1.0e+21","1.0e-7","-2.5e+300"]
-- >>> map (numberText NumberTextNixFloat) [0, 5, 1.5, 1e20, 1e21]
-- ["0.0","5.0","1.5","100000000000000000000.0","1.0e+21"]
-- >>> numberText NumberTextCanonical (scientific 1 1000000000)
-- "1e+1000000000"
numberText :: NumberTextStyle -> Scientific -> Text
numberText style s = LT.toStrict (TB.toLazyText builder)
  where
    normalised = Scientific.normalize s
    c = Scientific.coefficient normalised
    e = Scientific.base10Exponent normalised
    -- The number of digits, and the position of the decimal point after the
    -- first of them, as 'Scientific.toDecimalDigits' gives it.
    k = if c == 0 then 1 else integerLog10 (abs c) + 1
    n = e + k
    (pointInMantissa, pointInWhole) = case style of
      NumberTextCanonical -> (False, False)
      NumberTextYaml -> (True, False)
      NumberTextNixFloat -> (True, True)
    builder
      | n <= -6 || n > 21 =
          -- The mantissa is between 1 and 10, so a single digit is whole.
          formatScientificBuilder Fixed (if k == 1 && not pointInMantissa then Just 0 else Nothing) (scientific c (1 - k))
            <> TB.singleton 'e'
            <> TB.singleton (if n >= 1 then '+' else '-')
            <> TB.decimal (abs (n - 1))
      | e >= 0 && not pointInWhole = formatScientificBuilder Fixed (Just 0) s
      | otherwise = formatScientificBuilder Fixed Nothing s

-- | The text of a number in the canonical form of RFC 8785: the form of
-- JavaScript's @Number.prototype.toString@, with all of the number's digits.
--
-- > canonicalNumberText = numberText NumberTextCanonical
canonicalNumberText :: Scientific -> Text
canonicalNumberText = numberText NumberTextCanonical

-- | Like 'canonicalNumberText', as an encoding.
canonicalNumberEncoding :: Scientific -> JSON.Encoding
canonicalNumberEncoding = unsafeToEncoding . TE.encodeUtf8Builder . canonicalNumberText

-- | A value of a 'Double' or 'Float' that isn't a finite number.
data NonFinite = NotANumber | PositiveInfinity | NegativeInfinity
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Which value a number is, if it isn't finite.
nonFiniteOf :: (RealFloat f) => f -> Maybe NonFinite
nonFiniteOf x
  | isNaN x = Just NotANumber
  | isInfinite x = Just (if x > 0 then PositiveInfinity else NegativeInfinity)
  | otherwise = Nothing

-- | The number that a 'NonFinite' stands for.
fromNonFinite :: (RealFloat f) => NonFinite -> f
fromNonFinite = \case
  NotANumber -> 0 / 0
  PositiveInfinity -> 1 / 0
  NegativeInfinity -> -(1 / 0)

-- | The name of a 'NonFinite' in JSON: @"NaN"@, @"Infinity"@ or
-- @"-Infinity"@, the names that JSON5 uses.
nonFiniteText :: NonFinite -> Text
nonFiniteText =
  T.pack . \case
    NotANumber -> "NaN"
    PositiveInfinity -> "Infinity"
    NegativeInfinity -> "-Infinity"

-- | Which values that aren't finite a codec of a 'Double' or 'Float' decodes
-- and documents: see 'NumberTypeIEEE754'.
--
-- They are encoded either way.
data NonFiniteOptions = NonFiniteOptions
  { -- | Decode and document @"NaN"@
    nonFiniteAllowNaN :: !Bool,
    -- | Decode and document @"Infinity"@ and @"-Infinity"@, as far as the
    -- bounds allow: @"Infinity"@ with no upper bound, and @"-Infinity"@ with
    -- no lower bound
    nonFiniteAllowInfinities :: !Bool
  }
  deriving (Show, Eq, Generic)

-- | Neither @NaN@ nor the infinities are decoded or documented, as in
-- 'doubleCodec' and 'floatCodec'.
defaultNonFiniteOptions :: NonFiniteOptions
defaultNonFiniteOptions = NonFiniteOptions {nonFiniteAllowNaN = False, nonFiniteAllowInfinities = False}

-- | Whether the options allow a value that isn't finite, whatever the bounds.
nonFiniteAllowed :: NonFiniteOptions -> NonFinite -> Bool
nonFiniteAllowed NonFiniteOptions {..} = \case
  NotANumber -> nonFiniteAllowNaN
  PositiveInfinity -> nonFiniteAllowInfinities
  NegativeInfinity -> nonFiniteAllowInfinities

-- | The values that aren't finite that a 'Double' or 'Float' with these
-- options and bounds decodes and documents: those that its options allow,
-- and an infinity only on a side with no bound.
ieee754NonFinite :: NonFiniteOptions -> Bounds (Finite f) -> [NonFinite]
ieee754NonFinite o bounds = filter (\v -> nonFiniteAllowed o v && withinBounds v) [minBound .. maxBound]
  where
    withinBounds = \case
      NotANumber -> True
      PositiveInfinity -> isNothing (boundsUpper bounds)
      NegativeInfinity -> isNothing (boundsLower bounds)

-- | The number that a value that isn't finite stands for, of the floating
-- point type that a 'FloatingType' stands for.
ieee754FromNonFinite :: FloatingType f -> NonFinite -> f
ieee754FromNonFinite t = withFloatingType t fromNonFinite

-- | The value that isn't finite that a name stands for: see 'nonFiniteText'.
nonFiniteFromText :: Text -> Maybe NonFinite
nonFiniteFromText s = lookup s [(nonFiniteText v, v) | v <- [minBound .. maxBound]]

-- | The power of ten a number must be a multiple of, if any: only 'Scientific' numbers can have one.
scientificTypeMinimumExponent :: ScientificType n -> Maybe Int
scientificTypeMinimumExponent = \case
  ScientificTypeIntegral _ _ -> Nothing
  ScientificTypeScientific me -> me

-- | Whether a number is a multiple of @10 ^ e@.
--
-- This doesn't divide.  'normalize' moves the trailing zeros of the
-- coefficient into the exponent, and then the number is a multiple of
-- @10 ^ e@ exactly when its exponent is at least @e@.  Zero is a multiple of
-- everything, but normalises to an exponent of @0@, so it is checked on its
-- own.
--
-- This is safe for any exponent: 'normalize' only works on the coefficient,
-- so @1e-1000000000@ is as quick to check as @1@.
--
-- >>> isMultipleOfPowerOfTen (-2) 1.25
-- True
-- >>> isMultipleOfPowerOfTen (-2) 1.255
-- False
-- >>> isMultipleOfPowerOfTen 1 (scientific 1500 (-1))
-- True
-- >>> isMultipleOfPowerOfTen 1 0
-- True
isMultipleOfPowerOfTen :: Int -> Scientific -> Bool
isMultipleOfPowerOfTen e s =
  let n = Scientific.normalize s
   in Scientific.coefficient n == 0 || Scientific.base10Exponent n >= e

-- | Check that a number is a multiple of @10 ^ e@, if there is an @e@.
--
-- >>> checkMinimumExponent (Just (-12)) (scientific 1 (-13))
-- Left "number 1.0e-13 is not a multiple of 1.0e-12"
checkMinimumExponent :: Maybe Int -> Scientific -> Either String Scientific
checkMinimumExponent me s = case me of
  Just e
    | not (isMultipleOfPowerOfTen e s) ->
        Left $ unwords ["number", show s, "is not a multiple of", show (scientific 1 e)]
  _ -> Right s

-- | The power of ten that a number must be a multiple of, if it must be one.
minimumExponentMultipleOf :: Maybe Int -> Maybe Scientific
minimumExponentMultipleOf = fmap (scientific 1)

-- | What type of union the encoding uses
data Union
  = -- | Not disjoint, see 'possiblyJointEitherCodec'.
    PossiblyJointUnion
  | -- | Disjoint, see 'disjointEitherCodec'.
    DisjointUnion
  deriving (Show, Eq, Generic)

instance Validity Union

-- | A codec within the 'JSON.Value' context.
--
-- An 'ValueCodec' can be used to turn a Haskell value into a 'JSON.Value' or to parse a 'JSON.Value' into a haskell value.
--
-- This cannot be used in certain places where 'ObjectCodec' could be used, and vice versa.
type ValueCodec = Codec JSON.Value

-- | A codec within the 'JSON.Object' context.
--
-- An 'ObjectCodec' can be used to turn a Haskell value into a 'JSON.Object' or to parse a 'JSON.Object' into a haskell value.
--
-- This cannot be used in certain places where 'ValueCodec' could be used, and vice versa.
type ObjectCodec = Codec JSON.Object

-- | A completed autodocodec for parsing and rendering a 'JSON.Value'.
--
-- You can use a value of this type to get everything else for free:
--
-- * Encode values to JSON using 'toJSONViaCodec' or 'toJSONVia'
-- * Decode values from JSON using 'parseJSONViaCodec' or 'parseJSONVia'
-- * Produce a JSON Schema using 'jsonSchemaViaCodec' or 'jsonSchemaVia' from @autodocodec-schema@
-- * Encode to and decode from Yaml using @autodocodec-yaml@
-- * Produce a human-readible YAML schema using @renderColouredSchemaViaCodec@ from @autodocodec-yaml@
-- * Produce a Swagger2 schema using @autodocodec-swagger2@
-- * Produce a OpenAPI3 schema using @autodocodec-openapi3@
type JSONCodec a = ValueCodec a a

-- | A completed autodocodec for parsing and rendering a 'JSON.Object'.
type JSONObjectCodec a = ObjectCodec a a

-- | Show a codec to a human.
--
-- This function exists for codec debugging.
-- It omits any unshowable information from the output.
showCodecABit :: Codec context input output -> String
showCodecABit = ($ "") . (`evalState` S.empty) . go 0
  where
    go :: Int -> Codec context input output -> State (Set Text) ShowS
    go d = \case
      PrimitiveCodec ds mName t -> pure $ showParen (d > 10) $ showString "PrimitiveCodec " . showsDocs ds . showsPrec 11 mName . showString " " . showsPrec 11 t
      VoidCodec ds
        | nullDocs ds -> pure $ showString "VoidCodec"
        | otherwise -> pure $ showParen (d > 10) $ showString "VoidCodec " . showsDocsValue ds
      ArrayOfCodec ds mName ab c -> (\s -> showParen (d > 10) $ showString "ArrayOfCodec " . showsDocs ds . showsPrec 11 mName . showString " " . showsPrec 11 ab . showString " " . s) <$> go 11 c
      ObjectOfCodec ds mName oc -> (\s -> showParen (d > 10) $ showString "ObjectOfCodec " . showsDocs ds . showsPrec 11 mName . showString " " . s) <$> go 11 oc
      ValueCodec ds
        | nullDocs ds -> pure $ showString "ValueCodec"
        | otherwise -> pure $ showParen (d > 10) $ showString "ValueCodec " . showsDocs ds . showString "_"
      KeyValueCodec ds ml c t -> (\s -> showParen (d > 10) $ showString "KeyValueCodec " . showsDocs ds . showsPrec 11 ml . showString " " . s . showString " " . showsPrec 11 t) <$> go 11 c
      EqCodec ds value c -> (\s -> showParen (d > 10) $ showString "EqCodec " . showsDocs ds . showsPrec 11 value . showString " " . s) <$> go 11 c
      BimapCodec _ _ c -> (\s -> showParen (d > 10) $ showString "BimapCodec _ _ " . s) <$> go 11 c
      EitherCodec ud u c1 c2 -> (\s1 s2 -> showParen (d > 10) $ showString "EitherCodec " . showsDocs (unionDocs ud) . showsPrec 11 u . showString " " . s1 . showString " " . s2) <$> go 11 c1 <*> go 11 c2
      DiscriminatedUnionCodec propertyName _ mapping -> do
        cs <- traverse (\(n, (_, c)) -> (\s -> showParen True $ shows n . showString ", " . s) <$> go 11 c) $ HashMap.toList mapping
        let csList = showString "[" . foldr (.) id (intersperse (showString ", ") cs) . showString "]"
        pure $ showParen (d > 10) $ showString "DiscriminatedUnionCodec " . showsPrec 11 propertyName . showString " _ " . csList
      ReferenceCodec name c -> do
        alreadySeen <- gets (S.member (unSchemaName name))
        if alreadySeen
          then pure $ showParen (d > 10) $ showString "ReferenceCodec " . showsPrec 11 name
          else do
            modify (S.insert (unSchemaName name))
            s <- go 11 c
            pure $ showParen (d > 10) $ showString "ReferenceCodec " . showsPrec 11 name . showString " " . s
      KeyCodec k c mdoc kt -> (\s -> showParen (d > 10) $ showString "KeyCodec " . showsPrec 11 k . showString " " . showsKeyDocs mdoc . showString " " . s . showString " " . showsKeyType kt) <$> go 11 c
      PureCodec _ -> pure $ showString "PureCodec _"
      ApCodec oc1 oc2 -> (\s1 s2 -> showParen (d > 10) $ showString "ApCodec " . s1 . showString " " . s2) <$> go 11 oc1 <*> go 11 oc2
    -- The type of a key.  A default isn't shown: it is a value of the codec's type.
    showsKeyType :: KeyType input output fieldInput fieldOutput -> ShowS
    showsKeyType = \case
      KeyTypeRequired -> showString "KeyTypeRequired"
      KeyTypeOptional -> showString "KeyTypeOptional"
      KeyTypeOptionalWithDefault _ enc ->
        showParen True $
          showString "KeyTypeOptionalWithDefault _ "
            . showString
              ( case enc of
                  DefaultEncodingWritten -> "DefaultEncodingWritten"
                  DefaultEncodingOmitted -> "DefaultEncodingOmitted"
              )
    -- Docs, followed by a space, if there are any.
    -- Examples aren't shown: they are values of the codec's type.
    showsDocs :: Docs a -> ShowS
    showsDocs ds
      | nullDocs ds = id
      | otherwise = showsDocsValue ds . showString " "
    -- The docs of a key.
    showsKeyDocs :: Docs a -> ShowS
    showsKeyDocs ds
      | nullDocs ds = showString "mempty"
      | otherwise = showsDocsValue ds
    showsDocsValue :: Docs a -> ShowS
    showsDocsValue ds =
      showParen True $
        showString "Docs "
          . showsPrec 11 (docsDescriptions ds)
          . showString " "
          . showsPrec 11 (docsTitle ds)
          . showString (if null (docsExample ds) then " Nothing" else " (Just _)")

-- | Map the output part of a codec
--
-- You can use this function if you only need to map the parsing-side of a codec.
-- This function is probably only useful if the function you map does not change the codec type.
--
-- WARNING: This can be used to produce a codec that does not roundtrip.
--
-- >>> JSON.parseMaybe (parseJSONVia (rmapCodec (*2) codec)) (Number 5) :: Maybe Int
-- Just 10
rmapCodec ::
  (oldOutput -> newOutput) ->
  Codec context input oldOutput ->
  Codec context input newOutput
rmapCodec f = dimapCodec f id

instance Functor (Codec context input) where
  fmap = rmapCodec

-- | Map the input part of a codec
--
-- You can use this function if you only need to map the rendering-side of a codec.
-- This function is probably only useful if the function you map does not change the codec type.
--
-- WARNING: This can be used to produce a codec that does not roundtrip.
--
-- >>> toJSONVia (lmapCodec (*2) (codec :: JSONCodec Int)) 5
-- Number 10.0
lmapCodec ::
  (newInput -> oldInput) ->
  Codec context oldInput output ->
  Codec context newInput output
lmapCodec g = dimapCodec id g

-- | Infix version of 'lmapCodec'
--
-- Use this function to supply the rendering side of a codec.
--
-- > (.=) = flip lmapCodec
--
-- === Example usage
--
-- > data Example = Example
-- >   { exampleText :: !Text,
-- >     exampleBool :: !Bool
-- >   }
-- > instance HasCodec Example where
-- >   codec =
-- >     object "Example" $
-- >       Example
-- >         <$> requiredField "text" .= exampleText
-- >         <*> requiredField "bool" .= exampleBool
(.=) :: ObjectCodec oldInput output -> (newInput -> oldInput) -> ObjectCodec newInput output
(.=) = flip lmapCodec

-- | Map both directions of a codec
--
-- You can use this function to change the type of a codec as long as the two
-- functions are inverses.
--
-- === 'HasCodec' instance for newtypes
--
-- A good use-case is implementing 'HasCodec' for newtypes:
--
-- > newtype MyInt = MyInt { unMyInt :: Int }
-- > instance HasCodec MyInt where
-- >   codec = dimapCodec MyInt unMyInt codec
dimapCodec ::
  -- | Function to make __to__ the new type
  (oldOutput -> newOutput) ->
  -- | Function to make __from__ the new type
  (newInput -> oldInput) ->
  -- | Codec for the old type
  Codec context oldInput oldOutput ->
  Codec context newInput newOutput
dimapCodec f g = bimapCodec (Right . f) g

-- | Produce a value without parsing any part of an 'Object'.
--
-- This function exists to implement @Applicative (ObjectCodec input)@.
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PureCodec'.
--
-- > pureCodec = PureCodec
pureCodec :: output -> ObjectCodec input output
pureCodec = PureCodec

-- | Sequentially apply two codecs that parse part of an 'Object'.
--
-- This function exists to implement @Applicative (ObjectCodec input)@.
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'ApCodec'.
--
-- > apCodec = ApCodec
apCodec :: ObjectCodec input (output -> newOutput) -> ObjectCodec input output -> ObjectCodec input newOutput
apCodec = ApCodec

instance Applicative (ObjectCodec input) where
  pure = pureCodec
  (<*>) = apCodec

-- | Maybe codec
--
-- This can be used to also allow @null@ during decoding of a 'Maybe' value.
--
-- During decoding, also accept a @null@ value as 'Nothing'.
-- During encoding, encode as usual.
--
--
-- === Example usage
--
-- >>> toJSONVia (maybeCodec codec) (Just 'a')
-- String "a"
-- >>> toJSONVia (maybeCodec codec) (Nothing :: Maybe Char)
-- Null
maybeCodec :: ValueCodec input output -> ValueCodec (Maybe input) (Maybe output)
maybeCodec =
  -- We must use 'possiblyJointEitherCodec' here, otherwise a codec for (Maybe
  -- (Maybe Text)) will fail to parse.
  dimapCodec f g
    . possiblyJointEitherCodec nullCodec
  where
    f = \case
      Left () -> Nothing
      Right r -> Just r
    g = \case
      Nothing -> Left ()
      Just r -> Right r

-- | Either codec
--
-- During encoding, parse a value according to either codec.
-- During encoding, use the corresponding codec to encode either value.
--
-- === 'HasCodec' instance for sum types
--
-- To write a 'HasCodec' instance for sum types, you will need to decide whether encoding is disjoint or not.
-- The default, so also the implementation of this function, is 'possiblyJointEitherCodec', but you may want to use 'disjointEitherCodec' instead.
--
-- Ask yourself: Can the encoding of a 'Left' value be decoded as 'Right' value (or vice versa)?
--
-- @Yes ->@ use 'possiblyJointEitherCodec'.
--
-- @No  ->@ use 'disjointEitherCodec'.
--
--
-- === Example usage
--
-- >>> let c = eitherCodec codec codec :: JSONCodec (Either Int String)
-- >>> toJSONVia c (Left 5)
-- Number 5.0
-- >>> toJSONVia c (Right "hello")
-- String "hello"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "world") :: Maybe (Either Int String)
-- Just (Right "world")
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'possiblyJointEitherCodec'.
--
-- > eitherCodec = possiblyJointEitherCodec
eitherCodec ::
  Codec context input1 output1 ->
  Codec context input2 output2 ->
  Codec context (Either input1 input2) (Either output1 output2)
eitherCodec = possiblyJointEitherCodec

-- | Possibly joint either codec
--
-- During encoding, parse a value according to either codec.
-- During encoding, use the corresponding codec to encode either value.
--
-- This codec is for the case in which parsing must be disjoint.
--
-- === 'HasCodec' instance for sum types with an encoding that is definitely disjoint.
--
-- The 'eitherCodec' can be used to implement 'HasCodec' instances for sum types
-- for which the encoding is definitely disjoint.
--
-- >>> data War = WorldWar Word8 | OtherWar Text deriving (Show, Eq)
-- >>> :{
--   instance HasCodec War where
--    codec =
--      dimapCodec f g $
--        disjointEitherCodec
--          (codec :: JSONCodec Word8)
--          (codec :: JSONCodec Text)
--      where
--        f = \case
--          Left w -> WorldWar w
--          Right t -> OtherWar t
--        g = \case
--          WorldWar w -> Left w
--          OtherWar t -> Right t
-- :}
--
-- Note that this incoding is indeed disjoint because an encoded 'String' can
-- never be parsed as an 'Word8' and vice versa.
--
-- >>> toJSONViaCodec (WorldWar 2)
-- Number 2.0
-- >>> toJSONViaCodec (OtherWar "OnDrugs")
-- String "OnDrugs"
-- >>> JSON.parseMaybe parseJSONViaCodec (String "of the roses") :: Maybe War
-- Just (OtherWar "of the roses")
--
--
-- === WARNING
--
-- If it turns out that the encoding of a value is not disjoint, decoding may
-- fail and documentation may be wrong.
--
-- >>> let c = disjointEitherCodec (codec :: JSONCodec Int) (codec :: JSONCodec Int)
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 5) :: Maybe (Either Int Int)
-- Nothing
--
-- Encoding still works as expected, however:
--
-- >>> toJSONVia c (Left 5)
-- Number 5.0
-- >>> toJSONVia c (Right 6)
-- Number 6.0
--
--
-- === Example usage
--
-- >>> toJSONVia (disjointEitherCodec (codec :: JSONCodec Int) (codec :: JSONCodec String)) (Left 5)
-- Number 5.0
-- >>> toJSONVia (disjointEitherCodec (codec :: JSONCodec Int) (codec :: JSONCodec String)) (Right "hello")
-- String "hello"
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'EitherCodec DisjointUnion'.
--
-- > disjointEitherCodec = EitherCodec NoUnionDocs DisjointUnion
disjointEitherCodec ::
  Codec context input1 output1 ->
  Codec context input2 output2 ->
  Codec context (Either input1 input2) (Either output1 output2)
disjointEitherCodec = EitherCodec NoUnionDocs DisjointUnion

-- | Possibly joint either codec
--
-- During encoding, parse a value according to either codec.
-- During encoding, use the corresponding codec to encode either value.
--
-- This codec is for the case in which parsing may not be disjoint.
--
-- === 'HasCodec' instance for sum types with an encoding that is not disjoint.
--
-- The 'eitherCodec' can be used to implement 'HasCodec' instances for sum types.
-- If you just have two codecs that you want to try in order, while parsing, you can do this:
--
-- >>> :{
--   data Ainur
--     = Valar Text Text
--     | Maiar Text
--     deriving (Show, Eq)
-- :}
--
-- >>> :{
--   instance HasCodec Ainur where
--     codec =
--       dimapCodec f g $
--         possiblyJointEitherCodec
--           (object "Valar" $
--             (,)
--              <$> requiredField "domain" "Domain which the Valar rules over" .= fst
--              <*> requiredField "name" "Name of the Valar" .= snd)
--           (object "Maiar" $ requiredField "name" "Name of the Maiar")
--       where
--         f = \case
--           Left (domain, name) -> Valar domain name
--           Right name -> Maiar name
--         g = \case
--           Valar domain name -> Left (domain, name)
--           Maiar name -> Right name
-- :}
--
-- Note that this encoding is indeed not disjoint, because a @Valar@ object can
-- parse as a @Maiar@ value.
--
-- >>> toJSONViaCodec (Valar "Stars" "Varda")
-- Object (fromList [("domain",String "Stars"),("name",String "Varda")])
-- >>> toJSONViaCodec (Maiar "Sauron")
-- Object (fromList [("name",String "Sauron")])
-- >>> JSON.parseMaybe parseJSONViaCodec (Object (Compat.fromList [("name",String "Olorin")])) :: Maybe Ainur
-- Just (Maiar "Olorin")
--
--
-- === WARNING
--
-- The order of the codecs in a 'possiblyJointEitherCodec' matters.
--
-- In the above example, decoding works as expected because the @Valar@ case is parsed first.
-- If the @Maiar@ case were first in the 'possiblyJointEitherCodec', then
-- @Valar@ could never be parsed.
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'EitherCodec PossiblyJointUnion'.
--
-- > possiblyJointEitherCodec = EitherCodec NoUnionDocs PossiblyJointUnion
possiblyJointEitherCodec ::
  Codec context input1 output1 ->
  Codec context input2 output2 ->
  Codec context (Either input1 input2) (Either output1 output2)
possiblyJointEitherCodec = EitherCodec NoUnionDocs PossiblyJointUnion

-- | Discriminator value used in 'DiscriminatedUnionCodec'
type Discriminator = Text

-- | Wrap up a value of type 'b' with its codec to produce
-- and encoder for 'a's that ignores its input and instead encodes
-- the value 'b'.
-- This is useful for building 'discriminatedUnionCodec's.
mapToEncoder :: b -> Codec context b any -> Codec context a ()
mapToEncoder b = dimapCodec (const ()) (const b)

-- | Map a codec for decoding 'b's into a decoder for 'a's.
-- This is useful for building 'discriminatedUnionCodec's.
mapToDecoder :: (b -> a) -> Codec context any b -> Codec context Void a
mapToDecoder f = dimapCodec f absurd

-- | Encode/decode a discriminated union of objects
--
-- The type of object being encoded/decoded is discriminated by
-- a designated "discriminator" property on the object which takes a string value.
--
-- When encoding, the provided function is applied to the input to obtain a new encoder
-- for the input. The function 'mapToEncoder' is provided to assist with building these
-- encoders. See examples in 'Usage.hs'.
--
-- When decoding, the value of the discriminator property is looked up in the `HashMap`
-- to obtain a decoder for the output. The function `mapToDecoder' is provided
-- to assist with building these decoders. See examples in 'Usage.hs'.
--
-- The 'HashMap' is also used to generate schemas for the type.
-- In particular, for OpenAPI 3, it will generate a schema with a 'discriminator', as defined
-- by https://swagger.io/docs/specification/data-models/inheritance-and-polymorphism/
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'DiscriminatedUnionCodec'.
--
-- > discriminatedUnionCodec pn enc m = 'DiscriminatedUnionCodec' ('KeyName' pn) enc (first 'SchemaName' <$> m)
discriminatedUnionCodec ::
  -- | propertyName
  Text ->
  -- | how to encode the input
  --
  -- Use 'mapToEncoder' to produce the 'ObjectCodec's.
  (input -> (Discriminator, ObjectCodec input ())) ->
  -- | how to decode the output
  --
  -- The 'Text' field is the name to use for the object schema.
  --
  -- Use 'mapToDecoder' to produce the 'ObjectCodec's.
  --
  -- This must not be empty.  With an empty 'HashMap', the codec rejects
  -- every value when decoding, and is documented as decoding nothing: see
  -- 'Autodocodec.Document.DocError'.
  HashMap Discriminator (Text, ObjectCodec Void output) ->
  ObjectCodec input output
discriminatedUnionCodec pn enc m = DiscriminatedUnionCodec (KeyName pn) enc (first SchemaName <$> m)

-- | Map a codec's input and output types.
--
-- This function allows you to have the parsing fail in a new way.
--
-- If you use this function, then you will most likely want to add documentation about how not every value that the schema specifies will be accepted.
--
-- This function is like 'BimapCodec' except it also combines one level of a nested 'BimapCodec's.
--
--
-- === Example usage
--
-- logLevelCodec :: JSONCodec LogLevel
-- logLevelCodec = bimapCodec parseLogLevel renderLogLevel codec <?> "Valid values include DEBUG, INFO, WARNING, ERROR."
bimapCodec ::
  (oldOutput -> Either String newOutput) ->
  (newInput -> oldInput) ->
  Codec context oldInput oldOutput ->
  Codec context newInput newOutput
bimapCodec f g =
  -- We distinguish between a 'BimapCodec' and a non-'BimapCodec' just so that
  -- we don't introduce additional layers that we can already combine anyway.
  \case
    BimapCodec f' g' c -> BimapCodec (f' >=> f) (g' . g) c
    c -> BimapCodec f g c

-- | Vector codec
--
-- Build a codec for vectors of values from a codec for a single value.
--
--
-- === Example usage
--
-- >>> toJSONVia (vectorCodec codec) (Vector.fromList ['a','b'])
-- Array [String "a",String "b"]
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'ArrayOfCodec' without a name.
--
-- > vectorCodec = ArrayOfCodec mempty Nothing emptyBounds
vectorCodec :: ValueCodec input output -> ValueCodec (Vector input) (Vector output)
vectorCodec = ArrayOfCodec mempty Nothing emptyBounds

-- | Vector codec with bounds on the number of items
--
--
-- === Example usage
--
-- >>> let c = vectorWithBoundsCodec (Bounds (Just 1) (Just 2)) (codec :: JSONCodec Int)
-- >>> JSON.parseMaybe (parseJSONVia c) (Array (Vector.fromList [Number 1, Number 2]))
-- Just [1,2]
-- >>> JSON.parseMaybe (parseJSONVia c) (Array Vector.empty)
-- Nothing
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'ArrayOfCodec' without a name.
--
-- > vectorWithBoundsCodec bounds = ArrayOfCodec mempty Nothing bounds
vectorWithBoundsCodec :: ArrayBounds -> ValueCodec input output -> ValueCodec (Vector input) (Vector output)
vectorWithBoundsCodec = ArrayOfCodec mempty Nothing

-- | List codec with bounds on the number of items
--
-- This is the list version of 'vectorWithBoundsCodec'.
listWithBoundsCodec :: ArrayBounds -> ValueCodec input output -> ValueCodec [input] [output]
listWithBoundsCodec ab = dimapCodec V.toList V.fromList . vectorWithBoundsCodec ab

-- | List codec
--
-- Build a codec for lists of values from a codec for a single value.
--
--
-- === Example usage
--
-- >>> toJSONVia (listCodec codec) ['a','b']
-- Array [String "a",String "b"]
--
--
-- ==== API Note
--
-- This is the list version of 'vectorCodec'.
listCodec :: ValueCodec input output -> ValueCodec [input] [output]
listCodec = dimapCodec V.toList V.fromList . vectorCodec

-- Some restricted constructors
optionalKeyCodec :: Text -> ValueCodec input output -> Maybe Text -> ObjectCodec (Maybe input) (Maybe output)
optionalKeyCodec k c md = KeyCodec (KeyName k) c (maybe mempty descriptionDocs md) KeyTypeOptional

optionalKeyWithDefaultCodec ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec value value ->
  -- | Default value
  value ->
  -- | Documentation
  Maybe Text ->
  ObjectCodec value value
optionalKeyWithDefaultCodec k c d md = KeyCodec (KeyName k) c (maybe mempty descriptionDocs md) (KeyTypeOptionalWithDefault d DefaultEncodingWritten)

-- | Build a codec for nonempty lists of values from a codec for a single value.
--
--
-- === Example usage
--
-- >>> toJSONVia (nonEmptyCodec codec) ('a' :| ['b'])
-- Array [String "a",String "b"]
--
--
-- ==== API Note
--
-- This is the non-empty list version of 'vectorCodec'.
nonEmptyCodec :: ValueCodec input output -> ValueCodec (NonEmpty input) (NonEmpty output)
nonEmptyCodec = bimapCodec parseNonEmptyList NE.toList . listWithBoundsCodec (Bounds (Just 1) Nothing)
  where
    parseNonEmptyList l = case NE.nonEmpty l of
      Nothing -> Left "Expected a nonempty list, but got an empty list."
      Just ne -> Right ne

-- | Single or list codec
--
-- This codec behaves like 'listCodec', except the values may also be
-- simplified as a single value.
--
-- During parsing, a single element may be parsed as the list of just that element.
-- During rendering, a list with only one element will be rendered as just that element.
--
--
-- === Example usage
--
-- >>> let c = singleOrListCodec codec :: JSONCodec [Int]
-- >>> toJSONVia c [5]
-- Number 5.0
-- >>> toJSONVia c [5,6]
-- Array [Number 5.0,Number 6.0]
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 5) :: Maybe [Int]
-- Just [5]
-- >>> JSON.parseMaybe (parseJSONVia c) (Array [Number 5, Number 6]) :: Maybe [Int]
-- Just [5,6]
--
--
-- === WARNING
--
-- If you use nested lists, for example when the given value codec is also a
-- 'listCodec', you may get in trouble with ambiguities during parsing.
singleOrListCodec :: ValueCodec input output -> ValueCodec [input] [output]
singleOrListCodec c = dimapCodec f g $ eitherCodec c $ listCodec c
  where
    f = \case
      Left v -> [v]
      Right vs -> vs
    g = \case
      [v] -> Left v
      vs -> Right vs

-- | Single or nonempty list codec
--
-- This codec behaves like 'nonEmptyCodec', except the values may also be
-- simplified as a single value.
--
-- During parsing, a single element may be parsed as the list of just that element.
-- During rendering, a list with only one element will be rendered as just that element.
--
--
-- === Example usage
--
-- >>> let c = singleOrNonEmptyCodec codec :: JSONCodec (NonEmpty Int)
-- >>> toJSONVia c (5 :| [])
-- Number 5.0
-- >>> toJSONVia c (5 :| [6])
-- Array [Number 5.0,Number 6.0]
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 5) :: Maybe (NonEmpty Int)
-- Just (5 :| [])
-- >>> JSON.parseMaybe (parseJSONVia c) (Array [Number 5, Number 6]) :: Maybe (NonEmpty Int)
-- Just (5 :| [6])
--
--
-- === WARNING
--
-- If you use nested lists, for example when the given value codec is also a
-- 'nonEmptyCodec', you may get in trouble with ambiguities during parsing.
--
-- ==== API Note
--
-- This is a nonempty version of 'singleOrListCodec'.
singleOrNonEmptyCodec :: ValueCodec input output -> ValueCodec (NonEmpty input) (NonEmpty output)
singleOrNonEmptyCodec c = dimapCodec f g $ eitherCodec c $ nonEmptyCodec c
  where
    f = \case
      Left v -> v :| []
      Right vs -> vs
    g = \case
      v :| [] -> Left v
      vs -> Right vs

-- | A required field
--
-- During decoding, the field must be in the object.
--
-- During encoding, the field will always be in the object.
requiredFieldWith ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec input output ->
  -- | Documentation
  Text ->
  ObjectCodec input output
requiredFieldWith key c doc = KeyCodec (KeyName key) c (descriptionDocs doc) KeyTypeRequired

-- | Like 'requiredFieldWith', but without documentation.
requiredFieldWith' ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec input output ->
  ObjectCodec input output
requiredFieldWith' key c = KeyCodec (KeyName key) c mempty KeyTypeRequired

-- | An optional field
--
-- During decoding, the field may be in the object. 'Nothing' will be parsed otherwise.
--
-- During encoding, the field will be omitted from the object if it is 'Nothing'.
optionalFieldWith ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec input output ->
  -- | Documentation
  Text ->
  ObjectCodec (Maybe input) (Maybe output)
optionalFieldWith key c doc = KeyCodec (KeyName key) c (descriptionDocs doc) KeyTypeOptional

-- | Like 'optionalFieldWith', but without documentation.
optionalFieldWith' ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec input output ->
  ObjectCodec (Maybe input) (Maybe output)
optionalFieldWith' key c = KeyCodec (KeyName key) c mempty KeyTypeOptional

-- | An optional field with default value
--
-- During decoding, the field may be in the object. The default value will be parsed otherwise.
--
-- During encoding, the field will always be in the object. The default value is ignored.
--
-- The shown version of the default value will appear in the documentation.
optionalFieldWithDefaultWith ::
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  -- | Documentation
  Text ->
  ObjectCodec output output
optionalFieldWithDefaultWith key c defaultValue doc = KeyCodec (KeyName key) c (descriptionDocs doc) (KeyTypeOptionalWithDefault defaultValue DefaultEncodingWritten)

-- | Like 'optionalFieldWithDefaultWith', but without documentation.
optionalFieldWithDefaultWith' ::
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  ObjectCodec output output
optionalFieldWithDefaultWith' key c defaultValue = KeyCodec (KeyName key) c mempty (KeyTypeOptionalWithDefault defaultValue DefaultEncodingWritten)

-- | Like 'optionalFieldWithDefaultWith', but also interpret @null@ as the
-- default value.
optionalFieldOrNullWithDefaultWith ::
  (Eq output) =>
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  -- | Documentation
  Text ->
  ObjectCodec output output
optionalFieldOrNullWithDefaultWith key c defaultValue doc = dimapCodec f g $ optionalFieldWithDefaultWith key (maybeCodec c) (Just defaultValue) doc
  where
    f = \case
      Just v -> v
      Nothing -> defaultValue
    g v = if v == defaultValue then Nothing else Just v

-- | Like 'optionalFieldOrNullWithDefaultWith', but without documentation.
optionalFieldOrNullWithDefaultWith' ::
  (Eq output) =>
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  ObjectCodec output output
optionalFieldOrNullWithDefaultWith' key c defaultValue = dimapCodec f g $ optionalFieldWithDefaultWith' key (maybeCodec c) (Just defaultValue)
  where
    f = \case
      Just v -> v
      Nothing -> defaultValue
    g v = if v == defaultValue then Nothing else Just v

-- | An optional field with default value that can be omitted when encoding
--
-- During decoding, the field may be in the object. The default value will be parsed otherwise.
--
-- During encoding, the field will be omitted from the object if it is equal to the default value.
--
-- The shown version of the default value will appear in the documentation.
optionalFieldWithOmittedDefaultWith ::
  (Eq output) =>
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  -- | Documentation
  Text ->
  ObjectCodec output output
optionalFieldWithOmittedDefaultWith key c defaultValue doc = KeyCodec (KeyName key) c (descriptionDocs doc) (KeyTypeOptionalWithDefault defaultValue DefaultEncodingOmitted)

-- | Like 'optionalFieldWithOmittedDefaultWith', but without documentation.
optionalFieldWithOmittedDefaultWith' ::
  (Eq output) =>
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  ObjectCodec output output
optionalFieldWithOmittedDefaultWith' key c defaultValue = KeyCodec (KeyName key) c mempty (KeyTypeOptionalWithDefault defaultValue DefaultEncodingOmitted)

-- | Like 'optionalFieldWithOmittedDefaultWith', but the value may also be
-- @null@ and that will be interpreted as the default value.
optionalFieldOrNullWithOmittedDefaultWith ::
  (Eq output) =>
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  -- | Documentation
  Text ->
  ObjectCodec output output
optionalFieldOrNullWithOmittedDefaultWith key c defaultValue doc = dimapCodec f g $ optionalFieldWithOmittedDefaultWith key (maybeCodec c) (Just defaultValue) doc
  where
    f = \case
      Just v -> v
      Nothing -> defaultValue
    -- Not 'if v == defaultValue then Nothing else Just v': the underlying
    -- codec omits the key when what it is given equals its own default, which
    -- is 'Just defaultValue', so answering 'Nothing' for the default value is
    -- what would write @null@ instead of omitting the key.
    g = Just

-- | Like 'optionalFieldWithOmittedDefaultWith'', but the value may also be
-- @null@ and that will be interpreted as the default value.
optionalFieldOrNullWithOmittedDefaultWith' ::
  (Eq output) =>
  -- | Key
  Text ->
  -- | Codec for the value
  JSONCodec output ->
  -- | Default value
  output ->
  ObjectCodec output output
optionalFieldOrNullWithOmittedDefaultWith' key c defaultValue = dimapCodec f g $ optionalFieldWithOmittedDefaultWith' key (maybeCodec c) (Just defaultValue)
  where
    -- See the note on 'optionalFieldOrNullWithOmittedDefaultWith'.
    f = \case
      Just v -> v
      Nothing -> defaultValue
    g = Just

-- | An optional, or null, field
--
-- During decoding, the field may be in the object. 'Nothing' will be parsed if it is not.
-- If the field is @null@, then it will be parsed as 'Nothing' as well.
--
-- During encoding, the field will be omitted from the object if it is 'Nothing'.
optionalFieldOrNullWith ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec input output ->
  -- | Documentation
  Text ->
  ObjectCodec (Maybe input) (Maybe output)
optionalFieldOrNullWith key c doc = orNullHelper $ KeyCodec (KeyName key) (maybeCodec c) (descriptionDocs doc) KeyTypeOptional

-- | Like 'optionalFieldOrNullWith', but without documentation
optionalFieldOrNullWith' ::
  -- | Key
  Text ->
  -- | Codec for the value
  ValueCodec input output ->
  ObjectCodec (Maybe input) (Maybe output)
optionalFieldOrNullWith' key c = orNullHelper $ KeyCodec (KeyName key) (maybeCodec c) mempty KeyTypeOptional

-- | Add docs to a codec.
--
-- The docs go onto the codec, outside its own docs: see 'Docs' for how they
-- combine.  A mapping has no docs of its own, so docs on it go onto the codec
-- it maps, with the example mapped with the encoding function.  A reference
-- has no docs either: docs on it go onto what it names, so that every use of
-- a named schema has the same docs.
annotateCodec :: Docs input -> ValueCodec input output -> ValueCodec input output
annotateCodec ds = \case
  PrimitiveCodec ds' l t -> PrimitiveCodec (ds <> ds') l t
  VoidCodec ds' -> VoidCodec (ds <> ds')
  ArrayOfCodec ds' l ab c -> ArrayOfCodec (ds <> ds') l ab c
  ObjectOfCodec ds' l oc -> ObjectOfCodec (ds <> ds') l oc
  KeyValueCodec ds' l c t -> KeyValueCodec (ds <> ds') l c t
  ValueCodec ds' -> ValueCodec (ds <> ds')
  EqCodec ds' value c -> EqCodec (ds <> ds') value c
  EitherCodec ud u c1 c2 -> EitherCodec (UnionDocs (ds <> unionDocs ud)) u c1 c2
  BimapCodec f g c -> BimapCodec f g (annotateCodec (g <$> ds) c)
  -- The body is lazy, so that a recursive codec can still be defined.
  ReferenceCodec name c -> ReferenceCodec name (annotateCodec ds c)

-- | Add a comment to a codec
--
-- > commentCodec comment = annotateCodec (descriptionDocs comment)
commentCodec ::
  -- | Comment
  Text ->
  ValueCodec input output ->
  ValueCodec input output
commentCodec comment = annotateCodec (descriptionDocs comment)

-- | Add a comment to a codec
--
-- This is an infix version of 'commentCodec'
-- > (<?>) = flip commentCodec
(<?>) ::
  ValueCodec input output ->
  -- | Comment
  Text ->
  ValueCodec input output
(<?>) = flip commentCodec

-- | A version of '<?>' that lets you supply a list of lines of text instead of a single text.
--
-- This helps when you use an automated formatter that deals with lists more nicely than with multi-line strings.
(<??>) ::
  ValueCodec input output ->
  -- | Lines of comments
  [Text] ->
  ValueCodec input output
(<??>) c ls = commentCodec (T.unlines ls) c

-- | Add a title to the schema of a codec
--
-- An outer title replaces an inner one.
--
-- > withTitle t = annotateCodec mempty {docsTitle = Just t}
withTitle :: Text -> ValueCodec input output -> ValueCodec input output
withTitle t = annotateCodec mempty {docsTitle = Just t}

-- | Add an example value to the schema of a codec
--
-- The codec encodes the example when its documentation is made.
-- An outer example replaces an inner one.
--
-- > withExample e = annotateCodec mempty {docsExample = Just e}
withExample :: input -> ValueCodec input output -> ValueCodec input output
withExample e = annotateCodec mempty {docsExample = Just e}

-- | Add docs to the key that an object codec is for.
--
-- This is for the codec of one field, like 'requiredField', before '.=':
--
-- > withKeyTitle "Start date" (requiredField "start" "the first night") .= bookingStart
--
-- A mapping passes the docs on, with the example mapped with the encoding
-- function.  Other object codecs, which are for more than one key, are left
-- as they are.
annotateKey :: Docs input -> ObjectCodec input output -> ObjectCodec input output
annotateKey ds = \case
  KeyCodec k c ds' kt -> KeyCodec k c (keyDocs kt (coerce ds) <> ds') kt
  BimapCodec f g c -> BimapCodec f g (annotateKey (g <$> ds) c)
  c -> c
  where
    -- Docs of the field, as docs of the value.
    keyDocs :: KeyType i o fieldInput fieldOutput -> Docs fieldInput -> Docs i
    keyDocs = \case
      KeyTypeRequired -> id
      -- The example is a 'Maybe' of the value, and only a value is an example of it.
      KeyTypeOptional -> flattenExample
      KeyTypeOptionalWithDefault _ _ -> id
    flattenExample :: Docs (Maybe x) -> Docs x
    flattenExample (Docs ds' t e) = Docs ds' t (join e)

-- | Add a title to the key that an object codec is for: see 'annotateKey'.
withKeyTitle :: Text -> ObjectCodec input output -> ObjectCodec input output
withKeyTitle t = annotateKey mempty {docsTitle = Just t}

-- | Add an example to the key that an object codec is for: see 'annotateKey'.
withKeyExample :: input -> ObjectCodec input output -> ObjectCodec input output
withKeyExample e = annotateKey mempty {docsExample = Just e}

-- | Encode a 'HashMap', and decode any 'HashMap'.
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'KeyValueCodec'.
--
-- > hashMapCodec c = KeyValueCodec mempty Nothing c KeyValueTypeHashMap
hashMapCodec ::
  (Eq k, Hashable k, FromJSONKey k, ToJSONKey k) =>
  JSONCodec v ->
  JSONCodec (HashMap k v)
hashMapCodec c = KeyValueCodec mempty Nothing c KeyValueTypeHashMap

-- | Encode a 'Map', and decode any 'Map'.
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'KeyValueCodec'.
--
-- > mapCodec c = KeyValueCodec mempty Nothing c KeyValueTypeMap
mapCodec ::
  (Ord k, FromJSONKey k, ToJSONKey k) =>
  JSONCodec v ->
  JSONCodec (Map k v)
mapCodec c = KeyValueCodec mempty Nothing c KeyValueTypeMap

#if MIN_VERSION_aeson(2,0,0)
-- | Encode a 'KeyMap', and decode any 'KeyMap'.
--
-- This chooses 'hashMapCodec' or 'mapCodec' based on @ordered-keymap@ flag in aeson.
keyMapCodec ::
  JSONCodec v ->
  JSONCodec (KeyMap v)
keyMapCodec = case KM.coercionToMap of
  -- Can coerce to Map, use
  Just _ -> dimapCodec KM.fromMap KM.toMap . mapCodec
  -- Cannot coerce to Map, use HashMap instead.
  Nothing -> dimapCodec KM.fromHashMap KM.toHashMap . hashMapCodec
#endif
-- | Codec for a 'JSON.Value'
--
-- This is essentially your escape-hatch for when you would normally need a monad instance for 'Codec'.
-- You can build monad parsing by using 'valueCodec' together with 'bimapCodec' and supplying your own parsing function.
--
-- Note that this _does_ mean that the documentation will just say that you are parsing and rendering a value, so you may want to document the extra parsing further using '<?>'.
--
-- ==== API Note
--
-- This is a forward-compatible version of 'ValueCodec'.
--
-- > valueCodec = ValueCodec mempty
valueCodec :: JSONCodec JSON.Value
valueCodec = ValueCodec mempty

-- | Codec for @null@
--
--
-- === Example usage
--
-- >>> toJSONVia nullCodec ()
-- Null
-- >>> JSON.parseMaybe (parseJSONVia nullCodec) Null
-- Just ()
-- >>> JSON.parseMaybe (parseJSONVia nullCodec) (Number 5)
-- Nothing
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for @null@.
--
-- > nullCodec = PrimitiveCodec mempty Nothing PrimitiveTypeNull
nullCodec :: JSONCodec ()
nullCodec = PrimitiveCodec mempty Nothing PrimitiveTypeNull

-- | Codec for 'Void', which has no values
--
-- There is nothing to encode, and every value fails to decode.  It is
-- documented as matching no value.
--
-- === Example usage
--
-- >>> JSON.parseEither (parseJSONVia voidCodec) Null
-- Left "Error in $: Cannot decode a Void."
--
-- ==== API Note
--
-- This is a forward-compatible version of 'VoidCodec'.
--
-- > voidCodec = VoidCodec mempty
voidCodec :: JSONCodec Void
voidCodec = VoidCodec mempty

-- | Codec for boolean values
--
--
-- === Example usage
--
-- >>> toJSONVia boolCodec True
-- Bool True
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @boolean@, without a name.
--
-- > boolCodec = PrimitiveCodec mempty Nothing PrimitiveTypeBool
boolCodec :: JSONCodec Bool
boolCodec = PrimitiveCodec mempty Nothing PrimitiveTypeBool

-- | Codec for text values
--
--
-- === Example usage
--
-- >>> toJSONVia textCodec "hello"
-- String "hello"
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @string@, without a name.
--
-- > textCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeString PlainStringTypeText emptyBounds)
textCodec :: JSONCodec Text
textCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeString PlainStringTypeText emptyBounds)

-- | Codec for 'Text' values with bounds
--
-- During parsing, only 'Text' values within the given boundaries are accepted.
--
-- During rendering, the value is not checked and is simply output as is.
--
-- === Example usage
--
-- >>> JSON.parseMaybe (parseJSONVia (textWithBoundsCodec (Bounds (Just 1) (Just 10)))) (String "hello")
-- Just "hello"
--
-- >>> JSON.parseMaybe (parseJSONVia (textWithBoundsCodec (Bounds (Just 1) (Just 4)))) (String "hello")
-- Nothing
textWithBoundsCodec :: StringBounds -> JSONCodec Text
textWithBoundsCodec bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeString PlainStringTypeText bounds)

-- | Codec for 'String' values
--
--
-- === Example usage
--
-- >>> toJSONVia stringCodec "hello"
-- String "hello"
--
--
-- === WARNING
--
-- aeson encodes a 'String' with 'T.pack', so it __does not roundtrip__.
--
-- >>> toJSONVia stringCodec "\55296"
-- String "\65533"
--
--
-- ==== API Note
--
-- This is a 'String' version of 'textCodec'.
stringCodec :: JSONCodec String
stringCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeString PlainStringTypeString emptyBounds)

-- | Codec for 'String' values with bounds
--
-- During parsing, only 'String' values within the given boundaries are accepted.
--
-- During rendering, the value is not checked and is simply output as is.
--
-- === Example usage
--
-- >>> JSON.parseMaybe (parseJSONVia (stringWithBoundsCodec (Bounds (Just 1) (Just 10)))) (String "hello")
-- Just "hello"
--
-- >>> JSON.parseMaybe (parseJSONVia (stringWithBoundsCodec (Bounds (Just 1) (Just 4)))) (String "hello")
-- Nothing
--
--
-- === WARNING
--
-- aeson encodes a 'String' with 'T.pack', so it __does not roundtrip__.
--
-- >>> toJSONVia (stringWithBoundsCodec (Bounds (Just 1) (Just 10))) "\55296"
-- String "\65533"
--
--
-- ==== API Note
--
-- This is a 'String' version of 'textWithBoundsCodec'.
stringWithBoundsCodec :: StringBounds -> JSONCodec String
stringWithBoundsCodec bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeString PlainStringTypeString bounds)

-- | Codec for 'Scientific' values
--
--
-- === Example usage
--
-- >>> toJSONVia scientificCodec 5
-- Number 5.0
-- >>> JSON.parseMaybe (parseJSONVia scientificCodec) (Number 3)
-- Just 3.0
--
--
-- === WARNING
--
-- 'Scientific' is a type that is only for JSON parsing and rendering.
-- Do not use it for any calculations.
-- Instead, convert to another number type before doing any calculations.
--
-- @
-- λ> (1 / 3) :: Scientific
-- *** Exception: fromRational has been applied to a repeating decimal which can't be represented as a Scientific! It's better to avoid performing fractional operations on Scientifics and convert them to other fractional types like Double as early as possible.
-- @
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @number@, without a name.
--
-- > scientificCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific Nothing) emptyBounds))
scientificCodec :: JSONCodec Scientific
scientificCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific Nothing) emptyBounds))

-- | Codec for 'Integer' values
--
-- aeson's instance for 'Integer' refuses a number with an exponent above
-- @1024@, so this can safely parse very large numbers.
--
--
-- === Example usage
--
-- >>> toJSONVia integerCodec 5
-- Number 5.0
-- >>> toJSONVia integerCodec (-1000000000000)
-- Number (-1.0e12)
-- >>> JSON.parseMaybe (parseJSONVia integerCodec) (Number (-4.0))
-- Just (-4)
-- >>> JSON.parseMaybe (parseJSONVia integerCodec) (Number (scientific 1 100000000))
-- Nothing
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @number@, without a name.
--
-- > integerCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral IntegralTypeInteger Nothing) emptyBounds))
--
-- For a codec without this protection, see 'unsafeUnboundedIntegerCodec'.
integerCodec :: JSONCodec Integer
integerCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral IntegralTypeInteger Nothing) emptyBounds))

-- | A codec for 'Natural' values.
--
-- aeson's instance for 'Natural' refuses a number with an exponent above
-- @1024@, so this can safely parse very large numbers.
--
-- For a codec without this protection, see 'unsafeUnboundedNaturalCodec'.
--
-- === Example usage
--
-- >>> toJSONVia naturalCodec 5
-- Number 5.0
-- >>> toJSONVia naturalCodec (1000000000000)
-- Number 1.0e12
-- >>> JSON.parseMaybe (parseJSONVia naturalCodec) (Number 4.0)
-- Just 4
-- >>> JSON.parseMaybe (parseJSONVia naturalCodec) (Number (scientific 1 100000000))
-- Nothing
naturalCodec :: JSONCodec Natural
naturalCodec = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral IntegralTypeNatural Nothing) emptyBounds))

-- | Codec for 'Scientific' values with bounds
--
--
-- === Example usage
--
-- >>> let c = scientificWithBoundsCodec (Bounds (Just 2) (Just 4))
-- >>> toJSONVia c 3
-- Number 3.0
-- >>> toJSONVia c 5
-- Number 5.0
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 3)
-- Just 3.0
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 5)
-- Nothing
--
--
-- === WARNING
--
-- 'Scientific' is a type that is only for JSON parsing and rendering.
-- Do not use it for any calculations.
-- Instead, convert to another number type before doing any calculations.
--
-- @
-- λ> (1 / 3) :: Scientific
-- *** Exception: fromRational has been applied to a repeating decimal which can't be represented as a Scientific! It's better to avoid performing fractional operations on Scientifics and convert them to other fractional types like Double as early as possible.
-- @
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @number@, without a name.
--
-- > scientificWithBoundsCodec bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific Nothing) bounds))
scientificWithBoundsCodec :: Bounds Scientific -> JSONCodec Scientific
scientificWithBoundsCodec bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeScientific Nothing) bounds))

-- | Codec for 'Integer' values with bounds
--
--
-- === Example usage
--
-- >>> let c = integerWithBoundsCodec (Bounds (Just 2) (Just 4))
-- >>> toJSONVia c 3
-- Number 3.0
-- >>> toJSONVia c 5
-- Number 5.0
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 3)
-- Just 3
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 5)
-- Nothing
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @number@, without a name.
--
-- > integerWithBoundsCodec bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral IntegralTypeInteger Nothing) bounds))
integerWithBoundsCodec :: Bounds Integer -> JSONCodec Integer
integerWithBoundsCodec bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral IntegralTypeInteger Nothing) bounds))

-- | Codec for integers of the type that an 'IntegralType' stands for, with
-- bounds that narrow its range, and a number that it must be a multiple of
--
-- === Example usage
--
-- >>> let c = integralCodecWith IntegralTypeInt8 (Bounds (Just 0) Nothing) (Just 3)
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 126)
-- Just 126
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 129)
-- Nothing
-- >>> JSON.parseMaybe (parseJSONVia c) (Number (-3))
-- Nothing
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 7)
-- Nothing
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @number@, without a name.
--
-- > integralCodecWith t bounds multipleOf = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral t multipleOf) bounds))
integralCodecWith :: IntegralType i -> Bounds i -> Maybe i -> JSONCodec i
integralCodecWith t bounds multipleOf = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIsScientific (ScientificTypeIntegral t multipleOf) bounds))

-- | Codec for a 'Double' or 'Float' within bounds, which also decodes and
-- documents the values that aren't finite that the options allow.
--
-- Every value is encoded, whatever the options: @NaN@ and the infinities as
-- the strings @"NaN"@, @"Infinity"@ and @"-Infinity"@, see
-- 'numberTypeToJSON'.  The options only change what is decoded and
-- documented: @"Infinity"@ only with no upper bound, and @"-Infinity"@ only
-- with no lower bound, see 'ieee754NonFinite'.
--
-- The bounds are finite: 'toFiniteLowerBound' and 'toFiniteUpperBound' make
-- them, with no bound for an infinity on the side of the bound, and a
-- 'BoundError' for @NaN@ or the other infinity.  'toFiniteLowerBoundTH' and
-- 'toFiniteUpperBoundTH' check a bound when the code compiles.
--
-- === Example usage
--
-- >>> let c = realCodec FloatingTypeDouble defaultNonFiniteOptions {nonFiniteAllowInfinities = True} emptyBounds
-- >>> JSON.parseMaybe (parseJSONVia c) (String "-Infinity")
-- Just (-Infinity)
-- >>> JSON.parseMaybe (parseJSONVia c) (String "NaN")
-- Nothing
-- >>> toJSONVia c (0 / 0)
-- String "NaN"
--
-- ==== API Note
--
-- This is a forward-compatible version of 'PrimitiveCodec' for a @number@, without a name.
--
-- > realCodec t options bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIEEE754 t options bounds))
realCodec :: FloatingType f -> NonFiniteOptions -> Bounds (Finite f) -> JSONCodec f
realCodec t options bounds = PrimitiveCodec mempty Nothing (PrimitiveTypeNumber (NumberTypeIEEE754 t options bounds))

-- | Codec for 'Double' values
--
-- Only finite numbers are decoded and documented: @null@, strings, and
-- numbers outside the range of 'Double', fail to decode.  A number too small
-- for 'Double' decodes as @0@, and @-0.0@ as @0.0@, as in aeson.
-- JSON has no number for @NaN@ or the infinities, so they are encoded as the
-- strings @"NaN"@, @"Infinity"@ and @"-Infinity"@, the names that JSON5 uses,
-- which don't decode: see 'numberTypeToJSON'.  To decode and document them,
-- use 'realCodec'.
--
-- There is no 'HasCodec' instance for 'Double', because which values that
-- aren't finite to accept depends on the use, so choose a codec explicitly.
--
-- === Example usage
--
-- >>> toJSONVia doubleCodec 1.5
-- Number 1.5
-- >>> JSON.parseMaybe (parseJSONVia doubleCodec) (Number 1.5)
-- Just 1.5
-- >>> JSON.parseMaybe (parseJSONVia doubleCodec) Null
-- Nothing
-- >>> JSON.parseMaybe (parseJSONVia doubleCodec) (Number (scientific 1 400))
-- Nothing
-- >>> toJSONVia doubleCodec (1 / 0)
-- String "Infinity"
-- >>> JSON.parseMaybe (parseJSONVia doubleCodec) (String "Infinity")
-- Nothing
-- >>> toJSONVia doubleCodec (0 / 0)
-- String "NaN"
-- >>> JSON.parseMaybe (parseJSONVia doubleCodec) (String "NaN")
-- Nothing
--
--
-- ==== API Note
--
-- > doubleCodec = realCodec FloatingTypeDouble defaultNonFiniteOptions emptyBounds
doubleCodec :: JSONCodec Double
doubleCodec = realCodec FloatingTypeDouble defaultNonFiniteOptions emptyBounds

-- | Codec for 'Float' values
--
-- This is the 'Float' version of 'doubleCodec'.  There is no 'HasCodec'
-- instance for 'Float' either.
--
-- > floatCodec = realCodec FloatingTypeFloat defaultNonFiniteOptions emptyBounds
floatCodec :: JSONCodec Float
floatCodec = realCodec FloatingTypeFloat defaultNonFiniteOptions emptyBounds

-- | An object codec with a given name
--
--
-- === Example usage
--
-- > data Example = Example
-- >   { exampleText :: !Text,
-- >     exampleBool :: !Bool
-- >   }
-- >
-- > instance HasCodec Example where
-- >   codec =
-- >     object "Example" $
-- >       Example
-- >         <$> requiredField "text" "a text" .= exampleText
-- >         <*> requiredField "bool" "a bool" .= exampleBool
--
--
-- ==== API Note
--
-- This is a forward-compatible version 'ObjectOfCodec' with a name: a
-- 'ReferenceCodec' to the object's schema, and a 'Label' for its errors.
--
-- > object name oc = ReferenceCodec (SchemaName name) (ObjectOfCodec mempty (Just (Label name)) oc)
object :: Text -> ObjectCodec input output -> ValueCodec input output
object name oc = ReferenceCodec (SchemaName name) (ObjectOfCodec mempty (Just (Label name)) oc)

-- | A codec for bounded integers like 'Int', 'Int8', and 'Word'.
--
-- This codec will not have a name, and it will use the 'boundedNumberBounds' to add number bounds.
--
-- >>> let c = boundedIntegralCodec :: JSONCodec Int8
-- >>> toJSONVia c 5
-- Number 5.0
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 100)
-- Just 100
-- >>> JSON.parseMaybe (parseJSONVia c) (Number 200)
-- Nothing
boundedIntegralCodec :: forall i. (Integral i, Bounded i) => JSONCodec i
boundedIntegralCodec =
  dimapCodec fromIntegral fromIntegral $ integerWithBoundsCodec (boundedIntegralBounds @i)

-- | 'NumberBounds' for a bounded integral type.
--
-- You can call this using @TypeApplications@: @boundedIntegralBounds @Word@
boundedIntegralBounds :: forall i. (Integral i, Bounded i) => Bounds Integer
boundedIntegralBounds = fromIntegral <$> boundedBounds @i

-- | This is an unsafe (unchecked) version of 'integerCodec'.
unsafeUnboundedIntegerCodec :: JSONCodec Integer
unsafeUnboundedIntegerCodec =
  bimapCodec go fromIntegral scientificCodec
  where
    go s = case Scientific.floatingOrInteger s :: Either Float Integer of
      Right i -> Right i
      Left _ -> Left ("Number is not an integer: " <> show s)

-- | This is an unsafe (unchecked) version of 'naturalCodec'.
unsafeUnboundedNaturalCodec :: JSONCodec Natural
unsafeUnboundedNaturalCodec =
  bimapCodec go fromIntegral scientificCodec
  where
    -- Via 'Integer' rather than straight to 'Natural': 'floatingOrInteger'
    -- reaches its result type through 'fromInteger', and 'fromInteger' into
    -- 'Natural' throws on a negative number, so asking it for a 'Natural'
    -- turns a number this codec should refuse into an arithmetic underflow.
    go s = case Scientific.floatingOrInteger s :: Either Float Integer of
      Right i
        | i < 0 -> Left ("Number is negative: " <> show s)
        | otherwise -> Right (fromInteger i)
      Left _ -> Left ("Number is not an integer: " <> show s)

-- | A codec for a literal piece of 'Text'.
--
-- During parsing, only the given 'Text' is accepted.
--
-- During rendering, the given 'Text' is always output.
--
--
-- === Example usage
--
-- >>> let c = literalTextCodec "hello"
-- >>> toJSONVia c "hello"
-- String "hello"
-- >>> toJSONVia c "world"
-- String "hello"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "hello")
-- Just "hello"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "world")
-- Nothing
literalTextCodec :: Text -> JSONCodec Text
literalTextCodec text = EqCodec mempty text textCodec

-- | A codec for a literal value corresponding to a literal piece of 'Text'.
--
-- During parsing, only the given 'Text' is accepted.
--
-- During rendering, the given @value@ is always output.
--
--
-- === Example usage
--
-- >>> let c = literalTextValueCodec True "yes"
-- >>> toJSONVia c True
-- String "yes"
-- >>> toJSONVia c False
-- String "yes"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "yes") :: Maybe Bool
-- Just True
-- >>> JSON.parseMaybe (parseJSONVia c) (String "no") :: Maybe Bool
-- Nothing
literalTextValueCodec :: value -> Text -> JSONCodec value
literalTextValueCodec value text = dimapCodec (const value) (const text) (literalTextCodec text)

-- | A choice codec, but unlike 'eitherCodec', it's for the same output type instead of different ones.
--
-- While parsing, this codec will first try the left codec, then the right if that fails.
--
-- While rendering, the provided function is used to decide which codec to use for rendering.
--
-- Note: The reason this is less primitive than the 'eitherCodec' is that 'Either' makes it clear which codec you want to use for rendering.
-- In this case, we need to provide our own function for choosing which codec we want to use for rendering.
--
--
-- === Example usage
--
-- >>> :{
--   let c =
--        matchChoiceCodec
--         (literalTextCodec "even")
--         (literalTextCodec "odd")
--         (\s -> if s == "even" then Left s else Right s)
-- :}
--
-- >>> toJSONVia c "even"
-- String "even"
-- >>> toJSONVia c "odd"
-- String "odd"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "even") :: Maybe Text
-- Just "even"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "odd") :: Maybe Text
-- Just "odd"
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'matchChoiceCodecAs PossiblyJointUnion':
--
-- > disjointMatchChoiceCodec = matchChoiceCodecAs PossiblyJointUnion
matchChoiceCodec ::
  -- | First codec
  Codec context input output ->
  -- | Second codec
  Codec context input' output ->
  -- | Rendering chooser
  (newInput -> Either input input') ->
  Codec context newInput output
matchChoiceCodec = matchChoiceCodecAs PossiblyJointUnion

-- | Disjoint version of 'matchChoiceCodec'
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'matchChoiceCodecAs DisjointUnion':
--
-- > disjointMatchChoiceCodec = matchChoiceCodecAs DisjointUnion
disjointMatchChoiceCodec ::
  -- | First codec
  Codec context input output ->
  -- | Second codec
  Codec context input' output ->
  -- | Rendering chooser
  (newInput -> Either input input') ->
  Codec context newInput output
disjointMatchChoiceCodec = matchChoiceCodecAs DisjointUnion

-- | An even more general version of 'matchChoiceCodec' and 'disjointMatchChoiceCodec'.
matchChoiceCodecAs ::
  -- | Is the union DisjointUnion or PossiblyJointUnion
  Union ->
  -- | First codec
  Codec context input output ->
  -- | Second codec
  Codec context input' output ->
  -- | Rendering chooser
  (newInput -> Either input input') ->
  Codec context newInput output
matchChoiceCodecAs union c1 c2 renderingChooser =
  dimapCodec (either id id) renderingChooser $
    EitherCodec NoUnionDocs union c1 c2

-- | A choice codec for a list of options, each with their own rendering matcher.
--
-- During parsing, each of the codecs are tried from first to last until one succeeds.
--
-- During rendering, each matching function is tried until either one succeeds and the corresponding codec is used, or none succeed and the fallback codec is used.
--
--
-- === Example usage
--
-- >>> :{
--   let c =
--        matchChoicesCodec
--          [ (\s -> if s == "even" then Just s else Nothing, literalTextCodec "even")
--          , (\s -> if s == "odd" then Just s else Nothing, literalTextCodec "odd")
--          ] (literalTextCodec "fallback")
-- :}
--
-- >>> toJSONVia c "even"
-- String "even"
-- >>> toJSONVia c "odd"
-- String "odd"
-- >>> toJSONVia c "foobar"
-- String "fallback"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "even") :: Maybe Text
-- Just "even"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "odd") :: Maybe Text
-- Just "odd"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "foobar") :: Maybe Text
-- Nothing
-- >>> JSON.parseMaybe (parseJSONVia c) (String "fallback") :: Maybe Text
-- Just "fallback"
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'matchChoicesCodecAs DisjointUnion'.
--
-- > disjointMatchChoiceCodec = matchChoicesCodecAs DisjointUnion
matchChoicesCodec ::
  -- | Codecs, each with their own rendering matcher
  [(input -> Maybe input, Codec context input output)] ->
  -- | Fallback codec, in case none of the matchers in the list match
  Codec context input output ->
  Codec context input output
matchChoicesCodec = matchChoicesCodecAs PossiblyJointUnion

-- | Disjoint version of 'matchChoicesCodec'
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'matchChoicesCodecAs DisjointUnion'.
--
-- > disjointMatchChoiceCodec = matchChoicesCodecAs DisjointUnion
disjointMatchChoicesCodec ::
  -- | Codecs, each with their own rendering matcher
  [(input -> Maybe input, Codec context input output)] ->
  -- | Fallback codec, in case none of the matchers in the list match
  Codec context input output ->
  Codec context input output
disjointMatchChoicesCodec = matchChoicesCodecAs DisjointUnion

-- | An even more general version of 'matchChoicesCodec' and 'disjointMatchChoicesCodec'
matchChoicesCodecAs ::
  Union ->
  -- | Codecs, each with their own rendering matcher
  [(input -> Maybe input, Codec context input output)] ->
  -- | Fallback codec, in case none of the matchers in the list match
  Codec context input output ->
  Codec context input output
matchChoicesCodecAs union l fallback = go l
  where
    go = \case
      [] -> fallback
      ((m, c) : rest) -> matchChoiceCodecAs union c (go rest) $ \i -> case m i of
        Just j -> Left j
        Nothing -> Right i

-- | Use one codec for the default way of parsing and rendering, but then also
-- use a list of other codecs for potentially different parsing.
--
-- You can use this for keeping old ways of parsing intact while already rendering in the new way.
--
--
-- === Example usage
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq, Bounded, Enum)
-- >>> let c = parseAlternatives shownBoundedEnumCodec [stringConstCodec [(Apple, "foo"), (Orange, "bar")]]
-- >>> toJSONVia c Apple
-- String "Apple"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "foo") :: Maybe Fruit
-- Just Apple
-- >>> JSON.parseMaybe (parseJSONVia c) (String "Apple") :: Maybe Fruit
-- Just Apple
-- >>> JSON.parseMaybe (parseJSONVia c) (String "Tomato") :: Maybe Fruit
-- Nothing
parseAlternatives ::
  -- | Main codec, for parsing and rendering
  Codec context input output ->
  -- | Alternative codecs just for parsing
  [Codec context input output] ->
  Codec context input output
parseAlternatives c rest = go (c :| rest)
  where
    go :: NonEmpty (Codec context input output) -> Codec context input output
    go = \case
      (c' :| cRest) -> case NE.nonEmpty cRest of
        Nothing -> c'
        Just ne' -> matchChoiceCodec c' (go ne') Left

-- | Like 'parseAlternatives', but with only one alternative codec
--
--
-- === Example usage
-- ==== Values
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq, Bounded, Enum)
-- >>> let c = parseAlternative shownBoundedEnumCodec (stringConstCodec [(Apple, "foo"), (Orange, "bar")])
-- >>> toJSONVia c Apple
-- String "Apple"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "foo") :: Maybe Fruit
-- Just Apple
-- >>> JSON.parseMaybe (parseJSONVia c) (String "Apple") :: Maybe Fruit
-- Just Apple
--
-- ==== Required object fields
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq, Bounded, Enum)
-- >>> let c = shownBoundedEnumCodec
-- >>> let o = parseAlternative (requiredFieldWith "current" c "current key for this field") (requiredFieldWith "legacy" c "legacy key for this field")
-- >>> toJSONObjectVia o Apple
-- fromList [("current",String "Apple")]
-- >>> JSON.parseMaybe (parseJSONObjectVia o) (KM.fromList [("current",String "Apple")]) :: Maybe Fruit
-- Just Apple
-- >>> JSON.parseMaybe (parseJSONObjectVia o) (KM.fromList [("legacy",String "Apple")]) :: Maybe Fruit
-- Just Apple
-- >>> JSON.parseMaybe (parseJSONObjectVia o) (KM.fromList [("current",String "Tomato")]) :: Maybe Fruit
-- Nothing
--
-- ==== Required object fields
--
-- While 'parseAlternative' works exactly like you would expect it would with 'requiredField', using 'parseAlterternative' with optional fields has some pitfalls.
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq, Bounded, Enum)
-- >>> let c = shownBoundedEnumCodec
-- >>> let o = parseAlternative (optionalFieldWith "current" c "current key for this field") (optionalFieldWith "legacy" c "legacy key for this field")
-- >>> toJSONObjectVia o (Just Apple)
-- fromList [("current",String "Apple")]
-- >>> toJSONObjectVia o Nothing
-- fromList []
-- >>> JSON.parseMaybe (parseJSONObjectVia o) (KM.fromList [("current",String "Apple")]) :: Maybe (Maybe Fruit)
-- Just (Just Apple)
--
--
-- ! This is the important result !
-- The second 'optionalFieldWith' is not tried because the first one _succeeds_ in parsing 'Nothing'
--
-- >>> JSON.parseMaybe (parseJSONObjectVia o) (KM.fromList [("legacy",String "Apple")]) :: Maybe (Maybe Fruit)
-- Just Nothing
--
-- Here the parser succeeds as well, because it fails to parse the @current@ field, so it tries to parse the @legacy@ field, which is missing.
--
-- >>> JSON.parseMaybe (parseJSONObjectVia o) (KM.fromList [("current",String "Tomato")]) :: Maybe (Maybe Fruit)
-- Just Nothing
parseAlternative ::
  -- | Main codec, for parsing and rendering
  Codec context input output ->
  -- | Alternative codecs just for parsing
  Codec context input' output ->
  Codec context input output
parseAlternative c cAlt = matchChoiceCodec c cAlt Left

-- | A codec for an enum that can be written each with their own codec.
--
--
-- === WARNING
--
-- If you don't provide a string for one of the type's constructors, the last codec in the list will be used instead.
enumCodec ::
  forall enum context.
  (Eq enum) =>
  NonEmpty (enum, Codec context enum enum) ->
  Codec context enum enum
enumCodec = go
  where
    go :: NonEmpty (enum, Codec context enum enum) -> Codec context enum enum
    go ((e, c) :| rest) = case NE.nonEmpty rest of
      Nothing -> c
      Just ne -> disjointMatchChoiceCodec c (go ne) $ \i ->
        if e == i
          then Left e
          else Right i

-- | A codec for an enum that can be written as constant string values
--
--
-- === Example usage
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq)
-- >>> let c = stringConstCodec [(Apple, "foo"), (Orange, "bar")]
-- >>> toJSONVia c Orange
-- String "bar"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "foo") :: Maybe Fruit
-- Just Apple
--
--
-- === WARNING
--
-- If you don't provide a string for one of the type's constructors, the last string in the list will be used instead:
--
-- >>> let c = stringConstCodec [(Apple, "foo")]
-- >>> toJSONVia c Orange
-- String "foo"
stringConstCodec ::
  forall constant.
  (Eq constant) =>
  NonEmpty (constant, Text) ->
  JSONCodec constant
stringConstCodec =
  enumCodec
    . NE.map
      ( \(constant, text) ->
          ( constant,
            literalTextValueCodec constant text
          )
      )

-- | A codec for a 'Bounded' 'Enum' that uses the provided function to have the values correspond to literal 'Text' values.
--
--
-- === Example usage
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq, Enum, Bounded)
-- >>> :{
--   let c = boundedEnumCodec $ \case
--         Apple -> "foo"
--         Orange -> "bar"
-- :}
--
-- >>> toJSONVia c Apple
-- String "foo"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "bar") :: Maybe Fruit
-- Just Orange
boundedEnumCodec ::
  forall enum.
  (Eq enum, Enum enum, Bounded enum) =>
  (enum -> T.Text) ->
  JSONCodec enum
boundedEnumCodec showFunc =
  let ls = [minBound .. maxBound]
   in case NE.nonEmpty ls of
        Nothing -> error "0 enum values ?!"
        Just ne -> stringConstCodec (NE.map (\v -> (v, showFunc v)) ne)

-- | A codec for a 'Bounded' 'Enum' that uses its 'Show' instance to have the values correspond to literal 'Text' values.
--
--
-- === Example usage
--
-- >>> data Fruit = Apple | Orange deriving (Show, Eq, Enum, Bounded)
-- >>> let c = shownBoundedEnumCodec
-- >>> toJSONVia c Apple
-- String "Apple"
-- >>> JSON.parseMaybe (parseJSONVia c) (String "Orange") :: Maybe Fruit
-- Just Orange
shownBoundedEnumCodec ::
  forall enum.
  (Show enum, Eq enum, Enum enum, Bounded enum) =>
  JSONCodec enum
shownBoundedEnumCodec = boundedEnumCodec (T.pack . show)

-- | Helper function for 'optionalFieldOrNullWith' and 'optionalFieldOrNull'.
--
-- You probably don't need this.
orNullHelper ::
  ObjectCodec (Maybe (Maybe input)) (Maybe (Maybe output)) ->
  ObjectCodec (Maybe input) (Maybe output)
orNullHelper = dimapCodec f g
  where
    f :: Maybe (Maybe input) -> Maybe input
    f = \case
      Nothing -> Nothing
      Just Nothing -> Nothing
      Just (Just a) -> Just a
    g :: Maybe output -> Maybe (Maybe output)
    g = \case
      Nothing -> Nothing
      Just a -> Just (Just a)

-- | Name a codec.
--
-- This is used to allow for references to the codec, and that's necessary
-- to produce finite documentation for recursive codecs.
--
--
-- ==== API Note
--
-- This is a forward-compatible version of 'ReferenceCodec'.
--
-- > named name = ReferenceCodec (SchemaName name)
named :: Text -> ValueCodec input output -> ValueCodec input output
named name = ReferenceCodec (SchemaName name)

-- | Produce a codec using a type's 'FromJSON' and 'ToJSON' instances.
--
-- You will only want to use this if you cannot figure out how to produce a
-- 'JSONCodec' for your type.
--
-- Note that this will not have good documentation because, at a codec level,
-- it's just parsing and rendering a 'JSON.Value'.
--
--
-- === Example usage
--
-- >>> toJSONVia (codecViaAeson "Int") (5 :: Int)
-- Number 5.0
-- >>> JSON.parseMaybe (parseJSONVia (codecViaAeson "Int")) (Number 5) :: Maybe Int
-- Just 5
codecViaAeson ::
  (FromJSON a, ToJSON a) =>
  -- | Name
  Text ->
  JSONCodec a
codecViaAeson doc = bimapCodec (JSON.parseEither JSON.parseJSON) JSON.toJSON valueCodec <?> doc

-- TODO 'aeson' has it's own custom datetime serialising code in the module @Data.Aeson.Encoding.Builder@:
-- The core function here is `Data.Aeson.Encoding.Builder.timeOfDay64`.
-- However, this module is private.
-- There is @Data.Aeson.Encoding.Internal@, which interestingly isn't private, but it's only exposed functions
-- wrap the return bytestring in a quotes. Only for the quotes to be removed in `Data.Aeson.Types.ToJSON.stringEncoding`
-- This all seems a bit silly.
-- I think `aeson` should just expose @Data.Aeson.Encoding.Builder@ and it's datetime instances should just take those builders,
-- convert them to Text and be done with it.
-- I plan to submit a PR to 'aeson' to do this.
-- In the meantime, I think the best way to ensure we are exactly behaving as 'aeson' is just to _assume_ aeson is returning a string
-- This is a correct assumption for any of the datetime types, but using this function generally is unsafe.
unsafeCodecViaAesonString ::
  (FromJSON a, ToJSON a) =>
  -- | Name
  Text ->
  JSONCodec a
unsafeCodecViaAesonString doc = bimapCodec (JSON.parseEither JSON.parseJSON . JSON.String) (unsafeAesonValueToString . JSON.toJSON) textCodec <?> doc
  where
    unsafeAesonValueToString v = case v of
      JSON.String s -> s
      _ -> error $ "unsafeAesonValueToString failed.\n " ++ show v ++ "\n is not a JSON string."
