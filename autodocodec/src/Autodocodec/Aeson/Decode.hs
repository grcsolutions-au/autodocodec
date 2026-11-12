{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# OPTIONS_GHC -fno-warn-partial-type-signatures #-}

module Autodocodec.Aeson.Decode
  ( -- * Decoding JSON Values
    parseJSONViaCodec,
    parseJSONVia,

    -- ** Decoding JSON Objects
    parseJSONObjectViaCodec,
    parseJSONObjectVia,

    -- ** Internal
    parseJSONContextVia,
  )
where

import qualified Autodocodec.Aeson.Compat as Compat
import Autodocodec.Class
import Autodocodec.Codec
import Control.Monad
import Data.Aeson as JSON
import Data.Aeson.Types as JSON
import Data.Coerce (coerce)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Map (Map)
import Data.Scientific as Scientific
import qualified Data.Text as T
import Data.Vector (Vector)
import qualified Data.Vector as V

-- | Implement 'JSON.parseJSON' via a type's codec.
parseJSONViaCodec :: (HasCodec a) => JSON.Value -> JSON.Parser a
parseJSONViaCodec = parseJSONVia codec

-- | Implement 'JSON.parseJSON' via a given codec.
parseJSONVia :: ValueCodec void a -> JSON.Value -> JSON.Parser a
parseJSONVia = parseJSONContextVia

parseJSONObjectViaCodec :: (HasObjectCodec a) => JSON.Object -> JSON.Parser a
parseJSONObjectViaCodec = parseJSONObjectVia objectCodec

parseJSONObjectVia :: ObjectCodec void a -> JSON.Object -> JSON.Parser a
parseJSONObjectVia = parseJSONContextVia

-- | Parse via a general codec.
--
-- You probably won't need this. See 'eitherDecodeViaCodec', 'parseJSONViaCodec' and 'parseJSONVia' instead.
parseJSONContextVia :: Codec context void a -> context -> JSON.Parser a
parseJSONContextVia codec_ context_ =
  modifyFailure (\s -> if '\n' `elem` s then "\n" ++ s else s) $
    go context_ codec_
  where
    -- We use type-annotations here for readability of type information that is
    -- gathered to case-matching on GADTs, they aren't strictly necessary.
    go :: context -> Codec context void a -> JSON.Parser a
    go value = \case
      VoidCodec _ -> fail "Cannot decode a Void."
      NullCodec _ ml -> case (value :: JSON.Value) of
        Null -> coerce (pure () :: JSON.Parser ())
        _ -> withLabel ml $ typeMismatch "Null" value
      BoolCodec _ mname -> case mname of
        Nothing -> coerce (parseJSON value :: JSON.Parser Bool)
        Just name -> coerce $ withBool (T.unpack (unLabel name)) pure value
      StringCodec _ mname t ->
        -- aeson's parser for the type, so that the time types are read
        -- exactly as aeson reads them.
        coerce <$> parseStringOfType mname t value
      NumberCodec _ mname t -> case value of
        -- A value that isn't finite is a string: see 'numberTypeToJSON'.
        JSON.String name
          | NumberTypeIEEE754 ft o bounds <- t,
            Just v <- nonFiniteFromText name ->
              if v `elem` ieee754NonFinite o bounds
                then pure (coerce (ieee754FromNonFinite ft v))
                else fail $ unwords [show name, "isn't allowed for this", T.unpack (numberTypeName t)]
        _ -> do
          -- Parsed as a 'Scientific' first, so that @null@ isn't read as
          -- @NaN@, but failing with the name of its own type.  Then aeson's
          -- instance for the type checks its range, and only the codec's
          -- own bounds are left to check.
          s <- parseScientific (maybe (numberTypeName t) unLabel mname) value
          case numberTypeCheck t s of
            Left err -> fail err
            Right n -> pure (coerce n)
      ArrayOfCodec _ mname ab c ->
        ( \f -> case mname of
            Nothing -> parseJSON value >>= f
            Just name -> withArray (T.unpack (unLabel name)) f value
        )
          ( \vector -> case checkArrayBounds ab (vector :: Vector JSON.Value) of
              Left err -> fail err
              Right _ ->
                coerce $
                  forM
                    (V.indexed vector)
                    ( \(ix, v) ->
                        go v c JSON.<?> Index ix
                    )
          )
      ObjectOfCodec _ mname c ->
        ( \f -> case mname of
            Nothing -> parseJSON value >>= f
            Just name -> withObject (T.unpack (unLabel name)) f value
        )
          (\object_ -> (`go` c) (object_ :: JSON.Object))
      HashMapCodec _ ml c -> withObjectLabel ml value $ coerce (Compat.liftParseJSON (`go` c) (`go` listCodec c) value :: JSON.Parser (HashMap _ _))
      MapCodec _ ml c -> withObjectLabel ml value $ coerce (Compat.liftParseJSON (`go` c) (`go` listCodec c) value :: JSON.Parser (Map _ _))
      ValueCodec _ -> pure $ coerce value
      EqCodec _ expected c -> do
        actual <- go value c
        if expected == actual
          then pure (coerce actual)
          else fail $ unwords ["Expected", show expected, "but got", show actual]
      BimapCodec f _ c -> do
        old <- go value c
        case f old of
          Left err -> fail err
          Right new -> pure new
      EitherCodec _ u c1 c2 ->
        let leftParser v = Left <$> go v c1
            rightParser v = Right <$> go v c2
         in coerce $ case u of
              PossiblyJointUnion ->
                case parseEither leftParser value of
                  Right l -> pure l
                  Left err -> prependFailure ("  Previous branch failure: " <> err <> "\n") (rightParser value)
              DisjointUnion ->
                case (parseEither leftParser value, parseEither rightParser value) of
                  (Right l, Left _) -> pure l
                  (Left _, Right r) -> pure r
                  (Right _, Right _) -> fail "Both branches of a disjoint union succeeded."
                  (Left lErr, Left rErr) ->
                    fail $
                      unlines
                        [ "Both branches of a disjoint union failed: ",
                          unwords ["Left:  ", lErr],
                          unwords ["Right: ", rErr]
                        ]
      DiscriminatedUnionCodec propertyName _ m -> do
        discriminatorValue <- (value :: JSON.Object) JSON..: Compat.toKey (unKeyName propertyName)
        case HashMap.lookup discriminatorValue m of
          Nothing -> fail $ "Unexpected discriminator value: " <> show discriminatorValue
          Just (_, c) ->
            go value c
      ReferenceCodec _ c -> go value c
      RequiredKeyCodec k c _ -> do
        valueAtKey <- (value :: JSON.Object) JSON..: Compat.toKey (unKeyName k)
        coerce $ go valueAtKey c JSON.<?> Key (Compat.toKey (unKeyName k))
      OptionalKeyCodec k c _ -> do
        let key = Compat.toKey (unKeyName k)
            mValueAtKey = Compat.lookupKey key (value :: JSON.Object)
        coerce $ forM mValueAtKey $ \valueAtKey -> go (valueAtKey :: JSON.Value) c JSON.<?> Key key
      OptionalKeyWithDefaultCodec k c defaultValue _ -> do
        let key = Compat.toKey (unKeyName k)
            mValueAtKey = Compat.lookupKey key (value :: JSON.Object)
        coerce $ case mValueAtKey of
          Nothing -> pure defaultValue
          Just valueAtKey -> go (valueAtKey :: JSON.Value) c JSON.<?> Key key
      OptionalKeyWithOmittedDefaultCodec k c defaultValue mDoc -> go value $ OptionalKeyWithDefaultCodec k c defaultValue mDoc
      PureCodec a -> pure a
      ApCodec ocf oca -> go (value :: JSON.Object) ocf <*> go (value :: JSON.Object) oca

-- | Fail with the label in the message, as aeson's @with*@ functions do:
-- "parsing <label> failed, ...".
withLabel :: Maybe Label -> JSON.Parser a -> JSON.Parser a
withLabel = \case
  Nothing -> id
  Just l -> prependFailure ("parsing " <> T.unpack (unLabel l) <> " failed, ")

-- | Check that a value is an object, with the label in the message, before parsing it.
--
-- Without a label, the parser checks this itself.
withObjectLabel :: Maybe Label -> JSON.Value -> JSON.Parser a -> JSON.Parser a
withObjectLabel ml value p = case ml of
  Nothing -> p
  Just l -> withObject (T.unpack (unLabel l)) (const p) value

-- | Parse a @string@ value as the type that a 'StringType' stands for.
--
-- The text types are parsed as 'T.Text' and converted, so that they fail
-- with aeson's message for 'T.Text'.  The time types are parsed with aeson's
-- parser for the type.
parseStringOfType :: Maybe Label -> StringType s -> JSON.Value -> JSON.Parser s
parseStringOfType mname t value =
  let parseText bounds = do
        text <- case mname of
          Nothing -> parseJSON value
          Just name -> withText (T.unpack (unLabel name)) pure value
        either fail pure (checkStringBounds bounds text)
      parseTime :: (FromJSON a) => JSON.Parser a
      parseTime = case mname of
        Nothing -> parseJSON value
        Just name -> withText (T.unpack (unLabel name)) (const (parseJSON value)) value
   in case t of
        StringTypePlain p bounds -> plainStringFromText p <$> parseText bounds
        StringTypeDay -> parseTime
        StringTypeLocalTime -> parseTime
        StringTypeUTCTime -> parseTime
        StringTypeTimeOfDay -> parseTime
        StringTypeZonedTime -> parseTime

-- | The name of the type that a 'NumberType' stands for, to fail with when the codec has no name.
numberTypeName :: NumberType n -> T.Text
numberTypeName = \case
  -- The constructor's name without its prefix, like "Int8".
  NumberTypeIsScientific (ScientificTypeIntegral t _) _ -> T.drop (T.length "IntegralType") (T.pack (show t))
  NumberTypeIsScientific (ScientificTypeScientific _) _ -> "Scientific"
  NumberTypeIEEE754 t _ _ -> T.pack (floatingTypeName t)

-- | Parse a @number@ value as a 'Scientific', with the given name in the error message.
--
-- With the name @"Scientific"@, this fails as aeson's parser for 'Scientific' does.
parseScientific :: T.Text -> JSON.Value -> JSON.Parser Scientific
parseScientific name = withScientific (T.unpack name) pure
