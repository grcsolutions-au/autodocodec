{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.Schema
  ( jsonSchemaViaCodec,
    jsonSchemaVia,
    jsonObjectSchemaViaCodec,
    jsonObjectSchemaVia,
    JSONSchema (..),
    ObjectSchema (..),
    KeyRequirement (..),
    validateAccordingTo,
    validateObjectAccordingTo,
  )
where

import Autodocodec
import qualified Autodocodec.Aeson.Compat as Compat
import Control.Monad
import Control.Monad.State
import Data.Aeson (FromJSON (..), ToJSON (..))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import qualified Data.HashMap.Strict as HM
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Scientific
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Aeson ()
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)

-- | A JSON Schema
--
-- http://json-schema.org/understanding-json-schema/reference/index.html
--
-- Contrary to a 'Codec', values of this type should be finite.
--
-- NOTE: This schema roundtrips to JSON, but it cannot expres everything that a fully-featured json-schema may be able to express.
data JSONSchema
  = AnySchema
  | -- | Not the given schema: @{"not": s}@.  @NotSchema AnySchema@ matches
    -- no value.
    NotSchema !JSONSchema
  | NullSchema
  | BoolSchema
  | StringSchema !StringBounds
  | -- | An integer, with its bounds and the number it must be a multiple of, if any
    IntegerSchema !(Bounds Integer) !(Maybe Integer)
  | -- | A number, with its bounds and the power of ten it must be a multiple of: see 'NumberCodec'
    NumberSchema !(Bounds Scientific) !(Maybe Int)
  | ArraySchema !ArrayBounds !JSONSchema
  | MapSchema !JSONSchema
  | -- | This needs to be a list because keys should stay in their original ordering.
    ObjectSchema !ObjectSchema
  | ValueSchema !JSON.Value
  | AnyOfSchema !(NonEmpty JSONSchema)
  | OneOfSchema !(NonEmpty JSONSchema)
  | CommentSchema !Text !JSONSchema
  | -- | A schema with a @title@
    TitleSchema !Text !JSONSchema
  | -- | A schema with an example value, output as a one-element @examples@
    ExampleSchema !JSON.Value !JSONSchema
  | RefSchema !Text
  | WithDefSchema !(Map Text JSONSchema) !JSONSchema
  deriving (Show, Eq, Ord, Generic)

instance Validity JSONSchema where
  validate js =
    mconcat
      [ genericValidate js,
        declare "never has two nested comments" $ case js of
          CommentSchema _ (CommentSchema _ _) -> False
          _ -> True,
        case js of
          AnyOfSchema cs -> declare "there are 2 of more choices" $ length cs >= 2
          OneOfSchema cs -> declare "there are 2 of more choices" $ length cs >= 2
          IntegerSchema _ mm -> declare "the multipleOf isn't 0" $ mm /= Just 0
          _ -> valid
      ]

instance ToJSON JSONSchema where
  toJSON = JSON.object . go
    where
      go :: JSONSchema -> [JSON.Pair]
      go = \case
        AnySchema -> []
        NotSchema s -> ["not" JSON..= s]
        NullSchema -> ["type" JSON..= ("null" :: Text)]
        BoolSchema -> ["type" JSON..= ("boolean" :: Text)]
        -- The format of a time type isn't output: none of them is written
        -- down for JSON Schema yet.
        StringSchema sb ->
          catMaybes
            [ Just ("type" JSON..= ("string" :: Text)),
              ("maxLength" JSON..=) <$> boundsUpper sb,
              ("minLength" JSON..=) <$> boundsLower sb
            ]
        IntegerSchema Bounds {..} mm ->
          catMaybes
            [ Just ("type" JSON..= ("integer" :: Text)),
              ("minimum" JSON..=) <$> boundsLower,
              ("maximum" JSON..=) <$> boundsUpper,
              ("multipleOf" JSON..=) . abs <$> mm
            ]
        NumberSchema Bounds {..} e ->
          catMaybes
            [ Just ("type" JSON..= ("number" :: Text)),
              ("minimum" JSON..=) <$> boundsLower,
              ("maximum" JSON..=) <$> boundsUpper,
              ("multipleOf" JSON..=) <$> minimumExponentMultipleOf e
            ]
        ArraySchema ab s ->
          let itemSchemaVal = go s
           in catMaybes
                [ Just ("type" JSON..= ("array" :: Text)),
                  Just ("items", JSON.object itemSchemaVal),
                  ("minItems" JSON..=) <$> boundsLower ab,
                  ("maxItems" JSON..=) <$> boundsUpper ab
                ]
        ValueSchema v -> ["const" JSON..= v]
        MapSchema s ->
          let itemSchemaVal = go s
           in ["type" JSON..= ("object" :: Text), "additionalProperties" JSON..= JSON.object itemSchemaVal]
        ObjectSchema os ->
          case toJSON os of
            JSON.Object o -> Compat.toList o
            _ -> [] -- Should not happen.
        AnyOfSchema jcs ->
          let svals :: [JSON.Value]
              svals = map (JSON.object . go) (NE.toList jcs)
              val :: JSON.Value
              val = (JSON.toJSON :: [JSON.Value] -> JSON.Value) svals
           in [("anyOf", val)]
        OneOfSchema jcs ->
          let svals :: [JSON.Value]
              svals = map (JSON.object . go) (NE.toList jcs)
              val :: JSON.Value
              val = (JSON.toJSON :: [JSON.Value] -> JSON.Value) svals
           in [("oneOf", val)]
        (CommentSchema outerComment (CommentSchema innerComment s)) ->
          go (CommentSchema (outerComment <> "\n" <> innerComment) s)
        CommentSchema comment s -> ("$comment" JSON..= comment) : go s
        -- These go after the inner schema's keys: when two of the same kind
        -- are nested, the later key wins in the object, and the outer one
        -- describes the more specific use.
        TitleSchema t s -> go s ++ ["title" JSON..= t]
        ExampleSchema e s -> go s ++ ["examples" JSON..= [e]]
        RefSchema name -> ["$ref" JSON..= (defsPrefix <> name :: Text)]
        WithDefSchema defs s -> ("$defs" JSON..= defs) : go s

-- | Read the @multipleOf@ of a number schema as the power of ten it is: see 'NumberCodec'.
--
-- Fails for a @multipleOf@ that isn't a power of ten, because 'NumberSchema'
-- can't hold one.
parseMinimumExponent :: JSON.Object -> JSON.Parser (Maybe Int)
parseMinimumExponent o = do
  mm <- o JSON..:? "multipleOf"
  forM mm $ \m ->
    let n = normalize m
     in if coefficient n == 1
          then pure (base10Exponent n)
          else fail $ unwords ["Only a power of ten is supported as the multipleOf of a number, but got", show (m :: Scientific)]

-- | Read the @multipleOf@ of an integer schema.
--
-- Fails for a @multipleOf@ that isn't an integer, or is @0@.  aeson's
-- instance for 'Integer' refuses a @multipleOf@ like @1e1000000000@, so that
-- it doesn't build a huge number.
parseIntegerMultipleOf :: JSON.Object -> JSON.Parser (Maybe Integer)
parseIntegerMultipleOf o = do
  mm <- o JSON..:? "multipleOf"
  forM mm $ \m ->
    if m == (0 :: Integer)
      then fail "The multipleOf of an integer must not be 0"
      else pure m

instance FromJSON JSONSchema where
  parseJSON = JSON.withObject "JSONSchema" $ \o -> do
    mt <- o JSON..:? "type"
    mc <- o JSON..:? "$comment"
    let commentFunc = maybe id CommentSchema mc
    mdefs <- o JSON..:? "$defs"
    let defsFunc = maybe id WithDefSchema mdefs
    mtitle <- o JSON..:? "title"
    -- Only the first example is kept, because 'ExampleSchema' holds one.
    mexamples <- o JSON..:? "examples"
    let annotationsFunc =
          maybe id TitleSchema mtitle
            . maybe id ExampleSchema (mexamples >>= listToMaybe)
    mnot <- o JSON..:? "not"
    fmap (commentFunc . defsFunc . annotationsFunc) $ case mt :: Maybe Text of
      Nothing | Just s <- mnot -> pure $ NotSchema s
      Just "null" -> pure NullSchema
      Just "boolean" -> pure BoolSchema
      Just "string" -> do
        boundsLower <- o JSON..:? "minLength"
        boundsUpper <- o JSON..:? "maxLength"
        pure $ StringSchema Bounds {..}
      Just "integer" -> do
        boundsLower <- o JSON..:? "minimum"
        boundsUpper <- o JSON..:? "maximum"
        multipleOf <- parseIntegerMultipleOf o
        pure $ IntegerSchema Bounds {..} multipleOf
      Just "number" -> do
        boundsLower <- o JSON..:? "minimum"
        boundsUpper <- o JSON..:? "maximum"
        minimumExponent <- parseMinimumExponent o
        pure $ NumberSchema Bounds {..} minimumExponent
      Just "array" -> do
        mI <- o JSON..:? "items"
        boundsLower <- o JSON..:? "minItems"
        boundsUpper <- o JSON..:? "maxItems"
        let ab = Bounds {..}
        case mI of
          Nothing -> pure $ ArraySchema ab AnySchema
          Just is -> pure $ ArraySchema ab is
      Just "object" -> do
        mAdditional <- o JSON..:? "additionalProperties"
        case mAdditional of
          Nothing -> ObjectSchema <$> parseJSON (JSON.Object o)
          Just additional -> pure $ MapSchema additional
      Nothing -> do
        mAny <- o JSON..:? "anyOf"
        case mAny of
          Just anies -> pure $ AnyOfSchema anies
          Nothing -> do
            mOne <- o JSON..:? "oneOf"
            case mOne of
              Just ones -> pure $ OneOfSchema ones
              Nothing -> do
                let mConst = Compat.lookupKey "const" o
                case mConst of
                  Just constant -> pure $ ValueSchema constant
                  Nothing -> do
                    mRef <- o JSON..:? "$ref"
                    pure $ case mRef of
                      Just ref -> case T.stripPrefix defsPrefix ref of
                        Just name -> RefSchema name
                        Nothing -> AnySchema
                      Nothing -> AnySchema
      t -> fail $ "unknown schema type: " <> show t

data ObjectSchema
  = ObjectKeySchema !Text !KeyRequirement !JSONSchema !(Maybe Text)
  | ObjectAnySchema -- For 'pure'
  | ObjectAnyOfSchema !(NonEmpty ObjectSchema)
  | ObjectOneOfSchema !(NonEmpty ObjectSchema)
  | ObjectAllOfSchema !(NonEmpty ObjectSchema)
  deriving (Show, Eq, Ord, Generic)

instance Validity ObjectSchema

instance FromJSON ObjectSchema where
  parseJSON = JSON.withObject "ObjectSchema" go
    where
      go :: JSON.Object -> JSON.Parser ObjectSchema
      go o = do
        t <- o JSON..: "type"
        guard $ t == ("object" :: Text)
        mAllOf <- o JSON..:? "allOf"
        case mAllOf of
          Just ao -> do
            ne <- parseJSON ao
            ObjectAllOfSchema <$> mapM go ne
          Nothing -> do
            mAnyOf <- o JSON..:? "anyOf"
            case mAnyOf of
              Just anies -> do
                ne <- parseJSON anies
                ObjectAnyOfSchema <$> mapM go ne
              Nothing -> do
                mOneOf <- o JSON..:? "oneOf"
                case mOneOf of
                  Just ones -> do
                    ne <- parseJSON ones
                    ObjectOneOfSchema <$> mapM go ne
                  Nothing -> do
                    props <- o JSON..:? "properties" JSON..!= HM.empty
                    reqs <- o JSON..:? "required" JSON..!= []
                    let keySchemaFor k v = do
                          ks <- parseJSON v
                          let (mDoc, ks') = case ks of
                                CommentSchema doc ks'' -> (Just doc, ks'')
                                _ -> (Nothing, ks)
                          pure $
                            if k `elem` reqs
                              then ObjectKeySchema k Required ks' mDoc
                              else ObjectKeySchema k (Optional Nothing) ks' mDoc
                    keySchemas <- mapM (uncurry keySchemaFor) (HM.toList props)
                    pure $ case NE.nonEmpty keySchemas of
                      Nothing -> ObjectAnySchema
                      Just (el :| []) -> el
                      Just ne -> ObjectAllOfSchema ne

instance ToJSON ObjectSchema where
  toJSON = JSON.object . (("type" JSON..= ("object" :: Text)) :) . go
    where
      go :: ObjectSchema -> [JSON.Pair]
      go = \case
        ObjectAnySchema -> []
        ObjectKeySchema k kr ks mDoc ->
          let (propVal, req) = keySchemaToPieces (k, kr, ks, mDoc)
           in -- TODO deal with the default value somehow.
              concat [["properties" JSON..= JSON.object [Compat.toKey k JSON..= propVal]], ["required" JSON..= [k] | req]]
        ObjectAnyOfSchema ne -> ["anyOf" JSON..= NE.map toJSON ne]
        ObjectOneOfSchema ne -> ["oneOf" JSON..= NE.map toJSON ne]
        ObjectAllOfSchema ne ->
          case mapM parseAndObjectKeySchema (NE.toList ne) of
            Nothing -> ["allOf" JSON..= NE.map toJSON ne]
            Just ne' ->
              let f (hm, l) tup@(k, _, _, _) =
                    let (propVal, req) = keySchemaToPieces tup
                     in (HM.insert k propVal hm, if req then k : l else l)
                  (propValMap, reqs) = foldl' f (HM.empty, []) (concat ne')
               in concat [["properties" JSON..= propValMap], ["required" JSON..= reqs | not $ null reqs]]

      keySchemaToPieces :: (Text, KeyRequirement, JSONSchema, Maybe Text) -> (JSON.Value, Bool)
      keySchemaToPieces (_, kr, ks, mDoc) =
        let propVal = toJSON (maybe id CommentSchema mDoc ks)
         in (propVal, kr == Required)

      parseAndObjectKeySchema :: ObjectSchema -> Maybe [(Text, KeyRequirement, JSONSchema, Maybe Text)]
      parseAndObjectKeySchema = \case
        ObjectKeySchema k kr ks mDoc -> Just [(k, kr, ks, mDoc)]
        ObjectAllOfSchema os -> concat <$> mapM parseAndObjectKeySchema os
        _ -> Nothing

defsPrefix :: Text
defsPrefix = "#/$defs/"

data KeyRequirement
  = Required
  | Optional !(Maybe JSON.Value) -- Default value
  deriving (Show, Eq, Ord, Generic)

instance Validity KeyRequirement

jsonSchemaViaCodec :: forall a. (HasCodec a) => JSONSchema
jsonSchemaViaCodec = jsonSchemaVia (codec @a)

jsonSchemaVia :: ValueCodec input output -> JSONSchema
jsonSchemaVia c =
  let Documentation root definitions = documentCodec c
      render v = evalState (docValueJSONSchema AtRoot v) S.empty
      schema = render root
   in if M.null definitions
        then schema
        else WithDefSchema (M.fromList [(name, render d) | (SchemaName name, d) <- M.toList definitions]) schema

jsonObjectSchemaViaCodec :: forall a. (HasObjectCodec a) => ObjectSchema
jsonObjectSchemaViaCodec = jsonObjectSchemaVia (objectCodec @a)

-- | An 'ObjectSchema' has nowhere to put definitions, so each one is where
-- its name is first used.
jsonObjectSchemaVia :: ObjectCodec input output -> ObjectSchema
jsonObjectSchemaVia c =
  let Documentation root definitions = documentObjectCodec c
   in evalState (docObjectJSONSchema (AtFirstUse definitions) root) S.empty

-- | Where the definitions of named schemas go.
data Placement
  = -- | All together, around the whole schema
    AtRoot
  | -- | Each where its name is first used, with the definitions to put there
    AtFirstUse (Map SchemaName DocValue)

-- | The names of the definitions that have been put in the schema already.
type Placed = State (Set SchemaName)

-- | The 'JSONSchema' of the documentation of a value codec.
docValueJSONSchema :: Placement -> DocValue -> Placed JSONSchema
docValueJSONSchema p = \case
  DocInline ds shape ->
    docsSchema ds <$> case shape of
      DocNull -> pure NullSchema
      DocVoid -> pure $ NotSchema AnySchema
      DocAny -> pure AnySchema
      DocBool -> pure BoolSchema
      DocString t -> pure $ StringSchema (stringTypeBounds t)
      DocNumber t -> pure $ case t of
        NumberTypeIsScientific st bounds -> case st of
          ScientificTypeIntegral it _ ->
            let toInteger' = withIntegralType it toInteger
             in IntegerSchema (toInteger' <$> effectiveScientificBounds st bounds) (toInteger' <$> scientificTypeMultipleOf st)
          ScientificTypeScientific me -> NumberSchema (numberTypeScientificBounds t) me
        -- The values that aren't finite that it decodes are strings.
        NumberTypeIEEE754 _ o bounds ->
          let number = NumberSchema (numberTypeScientificBounds t) Nothing
           in case ieee754NonFinite o bounds of
                [] -> number
                vs -> OneOfSchema (number :| map (ValueSchema . JSON.String . nonFiniteText) vs)
      DocArray ab s -> ArraySchema ab <$> docValueJSONSchema p s
      DocMap s -> MapSchema <$> docValueJSONSchema p s
      DocObjectOf o -> ObjectSchema <$> docObjectJSONSchema p o
      DocLiteral value -> pure $ ValueSchema value
      DocUnion u v1 v2 -> do
        schemas <- traverse (docValueJSONSchema p) (unionBranches u v1 <> unionBranches u v2)
        pure $ case u of
          DisjointUnion -> OneOfSchema schemas
          PossiblyJointUnion -> AnyOfSchema schemas
  DocReference name@(SchemaName n) -> case p of
    AtRoot -> pure $ RefSchema n
    AtFirstUse definitions -> do
      placed <- gets (S.member name)
      case M.lookup name definitions of
        Just d | not placed -> do
          modify (S.insert name)
          s <- docValueJSONSchema p d
          pure $ WithDefSchema (M.singleton n s) (RefSchema n)
        _ -> pure $ RefSchema n

-- | A schema with docs: the descriptions, outermost first, then the title, then the example.
docsSchema :: Docs JSON.Value -> JSONSchema -> JSONSchema
docsSchema (Docs ds mt me) s = foldr CommentSchema (maybe id TitleSchema mt (maybe id ExampleSchema me s)) ds

-- | The 'ObjectSchema' of the documentation of an object codec.
docObjectJSONSchema :: Placement -> DocObject -> Placed ObjectSchema
docObjectJSONSchema p = \case
  DocRequiredKey (KeyName k) s ds -> (\ks -> ObjectKeySchema k Required ks (docsDescription ds)) <$> keyValueSchema p ds s
  DocOptionalKey (KeyName k) mDefault s ds -> (\ks -> ObjectKeySchema k (Optional mDefault) ks (docsDescription ds)) <$> keyValueSchema p ds s
  DocObjectPure -> pure ObjectAnySchema
  o@(DocObjectAp {}) -> ObjectAllOfSchema <$> traverse (docObjectJSONSchema p) (objectAllBranches o)
  DocObjectUnion u o1 o2 -> do
    schemas <- traverse (docObjectJSONSchema p) (objectUnionBranches u o1 <> objectUnionBranches u o2)
    pure $ case u of
      DisjointUnion -> ObjectOneOfSchema schemas
      PossiblyJointUnion -> ObjectAnyOfSchema schemas
  DocDiscriminatedUnion pn m -> case NE.nonEmpty (discriminatedBranches pn m) of
    Nothing -> pure ObjectAnySchema
    Just ne -> ObjectOneOfSchema <$> traverse (docObjectJSONSchema p) ne

-- | The schema of the value of a key, with the title and example of the key.
--
-- The descriptions of the key are the key's own: see 'ObjectKeySchema'.
keyValueSchema :: Placement -> Docs JSON.Value -> DocValue -> Placed JSONSchema
keyValueSchema p (Docs _ mt me) s = maybe id TitleSchema mt . maybe id ExampleSchema me <$> docValueJSONSchema p s

validateAccordingTo :: JSON.Value -> JSONSchema -> Bool
validateAccordingTo val schema = (`evalState` M.empty) $ validateValue val schema

validateObjectAccordingTo :: JSON.Value -> JSONSchema -> Bool
validateObjectAccordingTo val schema = (`evalState` M.empty) $ validateValue val schema

validateValue :: JSON.Value -> JSONSchema -> State (Map Text JSONSchema) Bool
validateValue value = \case
  AnySchema -> pure True
  NotSchema s -> not <$> validateValue value s
  NullSchema -> pure $ value == JSON.Null
  BoolSchema -> pure $ case value of
    JSON.Bool _ -> True
    _ -> False
  StringSchema bounds -> pure $ case value of
    JSON.String s -> case checkStringBounds bounds s of
      Left _ -> False
      Right _ -> True
    _ -> False
  IntegerSchema bounds mm -> pure $ case value of
    -- An integer is a multiple of 10 ^ 0.
    JSON.Number s
      | isMultipleOfPowerOfTen 0 s -> case checkBounds (fromInteger <$> bounds) s of
          Left _ -> False
          Right _ -> case mm of
            Nothing -> True
            Just m ->
              -- aeson's instance for 'Integer' refuses a number with an
              -- exponent above 1024, so that it doesn't build a huge number.
              case JSON.parse JSON.parseJSON (JSON.Number s) of
                JSON.Error _ -> False
                JSON.Success i -> either (const False) (const True) (checkMultipleOf (Just m) (i :: Integer))
    _ -> False
  NumberSchema bounds e -> pure $ case value of
    JSON.Number s -> case checkBounds bounds s >>= checkMinimumExponent e of
      Left _ -> False
      Right _ -> True
    _ -> False
  ArraySchema ab as -> case value of
    JSON.Array v -> case checkArrayBounds ab v of
      Left _ -> pure False
      Right _ -> and <$> mapM (`validateValue` as) v
    _ -> pure False
  MapSchema vs -> case value of
    JSON.Object hm -> and <$> mapM (`validateValue` vs) hm
    _ -> pure False
  ObjectSchema os -> case value of
    JSON.Object obj -> validateObject obj os
    _ -> pure False
  ValueSchema v -> pure $ v == value
  AnyOfSchema ss -> or <$> mapM (validateValue value) ss
  OneOfSchema ss -> (== 1) . length . NE.filter id <$> mapM (validateValue value) ss
  CommentSchema _ s -> validateValue value s
  -- These are annotations: they don't restrict which values are valid.
  TitleSchema _ s -> validateValue value s
  ExampleSchema _ s -> validateValue value s
  RefSchema name -> do
    mSchema <- gets (M.lookup name)
    case mSchema of
      Nothing -> pure False -- Referred to a schema that's not defined, we have no choice but to reject the value.
      Just s -> validateValue value s
  WithDefSchema defs s -> do
    modify (M.union defs)
    validateValue value s

validateObject :: JSON.Object -> ObjectSchema -> State (Map Text JSONSchema) Bool
validateObject obj = \case
  ObjectAnySchema -> pure True
  ObjectKeySchema key kr ks _ -> case Compat.lookupKey (Compat.toKey key) obj of
    Nothing -> case kr of
      Required -> pure False
      Optional _ -> pure True
    Just value' -> validateValue value' ks
  ObjectAllOfSchema ne -> and <$> mapM (validateObject obj) ne
  ObjectAnyOfSchema ne -> or <$> mapM (validateObject obj) ne
  ObjectOneOfSchema ne -> (== 1) . length . NE.filter id <$> mapM (validateObject obj) ne
