{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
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
    jsonSchemaJSON,
    jsonObjectSchemaJSON,
    JSONSchemaDocument (..),
    DefinitionName (..),
    JSONSchema (..),
    Annotations (..),
    Assertion (..),
    StringFormat (..),
    MultipleOf,
    multipleOf,
    unMultipleOf,
    ObjectSchema (..),
    PropertySchema (..),
    validateAccordingTo,
    validateObjectAccordingTo,
  )
where

import Autodocodec hiding ((.=))
import qualified Autodocodec.Aeson.Compat as Compat
import Control.Applicative ((<|>))
import Control.Monad
import Control.Monad.Reader
import Data.Aeson (FromJSON (..), ToJSON (..), (.!=), (.:), (.:?), (.=))
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.Either (isRight)
import Data.HashMap.Strict.InsOrd (InsOrdHashMap)
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe
import Data.Ratio (denominator)
import Data.Scientific
import Data.Text (Text)
import qualified Data.Text as T
import Data.Validity
import Data.Validity.Aeson ()
import Data.Validity.Containers ()
import Data.Validity.Text ()
import GHC.Generics (Generic)
import qualified Network.URI as URI

-- | A JSON Schema document: a root schema, and the definitions that the
-- references in it, and in them, name.
--
-- It is written in the 2020-12 draft of JSON Schema, with its @$schema@, and
-- with the definitions in @$defs@.
--
-- https://json-schema.org/draft/2020-12/json-schema-core
data JSONSchemaDocument a = JSONSchemaDocument
  { -- | What each 'RefSchema' names
    documentDefinitions :: !(Map DefinitionName JSONSchema),
    -- | The schema of the document itself
    documentRoot :: !a
  }
  deriving (Show, Eq, Generic)

instance (Validity a) => Validity (JSONSchemaDocument a)

-- | The name of a definition in @$defs@.
--
-- Any text is a name: a reference to it is escaped as a JSON Pointer, and
-- then for a URI fragment.
newtype DefinitionName = DefinitionName {unDefinitionName :: Text}
  deriving (Show, Eq, Ord, Generic)

instance Validity DefinitionName

-- | A JSON Schema
--
-- http://json-schema.org/understanding-json-schema/reference/index.html
--
-- Contrary to a 'Codec', values of this type should be finite.
--
-- NOTE: This schema roundtrips to JSON, but it cannot expres everything that a fully-featured json-schema may be able to express.
data JSONSchema = JSONSchema
  { -- | What the schema says about the values, without restricting them
    schemaAnnotations :: !Annotations,
    -- | Which values the schema allows
    schemaAssertion :: !Assertion
  }
  deriving (Show, Eq, Generic)

instance Validity JSONSchema

-- | The annotations of a schema: they don't restrict which values are valid.
--
-- '<>' puts the comments of both together, one per line, and their examples,
-- and keeps the title and the default of the first.
data Annotations = Annotations
  { -- | @$comment@
    annotationComment :: !(Maybe Text),
    -- | @title@
    annotationTitle :: !(Maybe Text),
    -- | @examples@, written only if there are any
    annotationExamples :: ![JSON.Value],
    -- | @default@
    annotationDefault :: !(Maybe JSON.Value)
  }
  deriving (Show, Eq, Generic)

instance Validity Annotations

instance Semigroup Annotations where
  Annotations c1 t1 e1 d1 <> Annotations c2 t2 e2 d2 =
    Annotations (joinComments c1 c2) (t1 <|> t2) (e1 <> e2) (d1 <|> d2)
    where
      joinComments (Just a) (Just b) = Just (a <> "\n" <> b)
      joinComments a b = a <|> b

instance Monoid Annotations where
  mempty = Annotations Nothing Nothing [] Nothing

-- | Which values a schema allows.
data Assertion
  = AnySchema
  | -- | Not the given schema: @{"not": s}@.  @NotSchema@ of an 'AnySchema'
    -- matches no value.
    NotSchema !JSONSchema
  | NullSchema
  | BoolSchema
  | -- | A string, with bounds on its length, and its @format@, if it has one
    StringSchema !StringBounds !(Maybe StringFormat)
  | -- | An integer, with its bounds and the number it must be a multiple of, if any
    IntegerSchema !(Bounds Integer) !(Maybe MultipleOf)
  | -- | A number, with its bounds and the number it must be a multiple of, if any
    NumberSchema !(Bounds Scientific) !(Maybe MultipleOf)
  | ArraySchema !ArrayBounds !JSONSchema
  | MapSchema !JSONSchema
  | ObjectSchema !ObjectSchema
  | ValueSchema !JSON.Value
  | AnyOfSchema !(NonEmpty JSONSchema)
  | OneOfSchema !(NonEmpty JSONSchema)
  | -- | The definition of this name in the 'JSONSchemaDocument'
    RefSchema !DefinitionName
  deriving (Show, Eq, Generic)

instance Validity Assertion where
  validate a =
    mconcat
      [ genericValidate a,
        case a of
          AnyOfSchema cs -> declare "there are 2 of more choices" $ length cs >= 2
          OneOfSchema cs -> declare "there are 2 of more choices" $ length cs >= 2
          _ -> valid
      ]

-- | The @format@ of a string: one that JSON Schema defines, in section 7.3
-- of its 2020-12 validation vocabulary.
--
-- A format is an annotation in 2020-12, unless a validator is told to check
-- it, so 'validateAccordingTo' doesn't check it.
data StringFormat
  = -- | @date@: a full-date of RFC 3339, like @2016-07-22@
    StringFormatDate
  | -- | @date-time@: a date-time of RFC 3339, which has an offset from UTC,
    -- like @2016-07-22T07:40:00+03:00@
    StringFormatDateTime
  | -- | @uuid@: a UUID of RFC 4122, like @550e8400-e29b-41d4-a716-446655440000@
    StringFormatUUID
  deriving (Show, Eq, Enum, Bounded, Generic)

instance Validity StringFormat

-- | The name of a format, as JSON Schema writes it.
stringFormatText :: StringFormat -> Text
stringFormatText = \case
  StringFormatDate -> "date"
  StringFormatDateTime -> "date-time"
  StringFormatUUID -> "uuid"

instance ToJSON StringFormat where
  toJSON = toJSON . stringFormatText

instance FromJSON StringFormat where
  parseJSON = JSON.withText "StringFormat" $ \t ->
    case filter ((== t) . stringFormatText) [minBound .. maxBound] of
      f : _ -> pure f
      [] -> fail $ unwords ["Unsupported format:", show t]

-- | The @multipleOf@ of a number: a positive number.
--
-- Make one with 'multipleOf'.
newtype MultipleOf = MultipleOf Scientific
  deriving (Show, Eq, Ord, Generic)

instance Validity MultipleOf where
  validate (MultipleOf m) = declare "is positive" $ m > 0

-- | A @multipleOf@, if the number is positive.
--
-- >>> multipleOf 0.5
-- Just (MultipleOf 0.5)
-- >>> multipleOf 0
-- Nothing
multipleOf :: Scientific -> Maybe MultipleOf
multipleOf m = if m > 0 then Just (MultipleOf m) else Nothing

-- | The number of a @multipleOf@.
unMultipleOf :: MultipleOf -> Scientific
unMultipleOf (MultipleOf m) = m

instance ToJSON MultipleOf where
  toJSON = toJSON . unMultipleOf

instance FromJSON MultipleOf where
  parseJSON v = do
    m <- parseJSON v
    case multipleOf m of
      Nothing -> fail $ unwords ["The multipleOf must be positive, but got", show m]
      Just mo -> pure mo

-- | The schema of an object.
data ObjectSchema
  = -- | These properties: each must be in the object if it's required, and
    -- must have a value of its schema if it's there.
    ObjectProperties !(InsOrdHashMap Text PropertySchema)
  | ObjectAllOfSchema !(NonEmpty ObjectSchema)
  | ObjectAnyOfSchema !(NonEmpty ObjectSchema)
  | ObjectOneOfSchema !(NonEmpty ObjectSchema)
  | ObjectNotSchema !ObjectSchema
  deriving (Show, Eq, Generic)

instance Validity ObjectSchema where
  validate = \case
    ObjectProperties ps -> delve "properties" (InsOrdHashMap.toList ps)
    ObjectAllOfSchema ne -> delve "allOf" ne
    ObjectAnyOfSchema ne -> delve "anyOf" ne
    ObjectOneOfSchema ne -> delve "oneOf" ne
    ObjectNotSchema s -> delve "not" s

-- | The schema of a property of an object.
data PropertySchema = PropertySchema
  { -- | Whether the property must be in the object
    propertyRequired :: !Bool,
    -- | The schema of its value, with its default value in its annotations
    propertySchema :: !JSONSchema
  }
  deriving (Show, Eq, Generic)

instance Validity PropertySchema

-- | The draft of JSON Schema that documents are written in, as their @$schema@.
schemaDialect :: Text
schemaDialect = "https://json-schema.org/draft/2020-12/schema"

instance ToJSON (JSONSchemaDocument JSONSchema) where
  toJSON = documentToJSON schemaPairs

instance ToJSON (JSONSchemaDocument ObjectSchema) where
  toJSON = documentToJSON objectSchemaPairs

documentToJSON :: (a -> [JSON.Pair]) -> JSONSchemaDocument a -> JSON.Value
documentToJSON rootPairs = JSON.object . documentPairs rootPairs

-- | The keys of a document.
documentPairs :: (a -> [JSON.Pair]) -> JSONSchemaDocument a -> [JSON.Pair]
documentPairs rootPairs (JSONSchemaDocument definitions root) =
  concat
    [ ["$schema" .= schemaDialect],
      [ "$defs" .= JSON.object [Compat.toKey name .= s | (DefinitionName name, s) <- M.toList definitions]
      | not (M.null definitions)
      ],
      rootPairs root
    ]

instance ToJSON JSONSchema where
  toJSON = JSON.object . schemaPairs

schemaPairs :: JSONSchema -> [JSON.Pair]
schemaPairs (JSONSchema annotations assertion) = annotationPairs annotations ++ assertionPairs assertion

annotationPairs :: Annotations -> [JSON.Pair]
annotationPairs Annotations {..} =
  catMaybes
    [ ("$comment" .=) <$> annotationComment,
      ("title" .=) <$> annotationTitle,
      if null annotationExamples then Nothing else Just ("examples" .= annotationExamples),
      ("default" .=) <$> annotationDefault
    ]

assertionPairs :: Assertion -> [JSON.Pair]
assertionPairs = \case
  AnySchema -> []
  NotSchema s -> ["not" .= s]
  NullSchema -> ["type" .= ("null" :: Text)]
  BoolSchema -> ["type" .= ("boolean" :: Text)]
  StringSchema sb mf ->
    catMaybes
      [ Just ("type" .= ("string" :: Text)),
        ("format" .=) <$> mf,
        ("maxLength" .=) <$> boundsUpper sb,
        ("minLength" .=) <$> boundsLower sb
      ]
  IntegerSchema Bounds {..} mm ->
    catMaybes
      [ Just ("type" .= ("integer" :: Text)),
        ("minimum" .=) <$> boundsLower,
        ("maximum" .=) <$> boundsUpper,
        ("multipleOf" .=) <$> mm
      ]
  NumberSchema Bounds {..} mm ->
    catMaybes
      [ Just ("type" .= ("number" :: Text)),
        ("minimum" .=) <$> boundsLower,
        ("maximum" .=) <$> boundsUpper,
        ("multipleOf" .=) <$> mm
      ]
  ArraySchema ab s ->
    catMaybes
      [ Just ("type" .= ("array" :: Text)),
        Just ("items" .= s),
        ("minItems" .=) <$> boundsLower ab,
        ("maxItems" .=) <$> boundsUpper ab
      ]
  ValueSchema v -> ["const" .= v]
  MapSchema s -> ["type" .= ("object" :: Text), "additionalProperties" .= s]
  ObjectSchema os -> objectSchemaPairs os
  AnyOfSchema ss -> ["anyOf" .= ss]
  OneOfSchema ss -> ["oneOf" .= ss]
  RefSchema name -> ["$ref" .= definitionReference name]

instance ToJSON ObjectSchema where
  toJSON = JSON.object . objectSchemaPairs

-- | The keys of an object schema.
--
-- An 'ObjectAllOfSchema' of properties is written as one schema with all of
-- them, unless a name is in more than one of them: then it is an @allOf@.
objectSchemaPairs :: ObjectSchema -> [JSON.Pair]
objectSchemaPairs os =
  ("type" .= ("object" :: Text)) : case os of
    ObjectProperties ps -> propertiesPairs ps
    ObjectAllOfSchema ne -> case mergeProperties ne of
      Just ps -> propertiesPairs ps
      Nothing -> ["allOf" .= ne]
    ObjectAnyOfSchema ne -> ["anyOf" .= ne]
    ObjectOneOfSchema ne -> ["oneOf" .= ne]
    ObjectNotSchema s -> ["not" .= s]

propertiesPairs :: InsOrdHashMap Text PropertySchema -> [JSON.Pair]
propertiesPairs ps =
  concat
    [ [ "properties" .= JSON.object [Compat.toKey k .= propertySchema p | (k, p) <- InsOrdHashMap.toList ps]
      | not (InsOrdHashMap.null ps)
      ],
      ["required" .= required | not (null required)]
    ]
  where
    required = [k | (k, p) <- InsOrdHashMap.toList ps, propertyRequired p]

-- | All the properties of the schemas, if they are all properties, and no
-- name is in more than one of them.
mergeProperties :: NonEmpty ObjectSchema -> Maybe (InsOrdHashMap Text PropertySchema)
mergeProperties = foldM add InsOrdHashMap.empty . NE.toList
  where
    add acc = \case
      ObjectProperties ps
        | any (`InsOrdHashMap.member` acc) (InsOrdHashMap.keys ps) -> Nothing
        | otherwise -> Just (acc <> ps)
      ObjectAllOfSchema ne -> mergeProperties ne >>= add acc . ObjectProperties
      _ -> Nothing

-- | The prefix of a reference to a definition.
defsPrefix :: Text
defsPrefix = "#/$defs/"

-- | The @$ref@ of a definition: its name as a JSON Pointer token, in a URI
-- fragment.
--
-- >>> definitionReference (DefinitionName "a/b~c d")
-- "#/$defs/a~1b~0c%20d"
definitionReference :: DefinitionName -> Text
definitionReference (DefinitionName name) =
  defsPrefix <> T.pack (URI.escapeURIString URI.isUnescapedInURIComponent (concatMap escapeToken (T.unpack name)))
  where
    escapeToken = \case
      '~' -> "~0"
      '/' -> "~1"
      c -> [c]

-- | The name of a definition from its @$ref@, if it is a reference to one.
--
-- >>> parseDefinitionReference "#/$defs/a~1b~0c%20d"
-- Just (DefinitionName {unDefinitionName = "a/b~c d"})
parseDefinitionReference :: Text -> Maybe DefinitionName
parseDefinitionReference ref = do
  escaped <- T.stripPrefix defsPrefix ref
  DefinitionName . T.pack <$> unescapeToken (URI.unEscapeString (T.unpack escaped))
  where
    unescapeToken = \case
      [] -> Just []
      '~' : '0' : rest -> ('~' :) <$> unescapeToken rest
      '~' : '1' : rest -> ('/' :) <$> unescapeToken rest
      '~' : _ -> Nothing
      '/' : _ -> Nothing
      c : rest -> (c :) <$> unescapeToken rest

instance FromJSON (JSONSchemaDocument JSONSchema) where
  parseJSON = parseDocument parseJSON

instance FromJSON (JSONSchemaDocument ObjectSchema) where
  parseJSON = parseDocument parseJSON

-- | Read a document: its @$schema@, if it has one, must be 'schemaDialect'.
parseDocument :: (JSON.Value -> JSON.Parser a) -> JSON.Value -> JSON.Parser (JSONSchemaDocument a)
parseDocument parseRoot = JSON.withObject "JSONSchemaDocument" $ \o -> do
  mDialect <- o .:? "$schema"
  forM_ mDialect $ \dialect ->
    unless (dialect == schemaDialect) $
      fail $
        unwords ["Only", show schemaDialect, "is supported as the $schema, but got", show dialect]
  definitions <- o .:? "$defs" .!= M.empty
  root <- parseRoot (JSON.Object (withoutKeys ["$schema", "$defs"] o))
  pure $ JSONSchemaDocument (M.mapKeysMonotonic DefinitionName definitions) root

-- | The keys of an object.
objectKeys :: JSON.Object -> [Text]
objectKeys = map (Compat.fromKey . fst) . Compat.toList

-- | An object without these keys.
withoutKeys :: [Text] -> JSON.Object -> JSON.Object
withoutKeys ks = Compat.fromList . filter ((`notElem` ks) . Compat.fromKey . fst) . Compat.toList

-- | Fail unless an object has only these keys, and name the others.
onlyKeys :: String -> [Text] -> JSON.Object -> JSON.Parser ()
onlyKeys what allowed o = case filter (`notElem` allowed) (objectKeys o) of
  [] -> pure ()
  others -> fail $ unwords ["Unsupported keys in", what, "schema:", show others]

annotationKeys :: [Text]
annotationKeys = ["$comment", "title", "examples", "default"]

-- | Read a schema: its annotations, and then the other keys must be those of
-- exactly one 'Assertion'.
instance FromJSON JSONSchema where
  parseJSON = JSON.withObject "JSONSchema" $ \o -> do
    annotationComment <- o .:? "$comment"
    annotationTitle <- o .:? "title"
    annotationExamples <- o .:? "examples" .!= []
    let annotationDefault = Compat.lookupKey "default" o
    JSONSchema Annotations {..} <$> parseAssertion (withoutKeys annotationKeys o)

parseAssertion :: JSON.Object -> JSON.Parser Assertion
parseAssertion o = do
  mt <- o .:? "type"
  case mt :: Maybe Text of
    Just "null" -> NullSchema <$ only "a null" []
    Just "boolean" -> BoolSchema <$ only "a boolean" []
    Just "string" -> do
      only "a string" ["minLength", "maxLength", "format"]
      StringSchema <$> (Bounds <$> o .:? "minLength" <*> o .:? "maxLength") <*> o .:? "format"
    Just "integer" -> do
      only "an integer" ["minimum", "maximum", "multipleOf"]
      IntegerSchema <$> (Bounds <$> o .:? "minimum" <*> o .:? "maximum") <*> o .:? "multipleOf"
    Just "number" -> do
      only "a number" ["minimum", "maximum", "multipleOf"]
      NumberSchema <$> (Bounds <$> o .:? "minimum" <*> o .:? "maximum") <*> o .:? "multipleOf"
    Just "array" -> do
      only "an array" ["items", "minItems", "maxItems"]
      ArraySchema
        <$> (Bounds <$> o .:? "minItems" <*> o .:? "maxItems")
        <*> o .:? "items" .!= JSONSchema mempty AnySchema
    Just "object" -> case Compat.lookupKey "additionalProperties" o of
      Just _ -> do
        only "a map" ["additionalProperties"]
        MapSchema <$> o .: "additionalProperties"
      Nothing -> ObjectSchema <$> parseObjectSchema o
    Just t -> fail $ "unknown schema type: " <> show t
    Nothing -> case objectKeys o of
      [] -> pure AnySchema
      ["not"] -> NotSchema <$> o .: "not"
      ["const"] -> pure $ ValueSchema (fromMaybe JSON.Null (Compat.lookupKey "const" o))
      ["anyOf"] -> AnyOfSchema <$> o .: "anyOf"
      ["oneOf"] -> OneOfSchema <$> o .: "oneOf"
      ["$ref"] -> do
        ref <- o .: "$ref"
        case parseDefinitionReference ref of
          Nothing -> fail $ unwords ["Only a reference to a definition in", show defsPrefix, "is supported, but got", show ref]
          Just name -> pure $ RefSchema name
      ks -> fail $ unwords ["Unsupported keys in a schema:", show ks]
  where
    only what allowed = onlyKeys what ("type" : allowed) o

instance FromJSON ObjectSchema where
  parseJSON = JSON.withObject "ObjectSchema" parseObjectSchema

-- | Read an object schema: it has @"type": "object"@, and then the keys of
-- exactly one 'ObjectSchema'.
parseObjectSchema :: JSON.Object -> JSON.Parser ObjectSchema
parseObjectSchema o = do
  t <- o .: "type"
  unless (t == ("object" :: Text)) $ fail $ unwords ["Expected an object schema, but got type", show t]
  case filter (/= "type") (objectKeys o) of
    ["allOf"] -> ObjectAllOfSchema <$> o .: "allOf"
    ["anyOf"] -> ObjectAnyOfSchema <$> o .: "anyOf"
    ["oneOf"] -> ObjectOneOfSchema <$> o .: "oneOf"
    ["not"] -> ObjectNotSchema <$> o .: "not"
    _ -> do
      onlyKeys "an object" ["type", "properties", "required"] o
      properties <- o .:? "properties" .!= InsOrdHashMap.empty
      required <- o .:? "required" .!= []
      case filter (not . (`InsOrdHashMap.member` properties)) required of
        [] -> pure ()
        missing -> fail $ unwords ["Required properties without a schema:", show (missing :: [Text])]
      -- A JSON object has no order, so the required properties go first, in
      -- the order of @required@, which is the order they are written in.
      let ordered =
            [(k, s) | k <- nub required, Just s <- [InsOrdHashMap.lookup k properties]]
              ++ [(k, s) | (k, s) <- InsOrdHashMap.toList properties, k `notElem` required]
      pure $ ObjectProperties $ InsOrdHashMap.fromList [(k, PropertySchema (k `elem` required) s) | (k, s) <- ordered]

jsonSchemaViaCodec :: forall a. (HasCodec a) => Either DocError (JSONSchemaDocument JSONSchema)
jsonSchemaViaCodec = jsonSchemaVia (codec @a)

-- | The JSON Schema of a codec, or why it decodes no value: see
-- 'documentCodec', and 'jsonSchemaJSON' for its JSON either way.
jsonSchemaVia :: ValueCodec input output -> Either DocError (JSONSchemaDocument JSONSchema)
jsonSchemaVia = fmap (documentVia docValueJSONSchema) . documentCodec

jsonObjectSchemaViaCodec :: forall a. (HasObjectCodec a) => Either DocError (JSONSchemaDocument ObjectSchema)
jsonObjectSchemaViaCodec = jsonObjectSchemaVia (objectCodec @a)

-- | The JSON Schema of an object codec, or why it decodes no object: see
-- 'documentObjectCodec', and 'jsonObjectSchemaJSON' for its JSON either way.
jsonObjectSchemaVia :: ObjectCodec input output -> Either DocError (JSONSchemaDocument ObjectSchema)
jsonObjectSchemaVia = fmap (documentVia docObjectJSONSchema) . documentObjectCodec

-- | The JSON of a schema, or of why a codec decodes no value: a document
-- that matches no value, @{"not": {}}@, with the message of the 'DocError'
-- as its @$comment@.
jsonSchemaJSON :: Either DocError (JSONSchemaDocument JSONSchema) -> JSON.Value
jsonSchemaJSON = \case
  Right document -> toJSON document
  Left e -> toJSON $ JSONSchemaDocument M.empty $ JSONSchema mempty {annotationComment = Just (renderDocError e)} (NotSchema (bare AnySchema))

-- | The JSON of an object schema, or of why a codec decodes no object: a
-- document that matches no object,
-- @{"type": "object", "not": {"type": "object"}}@, with the message of the
-- 'DocError' as its @$comment@.  It can't be read back as an object schema,
-- which has no @$comment@ of its own.
jsonObjectSchemaJSON :: Either DocError (JSONSchemaDocument ObjectSchema) -> JSON.Value
jsonObjectSchemaJSON = \case
  Right document -> toJSON document
  Left e ->
    JSON.object $
      ("$comment" .= renderDocError e)
        : documentPairs objectSchemaPairs (JSONSchemaDocument M.empty (ObjectNotSchema (ObjectProperties InsOrdHashMap.empty)))

-- | A document with a schema of the root, and every definition.
documentVia :: (a -> b) -> Documentation a -> JSONSchemaDocument b
documentVia render (Documentation root definitions) =
  JSONSchemaDocument
    (M.mapKeysMonotonic (DefinitionName . unSchemaName) (docValueJSONSchema <$> definitions))
    (render root)

-- | A schema without annotations.
bare :: Assertion -> JSONSchema
bare = JSONSchema mempty

-- | The 'JSONSchema' of the documentation of a value codec.
docValueJSONSchema :: DocValue -> JSONSchema
docValueJSONSchema = \case
  DocInline ds shape ->
    JSONSchema (docsAnnotations ds) $ case shape of
      DocAny -> AnySchema
      DocPrimitive pt -> case pt of
        PrimitiveTypeNull -> NullSchema
        PrimitiveTypeBool -> BoolSchema
        PrimitiveTypeString _ bounds -> StringSchema bounds Nothing
        PrimitiveTypeTime tt -> StringSchema emptyBounds (jsonSchemaTimeFormat tt)
        PrimitiveTypeUUID -> StringSchema emptyBounds (Just StringFormatUUID)
        PrimitiveTypeNumber t -> case t of
          NumberTypeIsScientific st bounds -> case st of
            ScientificTypeIntegral it _ ->
              let toInteger' = withIntegralType it toInteger
               in IntegerSchema
                    (toInteger' <$> effectiveScientificBounds st bounds)
                    (scientificTypeMultipleOf st >>= multipleOf . fromInteger . abs . toInteger')
            ScientificTypeScientific me -> NumberSchema (numberTypeScientificBounds t) (minimumExponentMultipleOf me >>= multipleOf)
          -- The values that aren't finite that it decodes are strings.
          NumberTypeIEEE754 _ o bounds ->
            let number = NumberSchema (numberTypeScientificBounds t) Nothing
             in case ieee754NonFinite o bounds of
                  [] -> number
                  vs -> OneOfSchema (bare number :| map (bare . ValueSchema . JSON.String . nonFiniteText) vs)
      DocArray ab s -> ArraySchema ab (docValueJSONSchema s)
      DocMap s -> MapSchema (docValueJSONSchema s)
      DocObjectOf o -> ObjectSchema (docObjectJSONSchema o)
      DocLiteral value -> ValueSchema value
      DocUnion u v1 v2 ->
        let schemas = docValueJSONSchema <$> (unionBranches u v1 <> unionBranches u v2)
         in case u of
              DisjointUnion -> OneOfSchema schemas
              PossiblyJointUnion -> AnyOfSchema schemas
  DocReference (SchemaName n) -> bare (RefSchema (DefinitionName n))

-- | The format of a string of the time type that a 'TimeType' stands for, if
-- JSON Schema defines one.
--
-- JSON Schema's time formats are those of RFC 3339, whose times have an
-- offset from UTC.
--
-- * A UTC date and time is a @date-time@: aeson always writes it with a @Z@
--   offset, and accepts any offset when parsing it.
-- * A date and time, or a time of day, without an offset has no format: no
--   format that JSON Schema defines describes it.
jsonSchemaTimeFormat :: TimeType t -> Maybe StringFormat
jsonSchemaTimeFormat = \case
  TimeTypeDay -> Just StringFormatDate
  TimeTypeZonedTime -> Just StringFormatDateTime
  TimeTypeUTCTime -> Just StringFormatDateTime
  TimeTypeLocalTime -> Nothing
  TimeTypeTimeOfDay -> Nothing

-- | The annotations of docs: the descriptions, one per line, the title and the example.
docsAnnotations :: Docs JSON.Value -> Annotations
docsAnnotations ds =
  Annotations
    { annotationComment = docsDescription ds,
      annotationTitle = docsTitle ds,
      annotationExamples = maybeToList (docsExample ds),
      annotationDefault = Nothing
    }

-- | The 'ObjectSchema' of the documentation of an object codec.
docObjectJSONSchema :: DocObject -> ObjectSchema
docObjectJSONSchema = \case
  DocRequiredKey k s ds -> propertySchemaOf k True Nothing s ds
  DocOptionalKey k mDefault s ds -> propertySchemaOf k False mDefault s ds
  DocObjectPure -> ObjectProperties InsOrdHashMap.empty
  o@(DocObjectAp {}) -> ObjectAllOfSchema (docObjectJSONSchema <$> objectAllBranches o)
  DocObjectUnion u o1 o2 ->
    let schemas = docObjectJSONSchema <$> (objectUnionBranches u o1 <> objectUnionBranches u o2)
     in case u of
          DisjointUnion -> ObjectOneOfSchema schemas
          PossiblyJointUnion -> ObjectAnyOfSchema schemas
  DocDiscriminatedUnion pn choices -> ObjectOneOfSchema (docObjectJSONSchema <$> discriminatedBranches pn choices)

-- | The schema of one property: the schema of its value, with the docs of
-- the key, and its default value, before the annotations of the value.
propertySchemaOf :: KeyName -> Bool -> Maybe JSON.Value -> DocValue -> Docs JSON.Value -> ObjectSchema
propertySchemaOf (KeyName k) required mDefault s ds =
  let JSONSchema annotations assertion = docValueJSONSchema s
      keyAnnotations = (docsAnnotations ds) {annotationDefault = mDefault}
   in ObjectProperties $
        InsOrdHashMap.singleton k $
          PropertySchema required (JSONSchema (keyAnnotations <> annotations) assertion)

-- | Whether a value is valid according to a document.
validateAccordingTo :: JSON.Value -> JSONSchemaDocument JSONSchema -> Bool
validateAccordingTo value (JSONSchemaDocument definitions root) =
  runReader (validateValue value root) definitions

-- | Whether a value is an object that is valid according to a document.
validateObjectAccordingTo :: JSON.Value -> JSONSchemaDocument ObjectSchema -> Bool
validateObjectAccordingTo value (JSONSchemaDocument definitions root) = case value of
  JSON.Object o -> runReader (validateObject o root) definitions
  _ -> False

-- | The definitions that references name.
type Definitions = Reader (Map DefinitionName JSONSchema)

-- | Whether a value is valid: annotations don't restrict which values are.
validateValue :: JSON.Value -> JSONSchema -> Definitions Bool
validateValue value schema = case schemaAssertion schema of
  AnySchema -> pure True
  NotSchema s -> not <$> validateValue value s
  NullSchema -> pure $ value == JSON.Null
  BoolSchema -> pure $ case value of
    JSON.Bool _ -> True
    _ -> False
  -- The format is an annotation: see 'StringFormat'.
  StringSchema bounds _ -> pure $ case value of
    JSON.String s -> isRight (checkStringBounds bounds s)
    _ -> False
  IntegerSchema bounds mm -> pure $ case value of
    -- An integer is a multiple of 10 ^ 0.
    JSON.Number s ->
      isMultipleOfPowerOfTen 0 s
        && isRight (checkBounds (fromInteger <$> bounds) s)
        && maybe True (`isMultipleOf` s) mm
    _ -> False
  NumberSchema bounds mm -> pure $ case value of
    JSON.Number s -> isRight (checkBounds bounds s) && maybe True (`isMultipleOf` s) mm
    _ -> False
  ArraySchema ab as -> case value of
    JSON.Array v
      | isRight (checkArrayBounds ab v) -> and <$> mapM (`validateValue` as) v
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
  RefSchema name -> do
    mSchema <- asks (M.lookup name)
    case mSchema of
      Nothing -> pure False -- Referred to a schema that's not defined, we have no choice but to reject the value.
      Just s -> validateValue value s

-- | Whether a number is a multiple of a @multipleOf@.
--
-- A power of ten is checked with 'isMultipleOfPowerOfTen', for any number.
-- Any other is checked by dividing, as 'Rational's, only when the exponents
-- of both are between -1024 and 1024, so that they aren't huge.  A number
-- with a bigger or smaller exponent isn't valid.
isMultipleOf :: MultipleOf -> Scientific -> Bool
isMultipleOf (MultipleOf m) s
  | coefficient nm == 1 = isMultipleOfPowerOfTen (base10Exponent nm) s
  | small nm && small ns = denominator (toRational s / toRational m) == 1
  | otherwise = False
  where
    nm = normalize m
    ns = normalize s
    small n = abs (base10Exponent n) <= 1024

validateObject :: JSON.Object -> ObjectSchema -> Definitions Bool
validateObject obj = \case
  ObjectProperties ps -> and <$> mapM validateProperty (InsOrdHashMap.toList ps)
  ObjectAllOfSchema ne -> and <$> mapM (validateObject obj) ne
  ObjectAnyOfSchema ne -> or <$> mapM (validateObject obj) ne
  ObjectOneOfSchema ne -> (== 1) . length . NE.filter id <$> mapM (validateObject obj) ne
  ObjectNotSchema s -> not <$> validateObject obj s
  where
    validateProperty (key, PropertySchema required s) = case Compat.lookupKey (Compat.toKey key) obj of
      Nothing -> pure (not required)
      Just value -> validateValue value s
