{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Autodocodec.OpenAPI.Schema where

import Autodocodec
import Control.Lens (Lens', (&), (.~), (?~), (^.))
import Control.Monad
import qualified Data.Aeson as Aeson
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.OpenApi as OpenAPI
import Data.OpenApi.Declare as OpenAPI
import Data.Proxy
import Data.Scientific
import Data.Text (Text)

-- | Use a type's 'codec' to implement 'declareNamedSchema'.
declareNamedSchemaViaCodec :: (HasCodec value) => Proxy value -> Declare (Definitions Schema) NamedSchema
declareNamedSchemaViaCodec proxy = declareNamedSchemaVia codec proxy

-- | Use a given 'codec' to implement 'declareNamedSchema'.
--
-- Every named schema of the codec is declared, once, including the codec's
-- own if it has a name, and every use of a named schema is a @$ref@ to it.
--
-- A codec that decodes no value has a schema that matches no value, with why
-- as its description: see 'documentCodec'.
declareNamedSchemaVia :: JSONCodec value -> Proxy value -> Declare (Definitions Schema) NamedSchema
declareNamedSchemaVia c' Proxy = case documentCodec c' of
  Right documentation -> declareDocumentation documentation
  -- Nothing matches a schema that everything doesn't match.
  Left e -> pure $ NamedSchema Nothing mempty {_schemaNot = Just (Inline mempty), _schemaDescription = Just (renderDocError e)}

-- | Declare the named schemas of the documentation of a codec, and return
-- the codec's own: see 'declareNamedSchemaVia'.
declareDocumentation :: Documentation DocValue -> Declare (Definitions Schema) NamedSchema
declareDocumentation Documentation {..} = do
  defs <- traverse goSchema docDefinitions
  declare $ InsOrdHashMap.fromList [(n, d) | (SchemaName n, d) <- M.toList defs]
  case docRoot of
    DocReference sn@(SchemaName n) -> pure $ NamedSchema (Just n) (M.findWithDefault mempty sn defs)
    _ -> NamedSchema Nothing <$> goSchema docRoot
  where
    -- The schema of a part of the codec, with its docs.
    goSchema :: DocValue -> Declare (Definitions Schema) Schema
    goSchema = \case
      -- Only a definition that is another name for a named schema.
      DocReference (SchemaName n) -> pure $ wrapRef (Ref (Reference n))
      DocInline ds shape -> addDocs ds <$> goShape shape

    -- A part of the codec where it is used: a '$ref' if it is named.
    goRef :: DocValue -> Declare (Definitions Schema) (Referenced Schema)
    goRef = \case
      DocReference (SchemaName n) -> pure (Ref (Reference n))
      v -> Inline <$> goSchema v

    -- A part of the codec that accepts null as well.  A '$ref' can't be
    -- 'nullable', so it is wrapped: see 'wrapRef'.
    orNull :: DocValue -> Declare (Definitions Schema) Schema
    orNull c = (nullable ?~ True) . wrapRef <$> goRef c

    -- A string, with these length bounds and this format.
    stringSchema :: StringBounds -> Maybe Text -> Declare (Definitions Schema) Schema
    stringSchema sb fmt = do
      s <- declareSchema (Proxy :: Proxy Text)
      pure $
        s
          { _schemaMinLength = fromIntegral <$> boundsLower sb,
            _schemaMaxLength = fromIntegral <$> boundsUpper sb,
            _schemaFormat = fmt
          }

    -- The schema of a part of the codec, without its docs: see 'goSchema'.
    goShape :: DocShape -> Declare (Definitions Schema) Schema
    goShape = \case
      DocPrimitive pt -> case pt of
        PrimitiveTypeNull ->
          pure $
            mempty
              { _schemaType = Just OpenApiNull
              }
        PrimitiveTypeBool -> declareSchema (Proxy :: Proxy Bool)
        PrimitiveTypeString _ bounds -> stringSchema bounds Nothing
        PrimitiveTypeTime tt -> stringSchema emptyBounds (openAPITimeFormat tt)
        -- OpenAPI 3.0 leaves formats open, and "uuid" is the one tools use.
        PrimitiveTypeUUID -> stringSchema emptyBounds (Just "uuid")
        PrimitiveTypeNumber t -> do
          s <- case t of
            NumberTypeIsScientific (ScientificTypeIntegral {}) _ -> declareSchema (Proxy :: Proxy Integer)
            _ -> declareSchema (Proxy :: Proxy Scientific)
          let Bounds {..} = numberTypeScientificBounds t
              nonFinite = case t of
                NumberTypeIsScientific {} -> []
                NumberTypeIEEE754 _ o bounds -> ieee754NonFinite o bounds
          pure . withNonFinite nonFinite $
            s
              { _schemaMinimum = boundsLower,
                _schemaMaximum = boundsUpper,
                _schemaMultipleOf = numberTypeScientificMultipleOf t,
                _schemaFormat = openAPINumberFormat t
              }
      DocArray ab c -> do
        itemsSchemaRef <- goRef c
        pure $
          mempty
            { _schemaItems = Just $ OpenApiItemsObject itemsSchemaRef,
              _schemaType = Just OpenApiArray,
              _schemaMinItems = fromIntegral <$> boundsLower ab,
              _schemaMaxItems = fromIntegral <$> boundsUpper ab
            }
      DocMap c -> do
        itemsSchemaRef <- goRef c
        pure $
          mempty
            { _schemaType = Just OpenApiObject,
              _schemaAdditionalProperties = Just $ AdditionalPropertiesSchema itemsSchemaRef
            }
      DocAny ->
        pure $
          mempty
            { _schemaAdditionalProperties = Just $ AdditionalPropertiesAllowed True
            }
      DocLiteral jsonVal ->
        pure $
          mempty
            { _schemaEnum = Just [jsonVal],
              _schemaType = Just $ case jsonVal of
                Aeson.Object {} -> OpenApiObject
                Aeson.Array {} -> OpenApiArray
                Aeson.String {} -> OpenApiString
                Aeson.Number {} -> OpenApiNumber
                Aeson.Bool {} -> OpenApiBoolean
                Aeson.Null -> OpenApiNull
            }
      DocObjectOf oc -> do
        ss <- goObject oc
        pure $ combineObjectSchemas ss
      DocUnion u c1 c2
        | isBareNull c1 -> orNull c2
        | isBareNull c2 -> orNull c1
        | otherwise -> combineSchemasOr u <$> goRef c1 <*> goRef c2

    -- A number, with the values that aren't finite that it decodes as a
    -- string enum: see 'NumberTypeIEEE754'.
    withNonFinite :: [NonFinite] -> Schema -> Schema
    withNonFinite vs number = case vs of
      [] -> number
      _ ->
        mempty
          { _schemaOneOf =
              Just
                [ Inline number,
                  Inline mempty {_schemaType = Just OpenApiString, _schemaEnum = Just (map (Aeson.String . nonFiniteText) vs)}
                ]
          }

    goObject :: DocObject -> Declare (Definitions Schema) [Schema]
    goObject = \case
      DocRequiredKey (KeyName key) vs mDoc -> do
        ref <- goRef vs
        pure
          [ mempty
              { _schemaRequired = [key],
                _schemaProperties = [(key, addKeyDocs mDoc ref)],
                _schemaType = Just OpenApiObject
              }
          ]
      DocOptionalKey (KeyName key) mDefault vs mDoc -> do
        ref <- goRef vs
        let fieldSchema = case mDefault of
              Nothing -> addKeyDocs mDoc ref
              Just defaultValue ->
                let addDefaultToSchema propertySchema = propertySchema {_schemaDefault = Just defaultValue}
                 in modifyFieldSchema addDefaultToSchema $ addKeyDocs mDoc ref
        pure
          [ mempty
              { _schemaProperties = [(key, fieldSchema)],
                _schemaType = Just OpenApiObject
              }
          ]
      DocObjectPure -> pure []
      DocObjectUnion u oc1 oc2 -> do
        s1s <- goObject oc1
        s2s <- goObject oc2
        pure [combineSchemasOr u (Inline (combineObjectSchemas s1s)) (Inline (combineObjectSchemas s2s))]
      DocDiscriminatedUnion pn choices -> do
        let d =
              Discriminator
                { _discriminatorPropertyName = unKeyName pn,
                  _discriminatorMapping = InsOrdHashMap.fromList [(dName, "#/components/schemas/" <> unSchemaName refName) | (dName, (refName, _)) <- NE.toList choices]
                }
            mkSchema (dName, (refName, oc)) = do
              s <- goObject $ discriminatedBranch pn dName oc
              declareSpecificSchemaRef (Just (unSchemaName refName)) $ combineObjectSchemas s
        ss <- traverse mkSchema (NE.toList choices)
        pure
          [ mempty
              { _schemaDiscriminator = Just d,
                _schemaOneOf = Just ss
              }
          ]
      DocObjectAp oc1 oc2 -> do
        ss1 <- goObject oc1
        ss2 <- goObject oc2
        pure $ ss1 ++ ss2

    addDoc :: Text -> Schema -> Schema
    addDoc doc s =
      s
        { _schemaDescription = case _schemaDescription s of
            Nothing -> Just doc
            Just doc' -> Just $ doc <> "\n" <> doc'
        }

    -- Add a field's own doc to the field's schema.
    --
    -- When the value's type has no name, its schema is inline, and the field's
    -- doc and default go straight onto it.
    --
    -- When the value's type is named, its schema is a '$ref' to a definition
    -- that every use of the type shares.  The field's doc and default are about
    -- this one field, so they can't go in that definition, or every other use of
    -- the type would show them too.  They have to go at the '$ref' instead, but
    -- OpenAPI 3.0 says a Reference Object can't be extended and that anything
    -- next to a '$ref' "SHALL be ignored".  So we use the usual 3.0 workaround
    -- and wrap the '$ref' in a one-element 'allOf', which is a Schema Object and
    -- can carry them:
    --
    -- > "field": { "allOf": [{ "$ref": "#/components/schemas/T" }], "description": "..." }
    --
    -- The simpler @{ "$ref": ..., "description": ... }@ isn't an option here
    -- either way: openapi3's 'Referenced' type has nowhere to put anything next
    -- to a 'Ref'.
    --
    -- This workaround is only needed for OpenAPI 3.0.  In OpenAPI 3.1, Schema
    -- Objects follow JSON Schema 2020-12, where keywords next to a '$ref' apply
    -- (they add to the referenced schema rather than replace it).  If this
    -- interpreter ever targets 3.1, the 'allOf' can be dropped and the doc and
    -- default put directly next to the '$ref'.
    --
    -- A field with no doc stays a plain '$ref', since the wrapper would have
    -- nothing to carry.  Any doc counts, even an empty one, so that a named
    -- type's field is documented the same way as an unnamed type's.
    addKeyDocs :: Docs Aeson.Value -> Referenced Schema -> Referenced Schema
    addKeyDocs ds ref
      | nullDocs ds = ref
      | otherwise = modifyFieldSchema (addDocs ds) ref

    -- Change a field's schema.  An inline schema is changed directly.  A
    -- '$ref' can't be changed, so it's wrapped in a one-element 'allOf', and
    -- that is changed instead.  See 'addKeyDocs' for why.
    modifyFieldSchema :: (Schema -> Schema) -> Referenced Schema -> Referenced Schema
    modifyFieldSchema f = Inline . f . wrapRef

    -- A part of the codec where it is used, as a schema that can have
    -- keywords added to it.  A '$ref' can't, so it's wrapped in a one-element
    -- 'allOf': see 'addKeyDocs' for why.
    wrapRef :: Referenced Schema -> Schema
    wrapRef = \case
      Inline s -> s
      Ref r -> mempty {_schemaAllOf = Just [Ref r]}

    -- Add the docs of a part of a codec to its schema.
    -- A description is added with 'addDoc', as comments always have been, and
    -- a title or example replaces the one the schema has.
    addDocs :: Docs Aeson.Value -> Schema -> Schema
    addDocs (Docs ds mt me) s =
      foldr addDoc (s & maybe id (title ?~) mt & maybe id (example ?~) me) ds

    combineObjectSchemas :: [Schema] -> Schema
    combineObjectSchemas = mconcat

    -- Two choices as one schema.
    --
    -- Two enums of the same type are one enum, and a choice that is a union
    -- of the same kind adds its choices, but only when the choices have
    -- nothing else, like docs or 'nullable', that combining them would drop.
    -- A '$ref' has no contents to combine.
    combineSchemasOr :: Union -> Referenced Schema -> Referenced Schema -> Schema
    combineSchemasOr u s1Ref s2Ref =
      let contents = \case
            Inline s -> s
            Ref _ -> mempty
          s1 = contents s1Ref
          s2 = contents s2Ref
          orLens :: Lens' Schema (Maybe [Referenced Schema])
          orLens = case u of
            PossiblyJointUnion -> anyOf
            DisjointUnion -> oneOf
          prototypeOf = \case
            PossiblyJointUnion -> mempty {_schemaAdditionalProperties = Just $ AdditionalPropertiesAllowed True}
            DisjointUnion -> mempty
          prototype = prototypeOf u
          -- The values of an enum that has nothing else.
          bareEnum s = case s ^. enum_ of
            Just es | (s & enum_ .~ Nothing & type_ .~ Nothing) `elem` map prototypeOf [PossiblyJointUnion, DisjointUnion] -> Just es
            _ -> Nothing
          -- The choices of a union of this kind that has nothing else.
          bareChoices s = case s ^. orLens of
            Just ss | (s & orLens .~ Nothing) == prototype -> Just ss
            _ -> Nothing
       in case (bareEnum s1, bareEnum s2) of
            (Just s1enums, Just s2enums)
              | s1 ^. type_ == s2 ^. type_ ->
                  prototype
                    & enum_ ?~ (s1enums ++ s2enums)
                    & type_ .~ s1 ^. type_
            _ -> prototype & orLens ?~ (fromMaybe [s1Ref] (bareChoices s1) ++ fromMaybe [s2Ref] (bareChoices s2))

declareSpecificNamedSchemaRef :: (MonadDeclare (Definitions Schema) m) => OpenAPI.NamedSchema -> m (Referenced Schema)
declareSpecificNamedSchemaRef namedSchema =
  declareSpecificSchemaRef (_namedSchemaName namedSchema) (_namedSchemaSchema namedSchema)

declareSpecificSchemaRef :: (MonadDeclare (Definitions Schema) m) => Maybe Text -> OpenAPI.Schema -> m (Referenced Schema)
declareSpecificSchemaRef mName s =
  case mName of
    Nothing -> pure $ Inline s
    Just n -> do
      known <- looks (InsOrdHashMap.member n)
      when (not known) $ declare $ InsOrdHashMap.singleton n s
      pure $ Ref (Reference n)

-- | The OpenAPI 3.0 format of a string of the time type that a 'TimeType' stands for, if it defines one.
--
-- OpenAPI 3.0 defines two time formats, @date@ and @date-time@, both from
-- RFC 3339.  A @date-time@ always has an offset from UTC.
--
-- * A UTC date and time is a @date-time@: aeson always writes it with a @Z@
--   offset, and accepts any offset when parsing it.
-- * A date and time, or a time of day, without an offset has no format,
--   because no format that OpenAPI 3.0 defines describes it.  The schema's
--   name and example still show what it looks like.
--
-- The openapi3 library gives these last three their own made-up formats, like
-- @yyyy-mm-ddThh:MM:ss@, which tools don't recognise.
openAPITimeFormat :: TimeType t -> Maybe Text
openAPITimeFormat = \case
  TimeTypeDay -> Just "date"
  TimeTypeZonedTime -> Just "date-time"
  TimeTypeUTCTime -> Just "date-time"
  TimeTypeLocalTime -> Nothing
  TimeTypeTimeOfDay -> Nothing

-- | The OpenAPI 3.0 format of a number of the type that a 'NumberType' stands for, if it defines one.
--
-- OpenAPI 3.0 defines @float@ and @double@, as the openapi3 library uses for
-- 'Float' and 'Double'.
openAPINumberFormat :: NumberType n -> Maybe Text
openAPINumberFormat = \case
  NumberTypeIsScientific _ _ -> Nothing
  NumberTypeIEEE754 FloatingTypeDouble _ _ -> Just "double"
  NumberTypeIEEE754 FloatingTypeFloat _ _ -> Just "float"
