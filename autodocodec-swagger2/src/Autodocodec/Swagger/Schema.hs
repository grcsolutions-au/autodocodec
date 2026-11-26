{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Autodocodec.Swagger.Schema where

import Autodocodec
import Control.Applicative ((<|>))
import Control.Monad
import qualified Data.Aeson as Aeson
import qualified Data.HashMap.Strict.InsOrd as InsOrdHashMap
import Data.List
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Proxy
import Data.Scientific
import Data.Set (Set)
import qualified Data.Set as S
import Data.Swagger as Swagger
import Data.Swagger.Declare as Swagger
import Data.Text (Text)

-- | Use a type's 'codec' to implement 'declareNamedSchema'.
declareNamedSchemaViaCodec :: (HasCodec value) => Proxy value -> Declare (Definitions Schema) NamedSchema
declareNamedSchemaViaCodec proxy = declareNamedSchemaVia codec proxy

-- | Use a given 'codec' to implement 'declareNamedSchema'.
--
-- Every named schema of the codec is declared, once, including the codec's
-- own if it has a name, and every use of a named schema is a @$ref@ to it,
-- apart from a choice of a union: see 'inlineSchema'.
--
-- Swagger 2 has no 'not', so a codec that decodes no value is documented as
-- any value, with why as its description: see 'documentCodec'.  This is
-- looser than the codec.
declareNamedSchemaVia :: JSONCodec value -> Proxy value -> Declare (Definitions Schema) NamedSchema
declareNamedSchemaVia c' Proxy = case documentCodec c' of
  Right documentation -> declareDocumentation documentation
  Left e -> pure $ NamedSchema Nothing mempty {_schemaDescription = Just (renderDocError e)}

-- | Declare the named schemas of the documentation of a codec, and return
-- the codec's own: see 'declareNamedSchemaVia'.
declareDocumentation :: Documentation DocValue -> Declare (Definitions Schema) NamedSchema
declareDocumentation Documentation {..} = do
  defs <- M.traverseWithKey (inlineSchema . S.singleton) docDefinitions
  declare $ InsOrdHashMap.fromList [(n, d) | (SchemaName n, d) <- M.toList defs]
  case docRoot of
    DocReference sn@(SchemaName n) -> pure $ NamedSchema (Just n) (M.findWithDefault mempty sn defs)
    _ -> NamedSchema Nothing <$> inlineSchema S.empty docRoot
  where
    -- A part of the codec where it is used: a '$ref' if it is named.
    goRef :: Set SchemaName -> DocValue -> Declare (Definitions Schema) (Referenced Schema)
    goRef inlining = \case
      DocReference (SchemaName n) -> pure (Ref (Reference n))
      -- Swagger 2 has no 'nullable', so a value that may be null is
      -- documented as its other choice.  This is stricter than the codec,
      -- which accepts null.  A '$ref' can't have docs next to it, so only an
      -- inline schema keeps the union's docs.
      DocInline ds (DocUnion _ c1 c2)
        | isBareNull c1 -> fmap (addDocs ds) <$> goRef inlining c2
        | isBareNull c2 -> fmap (addDocs ds) <$> goRef inlining c1
      v -> Inline <$> inlineSchema inlining v

    -- The schema of a part of the codec, with its docs, and with the
    -- definition of a named schema in place of a reference to it.
    --
    -- Swagger 2 has no 'oneOf', so a union is made from the contents of its
    -- choices, and a named choice has to be inlined.  A named schema that is
    -- already being inlined, further out, has no contents here, so that a
    -- union that refers to itself is finite, even through the properties or
    -- items of the schemas around it.
    inlineSchema :: Set SchemaName -> DocValue -> Declare (Definitions Schema) Schema
    inlineSchema inlining = \case
      DocReference sn
        | S.member sn inlining -> pure mempty
        | otherwise -> maybe (pure mempty) (inlineSchema (S.insert sn inlining)) (M.lookup sn docDefinitions)
      DocInline ds shape -> addDocs ds <$> goShape inlining shape

    -- A string, with these length bounds and this format.
    stringSchema :: StringBounds -> Maybe Text -> Declare (Definitions Schema) Schema
    stringSchema sb fmt = do
      s <- declareSchema (Proxy :: Proxy Text)
      pure $
        s
          { _schemaParamSchema =
              (_schemaParamSchema s)
                { _paramSchemaMinLength = fromIntegral <$> boundsLower sb,
                  _paramSchemaMaxLength = fromIntegral <$> boundsUpper sb,
                  _paramSchemaFormat = fmt
                }
          }

    -- The schema of a part of the codec that isn't a reference, without its
    -- docs: see 'inlineSchema'.
    goShape :: Set SchemaName -> DocShape -> Declare (Definitions Schema) Schema
    goShape inlining = \case
      DocPrimitive pt -> case pt of
        PrimitiveTypeNull ->
          pure $
            mempty
              { _schemaParamSchema =
                  mempty
                    { _paramSchemaType = Just SwaggerNull
                    }
              }
        PrimitiveTypeBool -> declareSchema (Proxy :: Proxy Bool)
        PrimitiveTypeString _ bounds -> stringSchema bounds Nothing
        PrimitiveTypeTime tt -> stringSchema emptyBounds (swaggerTimeFormat tt)
        -- Swagger 2 leaves formats open, and "uuid" is the one tools use.
        PrimitiveTypeUUID -> stringSchema emptyBounds (Just "uuid")
        -- Swagger 2 has no 'oneOf', so only the number is documented, without
        -- the values that aren't finite that it may decode: see
        -- 'NumberTypeIEEE754'.  This is stricter than the codec.
        PrimitiveTypeNumber t -> do
          s <- case t of
            NumberTypeIsScientific (ScientificTypeIntegral {}) _ -> declareSchema (Proxy :: Proxy Integer)
            _ -> declareSchema (Proxy :: Proxy Scientific)
          let Bounds {..} = numberTypeScientificBounds t
          pure $
            s
              { _schemaParamSchema =
                  (_schemaParamSchema s)
                    { _paramSchemaMinimum = boundsLower,
                      _paramSchemaMaximum = boundsUpper,
                      _paramSchemaMultipleOf = numberTypeScientificMultipleOf t,
                      _paramSchemaFormat = swaggerNumberFormat t
                    }
              }
      DocMap c -> do
        itemsSchemaRef <- goRef inlining c
        pure $
          mempty
            { _schemaAdditionalProperties = Just $ AdditionalPropertiesSchema itemsSchemaRef,
              _schemaParamSchema =
                mempty
                  { _paramSchemaType = Just SwaggerObject
                  }
            }
      DocAny ->
        pure $
          mempty
            { _schemaAdditionalProperties = Just $ AdditionalPropertiesAllowed True
            }
      DocArray ab c -> do
        itemsSchemaRef <- goRef inlining c
        pure $
          mempty
            { _schemaParamSchema =
                mempty
                  { _paramSchemaType = Just SwaggerArray,
                    _paramSchemaItems = Just $ SwaggerItemsObject itemsSchemaRef,
                    _paramSchemaMinItems = fromIntegral <$> boundsLower ab,
                    _paramSchemaMaxItems = fromIntegral <$> boundsUpper ab
                  }
            }
      DocObjectOf oc -> do
        ss <- goObject inlining oc
        pure $ combineObjectSchemas ss
      DocLiteral jsonVal ->
        pure $
          mempty
            { _schemaParamSchema = mempty {_paramSchemaEnum = Just [jsonVal]}
            }
      DocUnion u c1 c2
        -- A value that may be null is documented as its other choice: see 'goRef'.
        | isBareNull c1 -> inlineSchema inlining c2
        | isBareNull c2 -> inlineSchema inlining c1
        | otherwise -> combineSchemaOr u <$> inlineSchema inlining c1 <*> inlineSchema inlining c2

    goObject :: Set SchemaName -> DocObject -> Declare (Definitions Schema) [Schema]
    goObject inlining = \case
      DocRequiredKey (KeyName key) vs mDoc -> do
        ref <- goRef inlining vs
        pure
          [ mempty
              { _schemaRequired = [key],
                _schemaProperties = [(key, addDocs mDoc <$> ref)],
                _schemaParamSchema = mempty {_paramSchemaType = Just SwaggerObject}
              }
          ]
      DocOptionalKey (KeyName key) mDefault vs mDoc -> do
        ref <- goRef inlining vs
        -- The default is on the field's schema, with its docs.  Swagger 2
        -- ignores anything next to a '$ref', so a field of a named type has
        -- neither.
        let addDefault s = s {_schemaParamSchema = (_schemaParamSchema s) {_paramSchemaDefault = mDefault}}
        pure
          [ mempty
              { _schemaProperties = [(key, addDefault . addDocs mDoc <$> ref)],
                _schemaParamSchema = mempty {_paramSchemaType = Just SwaggerObject}
              }
          ]
      DocObjectPure -> pure []
      DocObjectUnion u oc1 oc2 -> do
        ss1 <- goObject inlining oc1
        ss2 <- goObject inlining oc2
        pure [combineSchemaOr u (combineObjectSchemas ss1) (combineObjectSchemas ss2)]
      DocDiscriminatedUnion pn choices -> do
        -- Swagger 2 has no 'oneOf', so the choices are combined into one
        -- object.  Every choice has the same discriminator property, with the
        -- values of all of them, because combining two objects keeps the
        -- properties of the first.
        let key = unKeyName pn
            discriminatorSchema =
              mempty
                { _schemaRequired = [key],
                  _schemaProperties =
                    [ ( key,
                        Inline
                          mempty
                            { _schemaParamSchema =
                                mempty
                                  { _paramSchemaType = Just SwaggerString,
                                    _paramSchemaEnum = Just (Aeson.String . fst <$> NE.toList choices)
                                  }
                            }
                      )
                    ],
                  _schemaParamSchema = mempty {_paramSchemaType = Just SwaggerObject}
                }
            mkSchema (_, (_, oc)) = combineObjectSchemas . (++ [discriminatorSchema]) <$> goObject inlining oc
        s :| ss <- traverse mkSchema choices
        pure [foldr (combineSchemaOr DisjointUnion) s ss]
      DocObjectAp oc1 oc2 -> do
        ss1 <- goObject inlining oc1
        ss2 <- goObject inlining oc2
        pure $ ss1 ++ ss2
    addDoc :: Text -> Schema -> Schema
    addDoc doc s =
      s
        { _schemaDescription = case _schemaDescription s of
            Nothing -> Just doc
            Just doc' -> Just $ doc <> "\n" <> doc'
        }
    -- Add the docs of a part of a codec to its schema.
    -- A description is added with 'addDoc', as comments always have been, and
    -- a title or example replaces the one the schema has.
    addDocs :: Docs Aeson.Value -> Schema -> Schema
    addDocs (Docs ds mt me) s =
      foldr addDoc (s {_schemaTitle = mt <|> _schemaTitle s, _schemaExample = me <|> _schemaExample s}) ds
    combineObjectSchemas :: [Schema] -> Schema
    combineObjectSchemas = mconcat
    combineSchemaOr :: Union -> Schema -> Schema -> Schema
    combineSchemaOr u s1 s2 =
      let ps1 = _schemaParamSchema s1
          ps2 = _schemaParamSchema s2
          -- Swagger 2 doesn't support sum types so we have to work around that here.
          --
          -- We support a few cases:
          --
          --   * Enum: If both of them have the enum field set
          --   * Two obects: If both of them have the object type set.
          --
          -- If none of these cases match, we just take an overapproximation of
          -- the schema: one which lets any value through.
          overApproximation =
            mempty
              { _schemaAdditionalProperties = case u of
                  PossiblyJointUnion -> Just $ AdditionalPropertiesAllowed True
                  DisjointUnion -> Nothing
              }
       in case (,) <$> _paramSchemaEnum ps1 <*> _paramSchemaEnum ps2 of
            (Just (es1, es2)) ->
              mempty
                { _schemaParamSchema =
                    mempty
                      { _paramSchemaEnum = Just $ es1 ++ es2,
                        _paramSchemaType =
                          case (,) <$> _paramSchemaType ps1 <*> _paramSchemaType ps2 of
                            Just (t1, t2)
                              | t1 == t2 -> Just t1
                              | otherwise -> Nothing
                            Nothing -> Nothing
                      }
                }
            Nothing ->
              case (,) <$> _paramSchemaType ps1 <*> _paramSchemaType ps2 of
                Just (SwaggerObject, SwaggerObject) ->
                  mempty
                    { _schemaRequired = _schemaRequired s1 `intersect` _schemaRequired s2,
                      _schemaProperties = InsOrdHashMap.union (_schemaProperties s1) (_schemaProperties s2),
                      _schemaParamSchema = mempty {_paramSchemaType = Just SwaggerObject}
                    }
                Just (a, b)
                  | a == b -> mempty {_schemaParamSchema = mempty {_paramSchemaType = Just a}}
                  | otherwise -> overApproximation
                _ -> overApproximation

declareSpecificNamedSchemaRef :: Swagger.NamedSchema -> Declare (Definitions Schema) (Referenced NamedSchema)
declareSpecificNamedSchemaRef namedSchema =
  fmap (NamedSchema (_namedSchemaName namedSchema))
    <$> declareSpecificSchemaRef (_namedSchemaName namedSchema) (_namedSchemaSchema namedSchema)

declareSpecificSchemaRef :: Maybe Text -> Swagger.Schema -> Declare (Definitions Schema) (Referenced Schema)
declareSpecificSchemaRef mName s =
  case mName of
    Nothing -> pure $ Inline s
    Just n -> do
      known <- looks (InsOrdHashMap.member n)
      when (not known) $ declare $ InsOrdHashMap.singleton n s
      pure $ Ref (Reference n)

-- | The Swagger 2 format of a string of the time type that a 'TimeType' stands for, if it defines one.
--
-- Swagger 2 defines the same two time
-- formats as OpenAPI 3.0, @date@ and @date-time@, so the time types get the
-- same formats as in autodocodec-openapi3:
--
-- * A UTC date and time is a @date-time@: aeson always writes it with a @Z@
--   offset, and accepts any offset when parsing it.
-- * A date and time, or a time of day, without an offset has no format,
--   because a @date-time@ always has an offset.  The schema's name and
--   example still show what it looks like.
swaggerTimeFormat :: TimeType t -> Maybe Text
swaggerTimeFormat = \case
  TimeTypeDay -> Just "date"
  TimeTypeZonedTime -> Just "date-time"
  TimeTypeUTCTime -> Just "date-time"
  TimeTypeLocalTime -> Nothing
  TimeTypeTimeOfDay -> Nothing

-- | The Swagger 2 format of a number of the type that a 'NumberType' stands for, if it defines one.
--
-- Swagger 2 defines @float@ and @double@, as the swagger2 library uses for
-- 'Float' and 'Double'.
swaggerNumberFormat :: NumberType n -> Maybe Text
swaggerNumberFormat = \case
  NumberTypeIsScientific _ _ -> Nothing
  NumberTypeIEEE754 FloatingTypeDouble _ _ -> Just "double"
  NumberTypeIEEE754 FloatingTypeFloat _ _ -> Just "float"
