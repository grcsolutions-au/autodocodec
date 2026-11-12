{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- | The documentation of a codec, for the interpreters that document it.
--
-- 'documentCodec' turns a codec into 'Documentation': a finite tree with only
-- the parts of the codec that its documentation can depend on, and the
-- definitions of the named schemas it refers to.  Every
-- schema generator, like JSON Schema, OpenAPI or the human-readable YAML
-- schema, renders this tree instead of walking the codec itself:
--
-- * Mapping a codec, with 'BimapCodec', doesn't change its documentation, so
--   it isn't in the tree.
-- * The 'Docs' of each part are on the part, in a 'DocInline', with the
--   example encoded by the codec it is on.
-- * A named codec, 'ReferenceCodec', is a 'DocReference' in the tree, and its
--   definition is in 'docDefinitions', so that the documentation of a
--   recursive codec is finite.
-- * Default values and literal values are encoded as JSON.
--
-- Choices keep the shape they have in the codec, two at a time, because the
-- generators combine them in different ways.  'unionBranches',
-- 'objectAllBranches' and 'objectUnionBranches' make lists of them.
module Autodocodec.Document
  ( -- * Documentation of a codec
    Documentation (..),
    DocValue (..),
    DocShape (..),
    DocObject (..),
    documentCodec,
    documentObjectCodec,

    -- * Helpers for generators
    codecDocs,
    isBareNull,
    unionBranches,
    objectAllBranches,
    objectUnionBranches,
    discriminatedBranch,
    discriminatedBranches,
  )
where

import Autodocodec.Aeson.Encode (toJSONVia)
import Autodocodec.Codec
import Control.Monad (mfilter, unless)
import Control.Monad.State
import qualified Data.Aeson as JSON
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HM
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map (Map)
import qualified Data.Map as M

-- | The documentation of a value codec: a reference to a named schema, or
-- any other part of a codec, with its docs.
data DocValue
  = -- | 'ReferenceCodec': the schema of this name, which is in 'docDefinitions'.
    --
    -- It has no docs of its own: docs around a reference are on what it names.
    DocReference SchemaName
  | -- | Any other codec, with its 'Docs'
    DocInline (Docs JSON.Value) DocShape
  deriving (Show)

-- | The documentation of a value codec that isn't a reference, without its
-- docs: see 'DocInline'.
data DocShape
  = -- | 'NullCodec'
    DocNull
  | -- | 'VoidCodec': no value
    DocVoid
  | -- | 'ValueCodec': any value
    DocAny
  | -- | 'BoolCodec'
    DocBool
  | -- | 'StringCodec'
    forall s. DocString (StringType s)
  | -- | 'NumberCodec', with its own bounds in its 'NumberType'.
    --
    -- See 'numberTypeScientificBounds' for its bounds with the range of its
    -- type.  A @multipleOf@ of @0@, which 'checkMultipleOf'
    -- doesn't check, is 'Nothing'.
    forall n. DocNumber (NumberType n)
  | -- | 'ArrayOfCodec', with its items
    DocArray ArrayBounds DocValue
  | -- | 'HashMapCodec' and 'MapCodec', with their values
    DocMap DocValue
  | -- | 'ObjectOfCodec'
    DocObjectOf DocObject
  | -- | 'EqCodec': exactly this value
    DocLiteral JSON.Value
  | -- | 'EitherCodec': one of these two.
    --
    -- See 'unionBranches' for all the choices of nested ones.
    DocUnion Union DocValue DocValue

-- | Shown as the derived instance would be.  It can't be derived, because
-- 'DocString' and 'DocNumber' hide their types.
instance Show DocShape where
  showsPrec d = \case
    DocNull -> con "DocNull" []
    DocVoid -> con "DocVoid" []
    DocAny -> con "DocAny" []
    DocBool -> con "DocBool" []
    DocString t -> con "DocString" [arg t]
    DocNumber t -> con "DocNumber" [arg t]
    DocArray ab v -> con "DocArray" [arg ab, arg v]
    DocMap v -> con "DocMap" [arg v]
    DocObjectOf o -> con "DocObjectOf" [arg o]
    DocLiteral v -> con "DocLiteral" [arg v]
    DocUnion u v1 v2 -> con "DocUnion" [arg u, arg v1, arg v2]
    where
      -- A constructor applied to its shown arguments.
      con :: String -> [ShowS] -> ShowS
      con name [] = showString name
      con name args = showParen (d > 10) $ showString name . foldr (\a rest -> showChar ' ' . a . rest) id args
      arg :: (Show a) => a -> ShowS
      arg = showsPrec 11

-- | The documentation of an object codec.
data DocObject
  = -- | A required key, with its docs
    DocRequiredKey KeyName DocValue (Docs JSON.Value)
  | -- | An optional key, with its default value if it has one, and its docs
    DocOptionalKey KeyName (Maybe JSON.Value) DocValue (Docs JSON.Value)
  | -- | 'PureCodec': no keys
    DocObjectPure
  | -- | 'ApCodec': the keys of both.
    --
    -- See 'objectAllBranches' for all the parts of nested ones.
    DocObjectAp DocObject DocObject
  | -- | 'EitherCodec': one of these two.
    --
    -- See 'objectUnionBranches' for all the choices of nested ones.
    DocObjectUnion Union DocObject DocObject
  | -- | 'DiscriminatedUnionCodec': the name of the discriminator property, and
    -- for each of its values, the name of the object's schema and the object
    -- without the discriminator property.
    --
    -- See 'discriminatedBranch' for the object with it.
    DocDiscriminatedUnion KeyName (HashMap Discriminator (SchemaName, DocObject))
  deriving (Show)

-- | The documentation of a codec, with the definitions of the named schemas
-- that it refers to.
data Documentation a = Documentation
  { -- | The documentation of the codec itself
    docRoot :: a,
    -- | What each 'DocReference' names
    docDefinitions :: Map SchemaName DocValue
  }
  deriving (Show)

-- | The documentation of a value codec.
documentCodec :: ValueCodec input output -> Documentation DocValue
documentCodec = documentWith . goValue

-- | The documentation of an object codec.
documentObjectCodec :: ObjectCodec input output -> Documentation DocObject
documentObjectCodec = documentWith . goObject

documentWith :: Seen a -> Documentation a
documentWith walk =
  let (root, definitions) = runState walk M.empty
   in Documentation root (M.mapMaybe id definitions)

-- | The definitions of the named schemas that have been seen.
--
-- A definition is 'Nothing' while it's being made, so that a codec that
-- refers to itself refers to its name instead of being walked again.
type Seen = State (Map SchemaName (Maybe DocValue))

goValue :: ValueCodec input output -> Seen DocValue
goValue c0 = case c0 of
  NullCodec ds _ -> pure $ DocInline (encoded ds) DocNull
  VoidCodec ds -> pure $ DocInline (encoded ds) DocVoid
  BoolCodec ds _ -> pure $ DocInline (encoded ds) DocBool
  StringCodec ds _ t -> pure $ DocInline (encoded ds) (DocString t)
  NumberCodec ds _ t -> pure $ DocInline (encoded ds) (DocNumber (withoutZeroMultiple t))
  ArrayOfCodec ds _ ab c -> DocInline (encoded ds) . DocArray ab <$> goValue c
  ObjectOfCodec ds _ oc -> DocInline (encoded ds) . DocObjectOf <$> goObject oc
  HashMapCodec ds _ c -> DocInline (encoded ds) . DocMap <$> goValue c
  MapCodec ds _ c -> DocInline (encoded ds) . DocMap <$> goValue c
  ValueCodec ds -> pure $ DocInline (encoded ds) DocAny
  EqCodec ds value c -> pure $ DocInline (encoded ds) (DocLiteral (toJSONVia c value))
  EitherCodec ud u c1 c2 -> DocInline (encoded (unionDocs ud)) <$> (DocUnion u <$> goValue c1 <*> goValue c2)
  BimapCodec _ _ c -> goValue c
  ReferenceCodec name c -> do
    seen <- gets (M.member name)
    unless seen $ do
      modify (M.insert name Nothing)
      definition <- goValue (withoutSameName name c)
      modify (M.insert name (Just definition))
    pure $ DocReference name
  where
    -- The example is a value that this codec encodes.
    encoded = fmap (toJSONVia c0)

-- | The docs on the outside of a codec, with the example encoded by the codec.
--
-- They are 'mempty' for a mapping or a reference, which have no docs of their own.
codecDocs :: ValueCodec input output -> Docs JSON.Value
codecDocs c =
  toJSONVia c <$> case c of
    NullCodec ds _ -> ds
    VoidCodec ds -> ds
    BoolCodec ds _ -> ds
    StringCodec ds _ _ -> ds
    NumberCodec ds _ _ -> ds
    ArrayOfCodec ds _ _ _ -> ds
    ObjectOfCodec ds _ _ -> ds
    HashMapCodec ds _ _ -> ds
    MapCodec ds _ _ -> ds
    ValueCodec ds -> ds
    EqCodec ds _ _ -> ds
    EitherCodec ud _ _ _ -> unionDocs ud
    BimapCodec {} -> mempty
    ReferenceCodec {} -> mempty

-- | A codec without a 'ReferenceCodec' of the given name directly inside it.
--
-- @named "X" (object "X" ...)@ names the same schema twice, so it is one
-- definition, not a definition that refers to itself.
withoutSameName :: SchemaName -> ValueCodec input output -> ValueCodec input output
withoutSameName name = \case
  BimapCodec f g c -> BimapCodec f g (withoutSameName name c)
  ReferenceCodec name' c | name' == name -> withoutSameName name c
  c -> c

goObject :: ObjectCodec input output -> Seen DocObject
goObject = \case
  RequiredKeyCodec k c mdoc -> do
    v <- goValue c
    pure $ DocRequiredKey k v (toJSONVia c <$> mdoc)
  OptionalKeyCodec k c mdoc -> do
    v <- goValue c
    pure $ DocOptionalKey k Nothing v (toJSONVia c <$> mdoc)
  OptionalKeyWithDefaultCodec k c defaultValue mdoc -> goDefaultKey k c defaultValue mdoc
  OptionalKeyWithOmittedDefaultCodec k c defaultValue mdoc -> goDefaultKey k c defaultValue mdoc
  BimapCodec _ _ c -> goObject c
  EitherCodec _ u oc1 oc2 -> DocObjectUnion u <$> goObject oc1 <*> goObject oc2
  DiscriminatedUnionCodec pn _ m ->
    DocDiscriminatedUnion pn <$> traverse (\(schemaName, oc) -> (,) schemaName <$> goObject oc) m
  PureCodec _ -> pure DocObjectPure
  ApCodec oc1 oc2 -> DocObjectAp <$> goObject oc1 <*> goObject oc2

-- | An optional key with a default value.  Whether the default is omitted
-- when encoding doesn't change what the key accepts, so both kinds of key
-- have the same documentation.
goDefaultKey :: KeyName -> ValueCodec value value -> value -> Docs value -> Seen DocObject
goDefaultKey k c defaultValue mdoc = do
  v <- goValue c
  pure $ DocOptionalKey k (Just (toJSONVia c defaultValue)) v (toJSONVia c <$> mdoc)

-- | Whether a value is @null@, with no docs, as in 'maybeCodec'.
isBareNull :: DocValue -> Bool
isBareNull = \case
  DocInline ds DocNull -> nullDocs ds
  _ -> False

-- | The choices of a value, if it is a 'DocUnion' of the given 'Union' with no
-- docs, with the choices of the ones inside it.  Otherwise, the value itself.
unionBranches :: Union -> DocValue -> NonEmpty DocValue
unionBranches u v = case v of
  DocInline ds (DocUnion u' v1 v2) | nullDocs ds, u' == u -> unionBranches u v1 <> unionBranches u v2
  _ -> v :| []

-- | The parts of an object, if it is a 'DocObjectAp', with the parts of the ones inside it.
objectAllBranches :: DocObject -> NonEmpty DocObject
objectAllBranches = \case
  DocObjectAp o1 o2 -> objectAllBranches o1 <> objectAllBranches o2
  o -> o :| []

-- | The choices of an object, if it is a choice of the given 'Union', with
-- the choices of the ones inside it.  Otherwise, the object itself.
--
-- A 'DocDiscriminatedUnion' with at least one choice is a 'DisjointUnion' of
-- its 'discriminatedBranches'.
objectUnionBranches :: Union -> DocObject -> NonEmpty DocObject
objectUnionBranches u o = case o of
  DocObjectUnion u' o1 o2 | u' == u -> objectUnionBranches u o1 <> objectUnionBranches u o2
  DocDiscriminatedUnion pn m
    | u == DisjointUnion,
      (b : bs) <- discriminatedBranches pn m ->
        b :| bs
  _ -> o :| []

-- | One choice of a 'DocDiscriminatedUnion', with its discriminator property:
-- the property name, and its value.
--
-- This is the object followed by a required key with exactly that value.
discriminatedBranch :: KeyName -> Discriminator -> DocObject -> DocObject
discriminatedBranch pn value o =
  DocObjectAp o $ DocRequiredKey pn (DocInline mempty (DocLiteral (JSON.String value))) mempty

-- | The choices of a 'DocDiscriminatedUnion', with their discriminator properties: see 'discriminatedBranch'.
--
-- They are in the order of their discriminator values, so that documentation
-- doesn't depend on the order of a 'HashMap'.
discriminatedBranches :: KeyName -> HashMap Discriminator (SchemaName, DocObject) -> [DocObject]
discriminatedBranches pn m = [discriminatedBranch pn value o | (value, (_, o)) <- sortOn fst (HM.toList m)]

-- | A 'NumberType' without a @multipleOf@ of @0@, which 'checkMultipleOf'
-- doesn't check, so that it isn't documented.
withoutZeroMultiple :: NumberType n -> NumberType n
withoutZeroMultiple = \case
  NumberTypeIsScientific (ScientificTypeIntegral t mm) bounds ->
    NumberTypeIsScientific (ScientificTypeIntegral t (withIntegralType t (mfilter (/= 0) mm))) bounds
  t@(NumberTypeIsScientific (ScientificTypeScientific _) _) -> t
  t@NumberTypeIEEE754 {} -> t
