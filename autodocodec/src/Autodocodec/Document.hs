{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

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
-- * The parts that decode nothing, like a 'VoidCodec', are left out, and a
--   codec that decodes no value has a 'DocError' instead.
--
-- Choices keep the shape they have in the codec, two at a time, because the
-- generators combine them in different ways.  'unionBranches',
-- 'objectAllBranches' and 'objectUnionBranches' make lists of them.
module Autodocodec.Document
  ( -- * Documentation of a codec
    Documentation (..),
    DocError (..),
    renderDocError,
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
import Control.Monad (mfilter)
import Control.Monad.Except
import Control.Monad.State
import qualified Data.Aeson as JSON
import qualified Data.HashMap.Strict as HM
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map (Map)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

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
  | -- | 'DiscriminatedUnionCodec' with at least one choice that decodes something: the name of the
    -- discriminator property, and for each of its values, in their order, the
    -- name of the object's schema and the object without the discriminator
    -- property.
    --
    -- See 'discriminatedBranch' for the object with it.  The choices that
    -- decode nothing are left out: see 'documentCodec'.
    DocDiscriminatedUnion KeyName (NonEmpty (Discriminator, (SchemaName, DocObject)))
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

-- | Why a codec decodes no value, so it has no 'Documentation': where in the
-- codec the reason is, and what it is.
--
-- See 'renderDocError' for a message about it.
data DocError
  = -- | A 'VoidCodec', with its docs
    DocErrorVoid (Docs JSON.Value)
  | -- | A 'DiscriminatedUnionCodec' with this discriminator property, none of
    -- whose choices decode anything, with why for each of them.  There are
    -- none if it has no choices.
    DocErrorNoChoices KeyName [(Discriminator, DocError)]
  | -- | An 'EitherCodec', neither of whose choices decode anything
    DocErrorBothChoices DocError DocError
  | -- | A required key whose value decodes nothing
    DocErrorRequiredKey KeyName DocError
  | -- | An array that needs at least this many items, of a value that
    -- decodes nothing
    DocErrorItems Word DocError
  | -- | The definition of a named schema, which decodes nothing
    DocErrorInDefinition SchemaName DocError
  deriving (Show)

-- | A message about why a codec decodes no value, with where in the codec
-- the reason is, outermost first.
--
-- >>> :set -XOverloadedStrings
-- >>> putStrLn $ T.unpack $ renderDocError $ DocErrorInDefinition "Pair" $ DocErrorRequiredKey "b" $ DocErrorVoid mempty
-- No value can be decoded:
--   in the schema "Pair":
--     the required key "b":
--       decodes nothing: it is a void codec
renderDocError :: DocError -> Text
renderDocError e = T.intercalate (T.singleton '\n') ("No value can be decoded:" : indented (docErrorLines e))
  where
    indented = map (T.pack "  " <>)
    quoted t = T.pack (show t)
    docErrorLines :: DocError -> [Text]
    docErrorLines = \case
      DocErrorVoid ds ->
        "decodes nothing: it is a void codec" : indented (maybe [] T.lines (docsDescription ds))
      DocErrorNoChoices (KeyName k) choices -> case choices of
        [] -> ["the discriminated union with the discriminator " <> quoted k <> " has no choices"]
        _ ->
          ("none of the choices of the discriminated union with the discriminator " <> quoted k <> " decodes anything:")
            : indented (concat [(quoted value <> ":") : indented (docErrorLines e') | (value, e') <- choices])
      DocErrorBothChoices e1 e2 ->
        "neither of the choices decodes anything:"
          : indented (("the first:" : indented (docErrorLines e1)) ++ ("the second:" : indented (docErrorLines e2)))
      DocErrorRequiredKey (KeyName k) e' -> ("the required key " <> quoted k <> ":") : indented (docErrorLines e')
      DocErrorItems n e' -> ("an array of at least " <> T.pack (show n) <> " items, whose items:") : indented (docErrorLines e')
      DocErrorInDefinition (SchemaName n) e' -> ("in the schema " <> quoted n <> ":") : indented (docErrorLines e')

-- | The documentation of a value codec, or why it decodes no value.
--
-- Parts of the codec that decode nothing, like a 'VoidCodec', are left out,
-- so that the documentation only has what can be decoded:
--
-- * A choice of a union that decodes nothing is left out, so the union is
--   its other choice, with the union's docs.  A reference has no docs of its
--   own, so the union's docs are dropped if the other choice is a reference.
-- * So is a choice of a 'DiscriminatedUnionCodec'.
-- * So is an optional key whose value decodes nothing: decoding only
--   succeeds without it, and a value that has it can't be encoded.
-- * An array of values that decode nothing is the empty array, and a map of
--   them is the empty object.
-- * Anything else with a part that decodes nothing decodes nothing, like an
--   object with a required key whose value decodes nothing.
--
-- So the documentation describes what the codec decodes.  It also describes
-- what the codec encodes, as long as everything that it encodes can be
-- decoded: a value that a 'VoidCodec' would encode can't be made.
--
-- A named schema that refers to itself only decodes nothing if it does
-- without that reference: a reference to it inside it is assumed to decode
-- something.  So the documentation of a schema that decodes nothing because
-- of that reference, like @named "T" (object "T" (requiredField' "t"))@ for
-- a @data T = T T@, describes values that would be infinite.
documentCodec :: ValueCodec input output -> Either DocError (Documentation DocValue)
documentCodec = documentWith valueReferences . goValue

-- | The documentation of an object codec, or why it decodes no object: see
-- 'documentCodec'.
documentObjectCodec :: ObjectCodec input output -> Either DocError (Documentation DocObject)
documentObjectCodec = documentWith objectReferences . goObject

-- | Walk a codec.  A named schema that turns out to decode nothing after a
-- reference to it inside itself was assumed to decode something is known to
-- decode nothing from the start of the next walk, until nothing more is.
--
-- Only the definitions that the documentation refers to are kept: a choice
-- that decodes nothing may have referred to others.
documentWith :: (a -> [SchemaName]) -> Walk a -> Either DocError (Documentation a)
documentWith references walk = go M.empty
  where
    go known =
      let (result, Seen definitions assumed) = runState (runExceptT walk) (Seen (Undefinable <$> known) S.empty)
          undefinable = M.mapMaybe (\case Undefinable e -> Just e; _ -> Nothing) definitions
       in if any (`M.member` undefinable) assumed
            then go undefinable
            else (\root -> Documentation root (reachable (references root) (M.mapMaybe defined definitions))) <$> result
    defined = \case
      Defined d -> Just d
      _ -> Nothing
    reachable roots definitions = M.restrictKeys definitions (reach S.empty roots)
      where
        reach seen = \case
          [] -> seen
          n : ns
            | S.member n seen -> reach seen ns
            | otherwise -> reach (S.insert n seen) (maybe [] valueReferences (M.lookup n definitions) ++ ns)

-- | The named schemas that the documentation of a value refers to.
valueReferences :: DocValue -> [SchemaName]
valueReferences = \case
  DocReference n -> [n]
  DocInline _ shape -> case shape of
    DocNull -> []
    DocAny -> []
    DocBool -> []
    DocString _ -> []
    DocNumber _ -> []
    DocArray _ v -> valueReferences v
    DocMap v -> valueReferences v
    DocObjectOf o -> objectReferences o
    DocLiteral _ -> []
    DocUnion _ v1 v2 -> valueReferences v1 ++ valueReferences v2

-- | The named schemas that the documentation of an object refers to.
objectReferences :: DocObject -> [SchemaName]
objectReferences = \case
  DocRequiredKey _ v _ -> valueReferences v
  DocOptionalKey _ _ v _ -> valueReferences v
  DocObjectPure -> []
  DocObjectAp o1 o2 -> objectReferences o1 ++ objectReferences o2
  DocObjectUnion _ o1 o2 -> objectReferences o1 ++ objectReferences o2
  DocDiscriminatedUnion _ choices -> concatMap (objectReferences . snd . snd) choices

-- | What is known about a named schema while walking a codec.
data Definition
  = -- | Its definition is being walked, so a reference to it is assumed to
    -- decode something.
    Walking
  | Defined DocValue
  | -- | It decodes nothing.
    Undefinable DocError

-- | The named schemas that have been seen, and the ones that a reference to
-- was assumed to decode something while they were being walked.
data Seen = Seen (Map SchemaName Definition) (Set SchemaName)

-- | Walking a codec: its documentation, or why it decodes nothing.
type Walk = ExceptT DocError (State Seen)

-- | Walk part of a codec, without failing if it decodes nothing.
attempt :: Walk a -> Walk (Either DocError a)
attempt = lift . runExceptT

goValue :: ValueCodec input output -> Walk DocValue
goValue c0 = case c0 of
  NullCodec ds _ -> pure $ DocInline (encoded ds) DocNull
  VoidCodec ds -> throwError $ DocErrorVoid (encoded ds)
  BoolCodec ds _ -> pure $ DocInline (encoded ds) DocBool
  StringCodec ds _ t -> pure $ DocInline (encoded ds) (DocString t)
  NumberCodec ds _ t -> pure $ DocInline (encoded ds) (DocNumber (withoutZeroMultiple t))
  ArrayOfCodec ds _ ab c -> do
    items <- attempt (goValue c)
    case items of
      Right v -> pure $ DocInline (encoded ds) (DocArray ab v)
      Left e -> case boundsLower ab of
        Just n | n > 0 -> throwError $ DocErrorItems n e
        -- Only an array without items.
        _ -> pure $ DocInline (encoded ds) (DocLiteral (JSON.Array mempty))
  ObjectOfCodec ds _ oc -> DocInline (encoded ds) . DocObjectOf <$> goObject oc
  HashMapCodec ds _ c -> goMap (encoded ds) c
  MapCodec ds _ c -> goMap (encoded ds) c
  ValueCodec ds -> pure $ DocInline (encoded ds) DocAny
  EqCodec ds value c -> pure $ DocInline (encoded ds) (DocLiteral (toJSONVia c value))
  EitherCodec ud u c1 c2 -> do
    let ds = encoded (unionDocs ud)
    r1 <- attempt (goValue c1)
    r2 <- attempt (goValue c2)
    case (r1, r2) of
      (Right v1, Right v2) -> pure $ DocInline ds (DocUnion u v1 v2)
      (Right v1, Left _) -> pure $ withOuterDocs ds v1
      (Left _, Right v2) -> pure $ withOuterDocs ds v2
      (Left e1, Left e2) -> throwError $ DocErrorBothChoices e1 e2
  BimapCodec _ _ c -> goValue c
  ReferenceCodec name c -> do
    Seen definitions assumed <- lift get
    case M.lookup name definitions of
      Just Walking -> do
        lift $ put $ Seen definitions (S.insert name assumed)
        pure $ DocReference name
      Just (Defined _) -> pure $ DocReference name
      Just (Undefinable e) -> throwError $ DocErrorInDefinition name e
      Nothing -> do
        define name Walking
        r <- attempt (goValue (withoutSameName name c))
        case r of
          Right definition -> do
            define name (Defined definition)
            pure $ DocReference name
          Left e -> do
            define name (Undefinable e)
            throwError $ DocErrorInDefinition name e
  where
    -- The example is a value that this codec encodes.
    encoded = fmap (toJSONVia c0)
    define :: SchemaName -> Definition -> Walk ()
    define name d = lift $ modify $ \(Seen definitions assumed) -> Seen (M.insert name d definitions) assumed

-- | A map: only the empty object if its values decode nothing.
goMap :: Docs JSON.Value -> ValueCodec input output -> Walk DocValue
goMap ds c = do
  r <- attempt (goValue c)
  pure $ DocInline ds $ case r of
    Right v -> DocMap v
    Left _ -> DocLiteral (JSON.Object mempty)

-- | The documentation of a value with the docs of something around it,
-- outermost first.  A reference has no docs of its own, so they are dropped.
withOuterDocs :: Docs JSON.Value -> DocValue -> DocValue
withOuterDocs ds = \case
  DocInline ds' shape -> DocInline (ds <> ds') shape
  v@(DocReference _) -> v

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

goObject :: ObjectCodec input output -> Walk DocObject
goObject = fmap (fromMaybe DocObjectPure) . goKeys

-- | The documentation of an object codec, or 'Nothing' if it has no keys
-- because they are optional keys whose values decode nothing: see
-- 'documentCodec'.
goKeys :: ObjectCodec input output -> Walk (Maybe DocObject)
goKeys = \case
  RequiredKeyCodec k c mdoc -> do
    v <- withExceptT (DocErrorRequiredKey k) (goValue c)
    pure $ Just $ DocRequiredKey k v (toJSONVia c <$> mdoc)
  OptionalKeyCodec k c mdoc -> optionalKey (\v -> DocOptionalKey k Nothing v (toJSONVia c <$> mdoc)) c
  OptionalKeyWithDefaultCodec k c defaultValue mdoc -> defaultKey k c defaultValue mdoc
  OptionalKeyWithOmittedDefaultCodec k c defaultValue mdoc -> defaultKey k c defaultValue mdoc
  BimapCodec _ _ c -> goKeys c
  EitherCodec _ u oc1 oc2 -> do
    r1 <- attempt (goObject oc1)
    r2 <- attempt (goObject oc2)
    case (r1, r2) of
      (Right o1, Right o2) -> pure $ Just $ DocObjectUnion u o1 o2
      (Right o1, Left _) -> pure $ Just o1
      (Left _, Right o2) -> pure $ Just o2
      (Left e1, Left e2) -> throwError $ DocErrorBothChoices e1 e2
  -- The choices are in the order of their discriminator values, so that
  -- documentation doesn't depend on the order of a 'HashMap'.
  DiscriminatedUnionCodec pn _ m -> do
    choices <- traverse (\(value, (schemaName, oc)) -> (,) value . fmap ((,) schemaName) <$> attempt (goObject oc)) (sortOn fst (HM.toList m))
    case NE.nonEmpty [(value, choice) | (value, Right choice) <- choices] of
      Just ne -> pure $ Just $ DocDiscriminatedUnion pn ne
      Nothing -> throwError $ DocErrorNoChoices pn [(value, e) | (value, Left e) <- choices]
  PureCodec _ -> pure $ Just DocObjectPure
  ApCodec oc1 oc2 -> do
    o1 <- goKeys oc1
    o2 <- goKeys oc2
    pure $ case (o1, o2) of
      (Just k1, Just k2) -> Just $ DocObjectAp k1 k2
      (Just k1, Nothing) -> Just k1
      (Nothing, Just k2) -> Just k2
      (Nothing, Nothing) -> Nothing
  where
    -- An optional key is left out if its value decodes nothing.
    optionalKey :: (DocValue -> DocObject) -> ValueCodec input output -> Walk (Maybe DocObject)
    optionalKey key c = either (const Nothing) (Just . key) <$> attempt (goValue c)
    -- An optional key with a default value.  Whether the default is omitted
    -- when encoding doesn't change what the key accepts, so both kinds of key
    -- have the same documentation.
    defaultKey :: KeyName -> ValueCodec value value -> value -> Docs value -> Walk (Maybe DocObject)
    defaultKey k c defaultValue mdoc =
      optionalKey (\v -> DocOptionalKey k (Just (toJSONVia c defaultValue)) v (toJSONVia c <$> mdoc)) c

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
-- A 'DocDiscriminatedUnion' is a 'DisjointUnion' of its 'discriminatedBranches'.
objectUnionBranches :: Union -> DocObject -> NonEmpty DocObject
objectUnionBranches u o = case o of
  DocObjectUnion u' o1 o2 | u' == u -> objectUnionBranches u o1 <> objectUnionBranches u o2
  DocDiscriminatedUnion pn choices
    | u == DisjointUnion -> discriminatedBranches pn choices
  _ -> o :| []

-- | One choice of a 'DocDiscriminatedUnion', with its discriminator property:
-- the property name, and its value.
--
-- This is the object followed by a required key with exactly that value.
discriminatedBranch :: KeyName -> Discriminator -> DocObject -> DocObject
discriminatedBranch pn value o =
  DocObjectAp o $ DocRequiredKey pn (DocInline mempty (DocLiteral (JSON.String value))) mempty

-- | The choices of a 'DocDiscriminatedUnion', with their discriminator properties: see 'discriminatedBranch'.
discriminatedBranches :: KeyName -> NonEmpty (Discriminator, (SchemaName, DocObject)) -> NonEmpty DocObject
discriminatedBranches pn = NE.map (\(value, (_, o)) -> discriminatedBranch pn value o)

-- | A 'NumberType' without a @multipleOf@ of @0@, which 'checkMultipleOf'
-- doesn't check, so that it isn't documented.
withoutZeroMultiple :: NumberType n -> NumberType n
withoutZeroMultiple = \case
  NumberTypeIsScientific (ScientificTypeIntegral t mm) bounds ->
    NumberTypeIsScientific (ScientificTypeIntegral t (withIntegralType t (mfilter (/= 0) mm))) bounds
  t@(NumberTypeIsScientific (ScientificTypeScientific _) _) -> t
  t@NumberTypeIEEE754 {} -> t
