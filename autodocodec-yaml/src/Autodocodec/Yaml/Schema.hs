{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.Yaml.Schema
  ( renderColouredSchemaViaCodec,
    renderColouredSchemaVia,
    renderColouredObjectSchemaViaCodec,
    renderColouredObjectSchemaVia,
    renderPlainSchemaViaCodec,
    renderPlainSchemaVia,
    renderPlainObjectSchemaViaCodec,
    renderPlainObjectSchemaVia,
    schemaChunksViaCodec,
    objectSchemaChunksViaCodec,
    schemaChunksVia,
    objectSchemaChunksVia,
    jsonSchemaChunks,
    jsonObjectSchemaChunks,
    jsonSchemaChunkLines,
    jsonObjectSchemaChunkLines,
  )
where

import Autodocodec
import Autodocodec.Schema
import Data.Bits (finiteBitSize)
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as M
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.Yaml as Yaml
import Text.Colour

-- | Render a human-readable schema for a type's 'codec', in colour.
renderColouredSchemaViaCodec :: forall a. (HasCodec a) => Text
renderColouredSchemaViaCodec = renderColouredSchemaVia (codec @a)

-- | Render a human-readable schema for a type's 'objectCodec', in colour.
renderColouredObjectSchemaViaCodec :: forall a. (HasObjectCodec a) => Text
renderColouredObjectSchemaViaCodec = renderColouredObjectSchemaVia (objectCodec @a)

-- | Render a human-readable schema for a given codec, in colour.
renderColouredSchemaVia :: ValueCodec input output -> Text
renderColouredSchemaVia = renderChunksText With24BitColours . schemaChunksVia

-- | Render a human-readable schema for a given object codec, in colour.
renderColouredObjectSchemaVia :: ObjectCodec input output -> Text
renderColouredObjectSchemaVia = renderChunksText With24BitColours . objectSchemaChunksVia

-- | Render a human-readable schema for a type's 'codec', without colour.
renderPlainSchemaViaCodec :: forall a. (HasCodec a) => Text
renderPlainSchemaViaCodec = renderPlainSchemaVia (codec @a)

-- | Render a human-readable schema for a type's 'objectCodec', without colour.
renderPlainObjectSchemaViaCodec :: forall a. (HasObjectCodec a) => Text
renderPlainObjectSchemaViaCodec = renderPlainObjectSchemaVia (objectCodec @a)

-- | Render a human-readable schema for a given codec, without colour.
renderPlainSchemaVia :: ValueCodec input output -> Text
renderPlainSchemaVia = renderChunksText WithoutColours . schemaChunksVia

-- | Render a human-readable schema for a given object codec, without colour.
renderPlainObjectSchemaVia :: ObjectCodec input output -> Text
renderPlainObjectSchemaVia = renderChunksText WithoutColours . objectSchemaChunksVia

-- | Produce potentially-coloured 'Chunk's for a human-readable schema for a type's 'codec'.
schemaChunksViaCodec :: forall a. (HasCodec a) => [Chunk]
schemaChunksViaCodec = schemaChunksVia (codec @a)

-- | Produce potentially-coloured 'Chunk's for a human-readable schema for a type's 'objectCodec'.
objectSchemaChunksViaCodec :: forall a. (HasObjectCodec a) => [Chunk]
objectSchemaChunksViaCodec = objectSchemaChunksVia (objectCodec @a)

-- | Produce potentially-coloured 'Chunk's for a human-readable schema for a given codec.
schemaChunksVia :: ValueCodec input output -> [Chunk]
schemaChunksVia = unlinesChunks . documentationChunks docValueChunks . documentCodec

-- | Produce potentially-coloured 'Chunk's for a human-readable schema for a given object codec.
objectSchemaChunksVia :: ObjectCodec input output -> [Chunk]
objectSchemaChunksVia = unlinesChunks . documentationChunks docObjectChunks . documentObjectCodec

-- | The documentation of a codec, followed by the definitions of the named
-- schemas it refers to.
documentationChunks :: (a -> [[Chunk]]) -> Documentation a -> [[Chunk]]
documentationChunks render (Documentation root definitions) =
  render root ++ concat [defineChunks name (docValueChunks d) | (SchemaName name, d) <- M.toList definitions]

-- TODO: The functions that render a 'JSONSchema' are only kept because
-- @opt-env-conf@ uses 'jsonSchemaChunkLines': it keeps a 'JSONSchema' for
-- each setting in its docs.  Remove them once it renders from the codec,
-- with 'schemaChunksVia'.
--
-- A 'JSONSchema' has less information than a codec, so these show less:
-- for example, they don't show the size of an integer type.

-- | Render a 'JSONSchema' as 'Chunk's
jsonSchemaChunks :: JSONSchema -> [Chunk]
jsonSchemaChunks = unlinesChunks . jsonSchemaChunkLines

-- | Render an 'ObjectSchema' as 'Chunk's
jsonObjectSchemaChunks :: ObjectSchema -> [Chunk]
jsonObjectSchemaChunks = unlinesChunks . jsonObjectSchemaChunkLines

-- | Render a 'JSONSchema' as lines of 'Chunk's
jsonSchemaChunkLines :: JSONSchema -> [[Chunk]]
jsonSchemaChunkLines = \case
  AnySchema -> anyChunks
  NotSchema s -> notChunks s
  NullSchema -> nullChunks
  BoolSchema -> boolChunks
  StringSchema bounds -> stringBoundsChunks bounds
  IntegerSchema bounds mm -> integerChunks Nothing bounds mm
  NumberSchema _ e -> [fore yellow "<number>" : notesChunks (multipleOfNotes (minimumExponentMultipleOf e))]
  ArraySchema ab s -> arrayChunks ab (jsonSchemaChunkLines s)
  MapSchema s -> mapChunks (jsonSchemaChunkLines s)
  ObjectSchema os -> jsonObjectSchemaChunkLines os
  ValueSchema v -> jsonValueChunks v
  AnyOfSchema ne -> case ne of
    (NullSchema :| [s]) -> orNullChunks (jsonSchemaChunkLines s)
    (s :| [NullSchema]) -> orNullChunks (jsonSchemaChunkLines s)
    _ -> anyOfChunks $ NE.map jsonSchemaChunkLines ne
  OneOfSchema ne -> case ne of
    (NullSchema :| [s]) -> orNullChunks (jsonSchemaChunkLines s)
    (s :| [NullSchema]) -> orNullChunks (jsonSchemaChunkLines s)
    _ -> oneOfChunks $ NE.map jsonSchemaChunkLines ne
  CommentSchema comment s -> docToLines comment ++ jsonSchemaChunkLines s
  TitleSchema t s -> titleChunks t ++ jsonSchemaChunkLines s
  ExampleSchema e s -> exampleChunks e ++ jsonSchemaChunkLines s
  RefSchema name -> referenceChunks name
  WithDefSchema defs s -> jsonSchemaChunkLines s ++ concatMap (uncurry defineChunks . fmap jsonSchemaChunkLines) (M.toList defs)

-- | Render an 'ObjectSchema' as lines of 'Chunk's
jsonObjectSchemaChunkLines :: ObjectSchema -> [[Chunk]]
jsonObjectSchemaChunkLines = \case
  ObjectAnySchema -> objectAnyChunks
  ObjectKeySchema k kr ks mdoc -> case kr of
    Required -> requiredKeyChunks k (jsonSchemaChunkLines ks) (maybe mempty descriptionDocs mdoc)
    Optional mDefault -> optionalKeyChunks k mDefault (jsonSchemaChunkLines ks) (maybe mempty descriptionDocs mdoc)
  ObjectAllOfSchema ne -> concatMap jsonObjectSchemaChunkLines $ NE.toList ne
  ObjectAnyOfSchema ne -> anyOfChunks $ NE.map jsonObjectSchemaChunkLines ne
  ObjectOneOfSchema ne -> oneOfChunks $ NE.map jsonObjectSchemaChunkLines ne

indent :: [[Chunk]] -> [[Chunk]]
indent = map ("  " :)

addInFrontOfFirstInList :: [Chunk] -> [[Chunk]] -> [[Chunk]]
addInFrontOfFirstInList cs = \case
  [] -> [cs] -- Shouldn't happen, but fine if it doesn't
  (l : ls) -> (cs ++ l) : indent ls

-- | A number, with the values that aren't finite that it decodes, as
-- strings: see 'NumberTypeIEEE754'.
nonFiniteChunks :: [NonFinite] -> [[Chunk]] -> [[Chunk]]
nonFiniteChunks vs number = case vs of
  [] -> number
  _ -> unionChunks DisjointUnion (number :| map (jsonValueChunks . Yaml.String . nonFiniteText) vs)

jsonValueChunks :: Yaml.Value -> [[Chunk]]
jsonValueChunks v = map ((: []) . chunk) $ T.lines $ T.strip $ TE.decodeUtf8With TE.lenientDecode (Yaml.encode v)

docToLines :: Text -> [[Chunk]]
docToLines doc = map (\line -> [chunk "# ", chunk line]) (T.lines doc)

choiceChunks :: NonEmpty [[Chunk]] -> [[Chunk]]
choiceChunks = \case
  chunks :| [] -> addInFrontOfFirstInList ["[ "] chunks ++ [["]"]]
  (chunks :| restChunks) ->
    concat $
      addInFrontOfFirstInList ["[ "] chunks
        : map (addInFrontOfFirstInList [", "]) restChunks
        ++ [[["]"]]]

anyOfChunks :: NonEmpty [[Chunk]] -> [[Chunk]]
anyOfChunks = (["# ", fore green "any of"] :) . choiceChunks

oneOfChunks :: NonEmpty [[Chunk]] -> [[Chunk]]
oneOfChunks = (["# ", fore green "one of"] :) . choiceChunks

orNullChunks :: [[Chunk]] -> [[Chunk]]
orNullChunks = (["# ", fore green "or null"] :)

-- | The documentation of a value codec, as lines of 'Chunk's.
docValueChunks :: DocValue -> [[Chunk]]
docValueChunks = \case
  DocInline ds shape -> docsChunks ds ++ shapeChunks shape
  DocReference (SchemaName name) -> referenceChunks name
  where
    shapeChunks = \case
      DocNull -> nullChunks
      DocVoid -> nothingChunks
      DocAny -> anyChunks
      DocBool -> boolChunks
      DocString t -> stringTypeChunks t
      DocNumber t -> case t of
        NumberTypeIsScientific st bounds ->
          withScientificType st $
            let effective = effectiveScientificBounds st bounds
                mSize = scientificTypeSize st
                -- A sized type only shows bounds that are narrower than its range.
                shownBounds = case mSize of
                  Just _ | effective == scientificTypeRange st -> emptyBounds
                  _ -> effective
                kind = case st of
                  ScientificTypeIntegral {} -> "<integer>"
                  ScientificTypeScientific _ -> "<number>"
             in [ fore yellow kind
                    : notesChunks
                      ( [[fore green $ chunk size] | size <- maybeToList mSize]
                          ++ boundsNotes shownBounds
                          ++ multipleOfNotes (scientificTypeMultipleOf st)
                      )
                ]
        NumberTypeIEEE754 ft o bounds ->
          withFloatingType ft $
            nonFiniteChunks
              (ieee754NonFinite o bounds)
              [ fore yellow "<number>"
                  : notesChunks
                    ( [fore green $ chunk (floatingTypeSize ft)]
                        : boundsNotes (unFinite <$> bounds)
                    )
              ]
      DocArray ab s -> arrayChunks ab (docValueChunks s)
      DocMap s -> mapChunks (docValueChunks s)
      DocObjectOf o -> docObjectChunks o
      DocLiteral value -> jsonValueChunks value
      DocUnion u v1 v2 -> case unionBranches u v1 <> unionBranches u v2 of
        (b1 :| [b2])
          | isBareNull b1 -> orNullChunks (docValueChunks b2)
          | isBareNull b2 -> orNullChunks (docValueChunks b1)
        branches -> unionChunks u $ NE.map docValueChunks branches

-- | The documentation of an object codec, as lines of 'Chunk's.
docObjectChunks :: DocObject -> [[Chunk]]
docObjectChunks = \case
  DocRequiredKey (KeyName k) s mdoc -> requiredKeyChunks k (docValueChunks s) mdoc
  DocOptionalKey (KeyName k) mDefault s mdoc -> optionalKeyChunks k mDefault (docValueChunks s) mdoc
  DocObjectPure -> objectAnyChunks
  o@(DocObjectAp {}) -> concatMap docObjectChunks (objectAllBranches o)
  DocObjectUnion u o1 o2 -> unionChunks u $ NE.map docObjectChunks (objectUnionBranches u o1 <> objectUnionBranches u o2)
  DocDiscriminatedUnion pn m -> case NE.nonEmpty (discriminatedBranches pn m) of
    Nothing -> objectAnyChunks
    Just ne -> oneOfChunks $ NE.map docObjectChunks ne

unionChunks :: Union -> NonEmpty [[Chunk]] -> [[Chunk]]
unionChunks = \case
  DisjointUnion -> oneOfChunks
  PossiblyJointUnion -> anyOfChunks

-- | The size of an integer type, if it has one.
integralTypeSize :: IntegralType i -> Maybe Text
integralTypeSize = \case
  IntegralTypeInteger -> Nothing
  IntegralTypeNatural -> Nothing
  IntegralTypeInt -> Just $ signed $ finiteBitSize (0 :: Int)
  IntegralTypeInt8 -> Just $ signed (8 :: Int)
  IntegralTypeInt16 -> Just $ signed (16 :: Int)
  IntegralTypeInt32 -> Just $ signed (32 :: Int)
  IntegralTypeInt64 -> Just $ signed (64 :: Int)
  IntegralTypeWord -> Just $ unsigned $ finiteBitSize (0 :: Word)
  IntegralTypeWord8 -> Just $ unsigned (8 :: Int)
  IntegralTypeWord16 -> Just $ unsigned (16 :: Int)
  IntegralTypeWord32 -> Just $ unsigned (32 :: Int)
  IntegralTypeWord64 -> Just $ unsigned (64 :: Int)
  where
    signed w = T.pack $ show w <> " bit signed integer"
    unsigned w = T.pack $ show w <> " bit unsigned integer"

-- | The size of a number type whose every value is a 'Scientific', if it
-- has one.
scientificTypeSize :: ScientificType n -> Maybe Text
scientificTypeSize = \case
  ScientificTypeIntegral t _ -> integralTypeSize t
  ScientificTypeScientific _ -> Nothing

-- | The size of a floating point type.
floatingTypeSize :: FloatingType f -> Text
floatingTypeSize = \case
  FloatingTypeDouble -> "64 bit floating point number"
  FloatingTypeFloat -> "32 bit floating point number"

anyChunks :: [[Chunk]]
anyChunks = [[fore yellow "<any>"]]

-- | No value.
nothingChunks :: [[Chunk]]
nothingChunks = [[fore yellow "<nothing>"]]

-- | Not the given schema: no value for not any value.
notChunks :: JSONSchema -> [[Chunk]]
notChunks = \case
  AnySchema -> nothingChunks
  s -> ["# ", fore green "not"] : jsonSchemaChunkLines s

nullChunks :: [[Chunk]]
nullChunks = [[fore yellow "null"]]

boolChunks :: [[Chunk]]
boolChunks = [[fore yellow "<boolean>"]]

objectAnyChunks :: [[Chunk]]
objectAnyChunks = [["<object>"]]

-- | A string, with its length bounds, or the kind of time it is.
stringTypeChunks :: StringType s -> [[Chunk]]
stringTypeChunks t = case t of
  StringTypeDay -> timeChunks "date"
  StringTypeLocalTime -> timeChunks "local date-time"
  StringTypeUTCTime -> timeChunks "UTC date-time"
  StringTypeTimeOfDay -> timeChunks "time of day"
  StringTypeZonedTime -> timeChunks "date-time with time zone"
  StringTypePlain _ bounds -> stringBoundsChunks bounds
  where
    timeChunks name = [[fore yellow "<string>", " # ", fore green name]]

stringBoundsChunks :: StringBounds -> [[Chunk]]
stringBoundsChunks sb =
  [ fore yellow "<string>" : case (boundsLower sb, boundsUpper sb) of
      (Nothing, Nothing) -> []
      (Just l, Nothing) ->
        [" # ", fore green $ chunk $ T.pack $ "at least " <> show l <> " characters"]
      (Nothing, Just u) ->
        [" # ", fore green $ chunk $ T.pack $ "at most " <> show u <> " characters"]
      (Just l, Just u) ->
        [ " # ",
          fore green $ chunk $ T.pack $ "between " <> show l <> " and " <> show u <> " characters"
        ]
  ]

-- | An integer, with its size, its bounds and the number it must be a multiple of, if it has them.
integerChunks :: Maybe Text -> Bounds Integer -> Maybe Integer -> [[Chunk]]
integerChunks mSize bounds mm =
  [ fore yellow "<integer>"
      : notesChunks
        ( [[fore green $ chunk size] | size <- maybeToList mSize]
            ++ boundsNotes bounds
            ++ multipleOfNotes mm
        )
  ]

-- | Notes after a value, on the same line, separated by commas.
notesChunks :: [[Chunk]] -> [Chunk]
notesChunks = \case
  [] -> []
  notes -> " # " : intercalate [", "] notes

-- | A note about the bounds of a number, if it has any.
boundsNotes :: (Show a) => Bounds a -> [[Chunk]]
boundsNotes Bounds {..} = case (boundsLower, boundsUpper) of
  (Nothing, Nothing) -> []
  (Just l, Nothing) -> [[number l, " or more"]]
  (Nothing, Just u) -> [[number u, " or less"]]
  (Just l, Just u) -> [["between ", number l, " and ", number u]]
  where
    number :: (Show a) => a -> Chunk
    number = fore green . chunk . T.pack . show

-- | A note that a number must be a multiple of the given one, if there is one.
multipleOfNotes :: (Show a) => Maybe a -> [[Chunk]]
multipleOfNotes = \case
  Nothing -> []
  Just m -> [[fore green $ chunk $ T.pack $ "multiple of " <> show m]]

-- | An array, with a line about how many items it must have, if it is bounded.
arrayChunks :: ArrayBounds -> [[Chunk]] -> [[Chunk]]
arrayChunks ab s = arrayBoundsChunks ++ addInFrontOfFirstInList ["- "] s
  where
    arrayBoundsChunks = case (boundsLower ab, boundsUpper ab) of
      (Nothing, Nothing) -> []
      (Just l, Nothing) -> [["# ", fore green $ chunk $ T.pack $ "at least " <> items l]]
      (Nothing, Just u) -> [["# ", fore green $ chunk $ T.pack $ "at most " <> items u]]
      (Just l, Just u) -> [["# ", fore green $ chunk $ T.pack $ "between " <> show l <> " and " <> items u]]
    items n = show n <> if n == 1 then " item" else " items"

mapChunks :: [[Chunk]] -> [[Chunk]]
mapChunks s = addInFrontOfFirstInList [fore white "<key>", ": "] $ [] : s

-- | The lines for docs: the descriptions, then the title, then the example.
docsChunks :: Docs Yaml.Value -> [[Chunk]]
docsChunks (Docs ds mt me) = concatMap docToLines ds ++ maybe [] titleChunks mt ++ maybe [] exampleChunks me

titleChunks :: Text -> [[Chunk]]
titleChunks t = [[chunk "# title: ", fore green $ chunk t]]

exampleChunks :: Yaml.Value -> [[Chunk]]
exampleChunks e = case jsonValueChunks e of
  [c] -> [chunk "# example: " : map (fore magenta) c]
  cs -> [chunk "# example: "] : map ((chunk "#   " :) . map (fore magenta)) cs

defineChunks :: Text -> [[Chunk]] -> [[Chunk]]
defineChunks name s = [fore cyan $ chunk $ "def: " <> name] : s

referenceChunks :: Text -> [[Chunk]]
referenceChunks name = [[fore cyan $ chunk $ "ref: " <> name]]

requiredKeyChunks :: Text -> [[Chunk]] -> Docs Yaml.Value -> [[Chunk]]
requiredKeyChunks k = keyChunks k (fore red "required") Nothing

optionalKeyChunks :: Text -> Maybe Yaml.Value -> [[Chunk]] -> Docs Yaml.Value -> [[Chunk]]
optionalKeyChunks k = keyChunks k (fore blue "optional")

keyChunks :: Text -> Chunk -> Maybe Yaml.Value -> [[Chunk]] -> Docs Yaml.Value -> [[Chunk]]
keyChunks k requirementComment mDefaultValue keySchemaChunks mdoc =
  let defaultValueLine = case mDefaultValue of
        Nothing -> []
        Just defaultValue ->
          case jsonValueChunks defaultValue of
            [c] -> [chunk "# default: " : map (fore magenta) c]
            cs -> [chunk "# default: "] : map ((chunk "#   " :) . map (fore magenta)) cs
      prefixLines = ["# ", requirementComment] : defaultValueLine ++ docsChunks mdoc
   in addInFrontOfFirstInList [fore white $ chunk k, ": "] (prefixLines ++ keySchemaChunks)
