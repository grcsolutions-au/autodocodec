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
    schemaChunkLinesVia,
    objectSchemaChunksVia,
  )
where

import Autodocodec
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
schemaChunksVia = unlinesChunks . schemaChunkLinesVia

-- | Like 'schemaChunksVia', as lines of 'Chunk's, so that they can be
-- indented or put after something else on the first line.
schemaChunkLinesVia :: ValueCodec input output -> [[Chunk]]
schemaChunkLinesVia = documentationChunks docValueChunks . documentCodec

-- | Produce potentially-coloured 'Chunk's for a human-readable schema for a given object codec.
objectSchemaChunksVia :: ObjectCodec input output -> [Chunk]
objectSchemaChunksVia = unlinesChunks . documentationChunks docObjectChunks . documentObjectCodec

-- | The documentation of a codec, followed by the definitions of the named
-- schemas it refers to, or nothing, with why, for a codec that decodes
-- nothing.
documentationChunks :: (a -> [[Chunk]]) -> Either DocError (Documentation a) -> [[Chunk]]
documentationChunks render = \case
  Right (Documentation root definitions) ->
    render root ++ concat [defineChunks name (docValueChunks d) | (SchemaName name, d) <- M.toList definitions]
  Left e -> docToLines (renderDocError e) ++ nothingChunks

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
      DocAny -> anyChunks
      DocPrimitive pt -> case pt of
        PrimitiveTypeNull -> nullChunks
        PrimitiveTypeBool -> boolChunks
        PrimitiveTypeString _ bounds -> stringBoundsChunks bounds
        PrimitiveTypeTime tt -> timeTypeChunks tt
        PrimitiveTypeUUID -> [[fore yellow "<string>", " # ", fore green "uuid"]]
        PrimitiveTypeNumber t -> case t of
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
  DocDiscriminatedUnion pn choices -> oneOfChunks $ NE.map docObjectChunks (discriminatedBranches pn choices)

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

nullChunks :: [[Chunk]]
nullChunks = [[fore yellow "null"]]

boolChunks :: [[Chunk]]
boolChunks = [[fore yellow "<boolean>"]]

objectAnyChunks :: [[Chunk]]
objectAnyChunks = [["<object>"]]

-- | A time string, with the kind of time it is.
timeTypeChunks :: TimeType t -> [[Chunk]]
timeTypeChunks t = case t of
  TimeTypeDay -> timeChunks "date"
  TimeTypeLocalTime -> timeChunks "local date-time"
  TimeTypeUTCTime -> timeChunks "UTC date-time"
  TimeTypeTimeOfDay -> timeChunks "time of day"
  TimeTypeZonedTime -> timeChunks "date-time with time zone"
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
