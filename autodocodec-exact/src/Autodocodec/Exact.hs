{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
-- Because of the Foldable import, instead of CPP.
{-# OPTIONS_GHC -Wno-unused-imports #-}

-- This module is for parsing JSON (or Yaml) values with:
--
-- 1. Nice error messages, and
-- 2. Warnings about unrecognised fields.
--
-- This should be better suited for parsing configuration values than
-- Autodocodec.Aeson.Decode, but it may be slower.
module Autodocodec.Exact
  ( -- * Decoding JSON Values
    parseExactJSONViaCodec,
    parseExactJSONVia,

    -- ** Decoding JSON Objects
    parseExactJSONObjectViaCodec,
    parseExactJSONObjectVia,
    --
    ExactParseError (..),
    ExactParseErrorMessage (..),
    prettyExactParseError,
    ExactParseWarning (..),
    prettyExactParseWarning,
    ExactParseContext (..),
    ExactParseContextPiece (..),
    prettyWrapInContext,
    prettyExactParseContextPiece,
  )
where

import qualified Autodocodec.Aeson.Compat as Compat
import Autodocodec.Class
import Autodocodec.Codec
import Autodocodec.Document (codecDocs)
import Control.Monad
import Control.Monad.Except
import Control.Monad.Reader
import Control.Monad.State
import Control.Monad.Writer
import Data.Aeson as JSON
import Data.Aeson.Encode.Pretty as JSON
import Data.Aeson.Types as JSON
import qualified Data.ByteString.Lazy as LB
import Data.Coerce (coerce)
import Data.Foldable (foldl')
import qualified Data.HashMap.Strict as HashMap
import Data.List (intercalate)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (maybeToList)
import Data.Scientific as Scientific
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as Vector
import Text.Show.Pretty

-- | Implement 'JSON.parseExactJSON' via a type's codec.
parseExactJSONViaCodec :: (HasCodec a) => JSON.Value -> Either ExactParseError (a, [ExactParseWarning])
parseExactJSONViaCodec = parseExactJSONVia codec

-- | Implement 'JSON.parseExactJSON' via a given codec.
parseExactJSONVia :: ValueCodec void a -> JSON.Value -> Either ExactParseError (a, [ExactParseWarning])
parseExactJSONVia c v = runExactParser $ goV v c

parseExactJSONObjectViaCodec :: (HasObjectCodec a) => JSON.Object -> Either ExactParseError (a, [ExactParseWarning])
parseExactJSONObjectViaCodec = parseExactJSONObjectVia objectCodec

parseExactJSONObjectVia :: ObjectCodec void a -> JSON.Object -> Either ExactParseError (a, [ExactParseWarning])
parseExactJSONObjectVia c o = runExactParser $ withUnrecognisedKeys o (goO o c)

exactParseKey :: (FromJSONKey key) => Key -> ExactParser key
exactParseKey key =
  withContext (ExactParseContextPieceKeyParser key) $
    case fromJSONKey of
      FromJSONKeyCoerce -> pure $ coerce (Compat.fromKey key)
      FromJSONKeyText f -> pure $ f $ Compat.fromKey key
      FromJSONKeyTextParser f -> case JSON.parseEither f (Compat.fromKey key) of
        Left err -> exactError $ ExactParseErrorKeyParseError key err
        Right k -> pure k
      -- Is this correct?
      -- I don't understand what this option is for.
      FromJSONKeyValue f -> case JSON.parseEither f (JSON.String (Compat.fromKey key)) of
        Left err -> exactError $ ExactParseErrorKeyParseError key err
        Right k -> pure k

-- We use type-annotations here for readability of type information that is
-- gathered to case-matching on GADTs, they aren't strictly necessary.
goV :: JSON.Value -> Codec JSON.Value void a -> ExactParser a
goV value c0 = withDocs (codecDocs c0) $ goV' value c0

-- | The docs of a codec, as context for the errors inside it.
withDocs :: Docs JSON.Value -> ExactParser a -> ExactParser a
withDocs (Docs ds mt me) =
  foldr
    (.)
    id
    ( map (withContext . ExactParseContextPieceComment) ds
        ++ map (withContext . ExactParseContextPieceTitle) (maybeToList mt)
        ++ map (withContext . ExactParseContextPieceExample) (maybeToList me)
    )

-- | 'goV', without the docs of the codec.
goV' :: JSON.Value -> Codec JSON.Value void a -> ExactParser a
goV' value = \case
  VoidCodec _ -> exactError ExactParseErrorVoid
  PrimitiveCodec _ mname t -> coerce <$> goPrimitive value mname t
  ArrayOfCodec _ mname ab c ->
    withNamed mname $
      case value of
        JSON.Array array -> case checkArrayBounds ab array of
          Left err -> exactError $ ExactParseErrorArrayOutOfBounds ab (Vector.length array) err
          Right _ ->
            coerce
              <$> Vector.imapM
                ( \ix v ->
                    withContext (ExactParseContextPieceArrayIndex ix) $
                      goV v c
                )
                array
        _ -> exactError $ ExactParseErrorTypeMismatch "an array" value
  ObjectOfCodec _ mname oc ->
    withNamed mname $
      case value of
        JSON.Object o ->
          withUnrecognisedKeys o $
            goO o oc
        _ -> exactError $ ExactParseErrorTypeMismatch "an object" value
  HashMapCodec _ mname c ->
    withNamed mname $ case value of
      JSON.Object o ->
        coerce $
          withUnrecognisedKeys o $
            -- TODO warn on duplicate keys that may come from the key being
            -- parsed and then erased in HashMap.fromList.
            HashMap.fromList
              <$> mapM
                ( \(key, val) ->
                    (,)
                      <$> ( do
                              recogniseKey key
                              liftValueParser $ exactParseKey key
                          )
                      <*> withContext
                        (ExactParseContextPieceKey key Nothing)
                        (liftValueParser (goV val c))
                )
                (Compat.toList o)
      _ -> exactError $ ExactParseErrorTypeMismatch "an object" value
  MapCodec _ mname c ->
    withNamed mname $ case value of
      JSON.Object o ->
        coerce $
          withUnrecognisedKeys o $
            -- TODO warn on duplicate keys that may come from the key being
            -- parsed and then erased in Map.fromList.
            Map.fromList
              <$> mapM
                ( \(key, val) ->
                    (,)
                      <$> ( do
                              recogniseKey key
                              liftValueParser $ exactParseKey key
                          )
                      <*> withContext
                        (ExactParseContextPieceKey key Nothing)
                        (liftValueParser (goV val c))
                )
                (Compat.toList o)
      _ -> exactError $ ExactParseErrorTypeMismatch "an object" value
  ValueCodec _ ->
    pure $ coerce value
  EqCodec _ expected c -> do
    actual <- goV value c
    if expected == actual
      then pure (coerce actual)
      else exactError $ ExactParseErrorExactMatch (ppShow actual) (ppShow expected)
  BimapCodec f _ c -> do
    old <- goV value c
    case f old of
      Left err -> exactError $ ExactParseErrorBimapFailure err
      Right new -> pure new
  EitherCodec _ u c1 c2 -> do
    ctx <- ask
    let errOrFirst = runExactParserWithContext ctx $ Left <$> goV value c1
        errOrSecond = runExactParserWithContext ctx $ Right <$> goV value c2
    case u of
      PossiblyJointUnion -> coerce $ case errOrFirst of
        Right (l, ws) -> do
          tell ws :: ExactParser ()
          pure l
        Left lErr -> case errOrSecond of
          Right (r, ws) -> do
            tell ws
            pure r
          Left rErr ->
            exactError $ ExactParseErrorPossiblyJointBothFailed lErr rErr
      DisjointUnion -> coerce $
        case (errOrFirst, errOrSecond) of
          (Right (l, ws), Left _) -> do
            tell ws :: ExactParser ()
            pure l
          (Left _, Right (r, ws)) -> do
            tell ws
            pure r
          (Right _, Right _) -> exactError ExactParseErrorDisjointBothSucceeded
          (Left lErr, Left rErr) ->
            exactError $ ExactParseErrorDisjointBothFailed lErr rErr
  ReferenceCodec ref c
    -- The label inside already names it: see 'object'.
    | codecLabel c == Just (Label (unSchemaName ref)) -> goV value c
    | otherwise ->
        withContext (ExactParseContextPieceReference (unSchemaName ref)) $
          goV value c

goO :: JSON.Object -> Codec JSON.Object void a -> ExactObjectParser a
goO value = \case
  BimapCodec f _ c -> do
    old <- goO value c
    case f old of
      Left err -> exactError $ ExactParseErrorBimapFailure err
      Right new -> pure new
  EitherCodec _ u c1 c2 -> do
    ctx <- ask
    before <- get
    let errOrFirst = runExactObjectParserWithContext ctx before $ Left <$> goO value c1
        errOrSecond = runExactObjectParserWithContext ctx before $ Right <$> goO value c2
    case u of
      PossiblyJointUnion ->
        coerce $
          case errOrFirst of
            Right ((l, s), ws) -> do
              tell ws :: ExactObjectParser ()
              put s
              pure l
            Left lErr -> case errOrSecond of
              Right ((r, s), ws) -> do
                tell ws
                put s
                pure r
              Left rErr ->
                exactError $ ExactParseErrorPossiblyJointBothFailed lErr rErr
      DisjointUnion ->
        coerce $
          case (errOrFirst, errOrSecond) of
            (Right ((l, s), ws), Left _) -> do
              tell ws
              put s
              pure l
            (Left _, Right ((r, s), ws)) -> do
              tell ws :: ExactObjectParser ()
              put s
              pure r
            (Right _, Right _) -> exactError ExactParseErrorDisjointBothSucceeded
            (Left lErr, Left rErr) ->
              exactError $ ExactParseErrorDisjointBothFailed lErr rErr
  DiscriminatedUnionCodec discriminatorName _ hm -> do
    let key = Compat.toKey (unKeyName discriminatorName)
    discriminator <- withContext (ExactParseContextPieceKey key Nothing) $ do
      case Compat.lookupKey key (value :: JSON.Object) of
        Nothing -> exactError $ ExactParseErrorMissingDiscriminator key value
        Just discriminatorValue -> do
          recogniseKey key
          case discriminatorValue of
            JSON.String discriminator -> pure discriminator
            _ -> exactError $ ExactParseErrorTypeMismatch "a string" discriminatorValue
    case HashMap.lookup discriminator hm of
      Nothing -> exactError $ ExactParseErrorUnknownDiscriminator discriminator value
      Just (codecName, c) ->
        withContext (ExactParseContextPieceDiscriminator discriminator (unSchemaName codecName)) $
          goO value c
  RequiredKeyCodec k c mDoc ->
    coerce $ do
      let key = Compat.toKey (unKeyName k)
      case Compat.lookupKey key value of
        Nothing -> exactError $ ExactParseErrorMissingRequiredKey key value
        Just v ->
          withContext (ExactParseContextPieceKey key (docsDescription mDoc)) $ do
            recogniseKey key
            liftValueParser $
              goV v c
  OptionalKeyCodec k c mDoc ->
    coerce $ do
      let key = Compat.toKey (unKeyName k)
      forM (Compat.lookupKey key value) $ \v ->
        withContext (ExactParseContextPieceKey key (docsDescription mDoc)) $ do
          recogniseKey key
          liftValueParser $
            goV v c
  OptionalKeyWithDefaultCodec k c defaultValue mDoc ->
    coerce $ do
      let key = Compat.toKey (unKeyName k)
      case Compat.lookupKey key value of
        Nothing -> pure defaultValue
        Just v ->
          withContext (ExactParseContextPieceKey key (docsDescription mDoc)) $ do
            recogniseKey key
            liftValueParser $
              goV v c
  OptionalKeyWithOmittedDefaultCodec k c defaultValue mDoc ->
    coerce $ do
      let key = Compat.toKey (unKeyName k)
      case Compat.lookupKey key value of
        Nothing -> pure defaultValue
        Just v -> do
          recogniseKey key
          withContext (ExactParseContextPieceKey key (docsDescription mDoc)) $
            liftValueParser $
              goV v c
  PureCodec a ->
    pure a
  ApCodec ocf oca ->
    goO (value :: JSON.Object) ocf <*> goO (value :: JSON.Object) oca

newtype ExactObjectParser a = ExactObjectParser (StateT (Set Key) ExactParser a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadWriter [ExactParseWarning],
      MonadReader ExactParseContext,
      MonadState (Set Key),
      MonadError ExactParseError
    )

withUnrecognisedKeys :: JSON.Object -> ExactObjectParser a -> ExactParser a
withUnrecognisedKeys o (ExactObjectParser func) = do
  (result, leftovers) <- runStateT func (Compat.keysSet o)
  forM_ (NonEmpty.nonEmpty (Set.toList leftovers)) $ \ne ->
    exactWarning (ExactParseWarningUnrecognisedKeys ne)
  pure result

recogniseKey :: Key -> ExactObjectParser ()
recogniseKey = modify . Set.delete

liftValueParser :: ExactParser a -> ExactObjectParser a
liftValueParser func = ExactObjectParser $ lift func

runExactObjectParserWithContext :: ExactParseContext -> Set Key -> ExactObjectParser a -> Either ExactParseError ((a, Set Key), [ExactParseWarning])
runExactObjectParserWithContext ctx set (ExactObjectParser func) = do
  runExactParserWithContext ctx (runStateT func set)

newtype ExactParser a = ExactParser (WriterT [ExactParseWarning] (ReaderT ExactParseContext (Either ExactParseError)) a)
  deriving
    ( Functor,
      Applicative,
      Monad,
      MonadWriter [ExactParseWarning],
      MonadReader ExactParseContext,
      MonadError ExactParseError
    )

runExactParser :: ExactParser a -> Either ExactParseError (a, [ExactParseWarning])
runExactParser = runExactParserWithContext emptyExactParseContext

runExactParserWithContext :: ExactParseContext -> ExactParser a -> Either ExactParseError (a, [ExactParseWarning])
runExactParserWithContext ctx (ExactParser func) = runReaderT (runWriterT func) ctx

newtype ExactParseContext = ExactParseContext {unExactParseContext :: [ExactParseContextPiece]}
  deriving (Show, Eq, Semigroup, Monoid)

emptyExactParseContext :: ExactParseContext
emptyExactParseContext = ExactParseContext []

addContextPiece :: ExactParseContextPiece -> ExactParseContext -> ExactParseContext
addContextPiece piece (ExactParseContext pieces) =
  ExactParseContext (piece : pieces)

withContext ::
  (MonadReader ExactParseContext m) =>
  ExactParseContextPiece ->
  m a ->
  m a
withContext piece =
  local (addContextPiece piece)

-- | Parse a primitive value as the type that a 'PrimitiveType' stands for.
goPrimitive :: JSON.Value -> Maybe Label -> PrimitiveType p -> ExactParser p
goPrimitive value mname = \case
  PrimitiveTypeNull ->
    withNamed mname $
      case value of
        JSON.Null -> pure ()
        _ -> exactError $ ExactParseErrorTypeMismatch "null" value
  PrimitiveTypeBool ->
    withNamed mname $
      case value of
        JSON.Bool b -> pure b
        _ -> exactError $ ExactParseErrorTypeMismatch "a boolean" value
  PrimitiveTypeString p bounds -> plainStringFromText p <$> withNamed mname (goStringText value bounds)
  PrimitiveTypeTime tt -> do
    text <- withNamed mname $ goStringText value emptyBounds
    -- Outside the name, as the time codecs used to read their text there.
    case timeTypeFromText tt text of
      Left err -> exactError $ ExactParseErrorBimapFailure err
      Right t -> pure t
  PrimitiveTypeNumber nt -> withNamed mname $ goNumber value nt

-- | The text of a @string@ value, checked against length bounds.
goStringText :: JSON.Value -> StringBounds -> ExactParser Text
goStringText value bounds = case value of
  JSON.String text -> case checkStringBounds bounds text of
    Left err -> exactError $ ExactParseErrorStringOutOfBounds bounds text err
    Right _ -> pure text
  _ -> exactError $ ExactParseErrorTypeMismatch "a string" value

-- | Parse a @number@ value as the type that a 'NumberType' stands for.
goNumber :: JSON.Value -> NumberType n -> ExactParser n
goNumber value t = case value of
  -- A value that isn't finite is a string: see 'numberTypeToJSON'.
  JSON.String name
    | NumberTypeIEEE754 ft o bounds <- t,
      Just v <- nonFiniteFromText name ->
        if v `elem` ieee754NonFinite o bounds
          then pure (ieee754FromNonFinite ft v)
          else exactError $ ExactParseErrorNonFiniteNotAllowed v
  -- aeson's instance for the type checks its range, so only the codec's own
  -- bounds are left to check.
  JSON.Number s ->
    case numberTypeCheck t s of
      Left err -> exactError $ case t of
        -- The codec's bounds are within the range of its type, so a number
        -- that aeson refuses is outside them too.
        NumberTypeIsScientific (ScientificTypeIntegral it _) bounds ->
          ExactParseErrorIntegerOutOfBounds (withIntegralType it toInteger <$> bounds) (integerPart s) err
        _ -> ExactParseErrorNumberOutOfBounds (numberTypeScientificBounds t) s err
      Right n -> pure n
  _ -> exactError $ ExactParseErrorTypeMismatch expected value
  where
    expected = case t of
      NumberTypeIsScientific (ScientificTypeIntegral {}) _ -> "an integer"
      _ -> "a number"

-- | The integer part of a number, for an error: @0@ for a number with an
-- exponent above @1024@, which aeson refuses as an integer rather than build.
integerPart :: Scientific -> Integer
integerPart s
  | Scientific.base10Exponent s > 1024 = 0
  | otherwise = truncate s

-- | The label of the type check that a codec starts with, if it has one.
codecLabel :: ValueCodec input output -> Maybe Label
codecLabel = \case
  PrimitiveCodec _ ml _ -> ml
  ArrayOfCodec _ ml _ _ -> ml
  ObjectOfCodec _ ml _ -> ml
  HashMapCodec _ ml _ -> ml
  MapCodec _ ml _ -> ml
  BimapCodec _ _ c -> codecLabel c
  _ -> Nothing

withNamed :: Maybe Label -> ExactParser a -> ExactParser a
withNamed = \case
  Nothing -> id
  Just name -> withContext (ExactParseContextPieceNamed (unLabel name))

prettyWrapInContext :: ExactParseContext -> [String] -> [String]
prettyWrapInContext (ExactParseContext context) message =
  foldl' go message context
  where
    go :: [String] -> ExactParseContextPiece -> [String]
    go ls piece =
      prettyExactParseContextPiece piece ++ ls

data ExactParseContextPiece
  = ExactParseContextPieceKey !Key !(Maybe Text)
  | ExactParseContextPieceArrayIndex !Int
  | ExactParseContextPieceComment !Text
  | ExactParseContextPieceTitle !Text
  | ExactParseContextPieceExample !JSON.Value
  | ExactParseContextPieceReference !Text
  | ExactParseContextPieceDiscriminator !Text !Text
  | ExactParseContextPieceNamed !Text
  | ExactParseContextPieceKeyParser !Key
  deriving (Show, Eq)

prettyExactParseContextPiece :: ExactParseContextPiece -> [String]
prettyExactParseContextPiece = \case
  ExactParseContextPieceKey key mDoc ->
    case mDoc of
      Nothing -> [unwords ["in the value with key:", show @Key key]]
      Just doc ->
        unwords ["in the value with key:", show @Key key]
          : appendOnLine ["documented:"] (T.unpack doc)
  ExactParseContextPieceArrayIndex ix ->
    [unwords ["in the array at index", show @Int ix, "(so position", show @Int (ix + 1) <> ")"]]
  ExactParseContextPieceComment comment ->
    appendOnLine ["with comment:"] (T.unpack comment)
  ExactParseContextPieceTitle t ->
    appendOnLine ["as part of a schema titled:"] (T.unpack t)
  ExactParseContextPieceExample e ->
    appendOnLine ["for example:"] (T.unpack (TE.decodeUtf8 (LB.toStrict (JSON.encodePretty e))))
  ExactParseContextPieceReference ref ->
    appendOnLine ["as part of a schema referred to to as:"] (T.unpack ref)
  ExactParseContextPieceDiscriminator discriminator codecName ->
    [unwords ["with discriminator:", T.unpack discriminator, ", codec: ", T.unpack codecName]]
  ExactParseContextPieceNamed name ->
    appendOnLine ["as part of a schema named:"] (T.unpack name)
  ExactParseContextPieceKeyParser key ->
    appendOnLine ["while trying to parse this key:"] (show @Text (Compat.fromKey key))

exactError ::
  ( MonadReader ExactParseContext m,
    MonadError ExactParseError m
  ) =>
  ExactParseErrorMessage ->
  m a
exactError exactParseErrorMessage = do
  exactParseErrorContext <- ask
  throwError $ ExactParseError {..}

exactWarning :: ExactParseWarningMessage -> ExactParser ()
exactWarning exactParseWarningMessage = do
  exactParseWarningContext <- ask
  tell [ExactParseWarning {..}]

data ExactParseError = ExactParseError
  { exactParseErrorMessage :: ExactParseErrorMessage,
    exactParseErrorContext :: ExactParseContext
  }
  deriving (Show, Eq)

prettyExactParseError :: ExactParseError -> String
prettyExactParseError = unlines . ("Parse error:" :) . exactParseErrorLines

exactParseErrorLines :: ExactParseError -> [String]
exactParseErrorLines ExactParseError {..} =
  prettyWrapInContext exactParseErrorContext (prettyExactParseErrorMessage exactParseErrorMessage)

data ExactParseErrorMessage
  = ExactParseErrorTypeMismatch
      !String
      !JSON.Value
  | ExactParseErrorBimapFailure
      !String
  | ExactParseErrorExactMatch
      !String
      !String
  | ExactParseErrorPossiblyJointBothFailed !ExactParseError !ExactParseError
  | ExactParseErrorDisjointBothSucceeded
  | ExactParseErrorDisjointBothFailed !ExactParseError !ExactParseError
  | ExactParseErrorUnsafeNumber !(Bounds Scientific) !Scientific !String
  | ExactParseErrorStringOutOfBounds !StringBounds !Text !String
  | -- | The bounds, the number of items in the array, and the error
    ExactParseErrorArrayOutOfBounds !ArrayBounds !Int !String
  | ExactParseErrorNumberOutOfBounds !(Bounds Scientific) !Scientific !String
  | -- | A value that isn't finite that the codec doesn't decode
    ExactParseErrorNonFiniteNotAllowed !NonFinite
  | -- | A value of a 'VoidCodec', which decodes no value
    ExactParseErrorVoid
  | ExactParseErrorIntegerOutOfBounds !(Bounds Integer) !Integer !String
  | ExactParseErrorMissingRequiredKey !Key !JSON.Object
  | ExactParseErrorMissingDiscriminator !Key !JSON.Object
  | ExactParseErrorUnknownDiscriminator !Text !JSON.Object
  | ExactParseErrorKeyParseError !Key !String
  deriving (Show, Eq)

prettyExactParseErrorMessage :: ExactParseErrorMessage -> [String]
prettyExactParseErrorMessage = \case
  ExactParseErrorTypeMismatch expected value ->
    case showValue value of
      [line] -> [unwords ["Type mismatch: expected", expected <> ", but got:", line]]
      ls ->
        unwords ["Type mismatch: expected", expected, ", but got:"]
          : ls
  ExactParseErrorBimapFailure msg ->
    appendOnLine ["failed to parse:"] msg
  ExactParseErrorExactMatch actual expected -> case (lines actual, lines expected) of
    ([lineActual], [lineExpected]) ->
      [unwords ["Expected", lineExpected, "but got", lineActual]]
    ([lineActual], expectedLines) ->
      concat
        [ [unwords ["Expected"]],
          expectedLines,
          [unwords ["but got", lineActual]]
        ]
    (actualLines, [lineExpected]) ->
      concat
        [ [unwords ["Expected", lineExpected, "but got:"]],
          actualLines
        ]
    (actualLines, expectedLines) ->
      concat
        [ [unwords ["Expected:"]],
          expectedLines,
          [unwords ["but got:"]],
          actualLines
        ]
  ExactParseErrorPossiblyJointBothFailed l r ->
    concat
      [ ["Disjoint union: both branches failed:"],
        indent $ exactParseErrorLines l,
        ["and"],
        indent $ exactParseErrorLines r
      ]
  ExactParseErrorDisjointBothSucceeded ->
    ["Disjoint union: both branches succeeded, this is invalid."]
  ExactParseErrorDisjointBothFailed l r ->
    concat
      [ ["Disjoint union: both branches failed:"],
        indent $ exactParseErrorLines l,
        ["and"],
        indent $ exactParseErrorLines r
      ]
  ExactParseErrorUnsafeNumber _ s err ->
    [unwords ["Rejecting number that would cause excessive memory usage:", show @Scientific s], err]
  ExactParseErrorNumberOutOfBounds _ s err ->
    [unwords ["Number is out of bounds:", show @Scientific s], err]
  ExactParseErrorNonFiniteNotAllowed v ->
    [unwords [show @Text (nonFiniteText v), "isn't allowed for this number"]]
  ExactParseErrorVoid -> ["Cannot decode a Void."]
  ExactParseErrorIntegerOutOfBounds _ i err ->
    [unwords ["Integer is out of bounds:", show @Integer i], err]
  ExactParseErrorStringOutOfBounds _ t err ->
    [unwords ["String is out of bounds:", show @Text t], err]
  ExactParseErrorArrayOutOfBounds _ n err ->
    [unwords ["Array is out of bounds:", show @Int n, "items"], err]
  ExactParseErrorMissingRequiredKey key o ->
    appendOnLine' ["Missing required key:", show @Key key ++ ", in object:"] (showObject o)
  ExactParseErrorMissingDiscriminator key o ->
    appendOnLine' ["Missing discriminator:", show @Key key ++ ", in object:"] (showObject o)
  ExactParseErrorUnknownDiscriminator discriminator o ->
    appendOnLine' ["Unknown discriminator value:", show @Text discriminator ++ ", in object:"] (showObject o)
  ExactParseErrorKeyParseError key err ->
    appendOnLine ["Error parsing key:", show @Key key ++ ":"] err
  where
    showValue :: JSON.Value -> [String]
    showValue = lines . T.unpack . TE.decodeUtf8 . LB.toStrict . JSON.encodePretty
    showObject :: JSON.Object -> [String]
    showObject = showValue . JSON.Object

    indent :: [String] -> [String]
    indent = map ("  " ++)

appendOnLine :: [String] -> String -> [String]
appendOnLine ws str = appendOnLine' ws (lines str)

appendOnLine' :: [String] -> [String] -> [String]
appendOnLine' ws ls = case ls of
  [] -> [unwords ws]
  [line] -> [unwords $ ws ++ [line]]
  _ -> unwords ws : ls

data ExactParseWarning = ExactParseWarning
  { exactParseWarningContext :: ExactParseContext,
    exactParseWarningMessage :: ExactParseWarningMessage
  }
  deriving (Show, Eq)

prettyExactParseWarning :: ExactParseWarning -> String
prettyExactParseWarning = unlines . ("Parse warning:" :) . exactParseWarningLines

exactParseWarningLines :: ExactParseWarning -> [String]
exactParseWarningLines ExactParseWarning {..} =
  prettyWrapInContext exactParseWarningContext $
    prettyExactParseWarningMessage exactParseWarningMessage

data ExactParseWarningMessage = ExactParseWarningUnrecognisedKeys !(NonEmpty Key)
  deriving (Show, Eq)

prettyExactParseWarningMessage :: ExactParseWarningMessage -> [String]
prettyExactParseWarningMessage = \case
  ExactParseWarningUnrecognisedKeys keys -> case keys of
    key :| [] -> [unwords ["Unrecognised key:", show @Key key]]
    _ -> [unwords ["Unrecognised keys:", intercalate ", " (map (show @Key) (NonEmpty.toList keys))]]
