{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.DocumentSpec (spec) where

import Autodocodec
import Autodocodec.Usage
import qualified Data.Aeson as JSON
import qualified Data.Aeson.Types as JSON
import Data.Either (isLeft)
import Data.Foldable (toList)
import qualified Data.HashMap.Strict as HM
import Data.Map (Map)
import qualified Data.Map as M
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, fromGregorian)
import Data.Void (Void, absurd)
import Test.Syd

spec :: Spec
spec = do
  describe "annotate" $ do
    it "combines docs, outermost first" $
      docValueDocs (root (withTitle "t" (boolCodec <?> "d") <?> "e"))
        `shouldBe` Docs ["e", "d"] (Just "t") Nothing
    it "uses the outer title and example" $
      docValueDocs (root (withExample False (withTitle "outer" (withTitle "inner" (withExample True boolCodec)))))
        `shouldBe` Docs [] (Just "outer") (Just (JSON.Bool False))
    it "maps an example through a mapping, so the codec inside encodes it" $
      docValueDocs (root (withExample (3 :: Int) (dimapCodec length (`replicate` 'x') stringCodec)))
        `shouldBe` Docs [] Nothing (Just (JSON.String "xxx"))
    it "puts docs around a reference on what it names" $
      docValueDocs <$> definition "X" (named "X" boolCodec <?> "d")
        `shouldBe` Just (Docs ["d"] Nothing Nothing)
    it "puts docs around a union on the union" $
      case root (possiblyJointEitherCodec boolCodec textCodec <?> "d") of
        DocInline ds (DocUnion _ v1 v2) -> do
          ds `shouldBe` Docs ["d"] Nothing Nothing
          docValueDocs v1 `shouldBe` mempty
          docValueDocs v2 `shouldBe` mempty
        v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "has no docs of a reference itself" $
      codecDocs (withExample (fromGregorian 2016 7 22) (codec @Day))
        `shouldBe` mempty
    it "encodes a typed example with the codec it is on" $
      (docsExample . docValueDocs =<< definition "Day" (withExample (fromGregorian 2016 7 22) (codec @Day)))
        `shouldBe` Just (JSON.String "2016-07-22")

  describe "documentCodec" $ do
    it "documents a maybe as a choice between null and the value" $
      case root (maybeCodec textCodec) of
        DocInline ds (DocUnion PossiblyJointUnion v1 v2) -> do
          ds `shouldBe` mempty
          isBareNull v1 `shouldBe` True
          shapeName v2 `shouldBe` "PrimitiveTypeString"
        v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "doesn't document the label" $
      docValueDocs (root (PrimitiveCodec mempty (Just "B") PrimitiveTypeBool :: JSONCodec Bool))
        `shouldBe` mempty
    it "refers to a named codec, and keeps its definition apart" $ do
      shapeName (root (codec @Recursive)) `shouldBe` "DocReference"
      M.keys (docDefinitions (documented (documentCodec (codec @Recursive)))) `shouldBe` ["Recurse", "recursive"]
    it "refers to a named codec inside itself by its name" $
      case definition "Recurse" (codec @Recursive) of
        Just (DocInline _ (DocObjectOf (DocRequiredKey "recurse" v _))) -> shapeName v `shouldBe` "DocReference"
        v -> expectationFailure $ "Unexpected definition: " <> show v
    it "makes a name around the same name one definition" $ do
      shapeName <$> definition "X" (named "X" (named "X" boolCodec)) `shouldBe` Just "PrimitiveTypeBool"
    it "refers to a definition from every use" $
      case documented (documentCodec (possiblyJointEitherCodec (named "X" boolCodec) (named "X" boolCodec))) of
        Documentation (DocInline _ (DocUnion _ (DocReference "X") (DocReference "X"))) defs -> M.keys defs `shouldBe` ["X"]
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "has a definition for each schema of a mutual recursion" $
      M.keys (docDefinitions (documented (documentCodec (codec @MutuallyRecursiveA)))) `shouldBe` ["MutuallyRecursiveA", "MutuallyRecursiveB"]
    it "keeps the discriminated union, with the schema names of its choices, in the order of their values" $
      case docRoot (documented (documentObjectCodec (objectCodec @Expression))) of
        DocDiscriminatedUnion pn choices -> do
          pn `shouldBe` "type"
          [(value, name) | (value, (name, _)) <- toList choices]
            `shouldBe` [("literal", "LiteralExpression"), ("product", "ProductExpression"), ("sum", "SumExpression")]
          length (discriminatedBranches pn choices) `shouldBe` length choices
        o -> expectationFailure $ "Unexpected documentation: " <> show o
    it "decodes no object with a discriminated union without choices" $
      map (isLeft . JSON.parseEither (parseJSONVia (codec @NoChoice))) [JSON.object [], JSON.object [("type", "a")]]
        `shouldBe` [True, True]

  describe "documentCodec of what decodes nothing" $ do
    it "has no documentation of a void codec" $
      case documentCodec voidCodec of
        Left (DocErrorVoid _) -> pure ()
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "has no documentation of a discriminated union without choices" $
      case documentObjectCodec (objectCodec @NoChoice) of
        Left (DocErrorNoChoices "type" []) -> pure ()
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "documents a union with a void branch as its other branch, with the union's docs" $
      case root (disjointEitherCodec voidCodec boolCodec <?> "d") of
        DocInline ds (DocPrimitive PrimitiveTypeBool) -> ds `shouldBe` Docs ["d"] Nothing Nothing
        v -> expectationFailure ("Unexpected documentation: " <> show v) :: Expectation
    it "documents a union with a void branch and a reference as the reference, without the union's docs" $
      case documented (documentCodec (disjointEitherCodec (named "X" boolCodec) voidCodec <?> "d")) of
        Documentation (DocReference "X") defs -> docValueDocs <$> M.elems defs `shouldBe` [mempty]
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "has no documentation of a union of void codecs" $
      case documentCodec (disjointEitherCodec voidCodec voidCodec) of
        Left (DocErrorBothChoices (DocErrorVoid _) (DocErrorVoid _)) -> pure ()
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "has no documentation of an object with a required key that decodes nothing" $
      case documentObjectCodec ((,) <$> requiredField' "a" .= fst <*> requiredFieldWith' "b" voidCodec .= snd :: ObjectCodec (Text, Void) (Text, Void)) of
        Left (DocErrorRequiredKey "b" (DocErrorVoid _)) -> pure ()
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "leaves out an optional key that decodes nothing" $
      case docRoot (documented (documentObjectCodec ((,) <$> requiredField' "a" .= fst <*> optionalFieldWith' "b" voidCodec .= snd :: ObjectCodec (Text, Maybe Void) (Text, Maybe Void)))) of
        DocRequiredKey "a" _ _ -> pure ()
        o -> expectationFailure $ "Unexpected documentation: " <> show o
    it "documents an object of only optional keys that decode nothing as having no keys" $
      case docRoot (documented (documentObjectCodec (optionalFieldWith' "b" voidCodec :: ObjectCodec (Maybe Void) (Maybe Void)))) of
        DocObjectPure -> pure ()
        o -> expectationFailure $ "Unexpected documentation: " <> show o
    it "documents an array of void values as the empty array" $
      case root (listCodec voidCodec) of
        DocInline _ (DocLiteral v) -> v `shouldBe` JSON.toJSON ([] :: [Int])
        v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "has no documentation of a non-empty array of void values" $
      case documentCodec (nonEmptyCodec voidCodec) of
        Left (DocErrorItems 1 (DocErrorVoid _)) -> pure ()
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "documents a map of void values as the empty object" $
      case root (codec @(Map Text Void)) of
        DocInline _ (DocLiteral v) -> v `shouldBe` JSON.object []
        v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "leaves out the choices of a discriminated union that decode nothing" $
      let c :: ObjectCodec Text Text
          c =
            discriminatedUnionCodec
              "type"
              (\t -> ("a", mapToEncoder t (requiredField' "x")))
              ( HM.fromList
                  [ ("a", ("A", mapToDecoder id (requiredField' "x"))),
                    ("v", ("V", mapToDecoder absurd (requiredFieldWith' "y" voidCodec)))
                  ]
              )
       in case docRoot (documented (documentObjectCodec c)) of
            DocDiscriminatedUnion "type" choices -> map fst (toList choices) `shouldBe` ["a"]
            o -> expectationFailure $ "Unexpected documentation: " <> show o
    it "has no documentation of a reference to what decodes nothing, and no definition of it" $ do
      case documentCodec (named "V" voidCodec) of
        Left (DocErrorInDefinition "V" (DocErrorVoid _)) -> pure ()
        d -> expectationFailure $ "Unexpected documentation: " <> show d
      case documented (documentCodec (possiblyJointEitherCodec (named "V" voidCodec) boolCodec)) of
        Documentation (DocInline _ (DocPrimitive PrimitiveTypeBool)) defs -> M.keys defs `shouldBe` []
        d -> expectationFailure ("Unexpected documentation: " <> show d) :: Expectation
    it "has no documentation of a schema that refers to one that only decodes nothing because of a void key" $
      let a, b :: JSONCodec Void
          a = named "A" (object "A" (requiredFieldWith' "b" b .= id <* requiredFieldWith' "v" voidCodec .= id))
          b = named "B" (object "B" (requiredFieldWith' "a" a .= id))
       in case documentCodec (possiblyJointEitherCodec a b) of
            Left (DocErrorBothChoices (DocErrorInDefinition "A" _) (DocErrorInDefinition "B" _)) -> pure ()
            d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "renders where and why a codec decodes nothing" $
      either renderDocError (const "") (documentCodec (object "Pair" ((,) <$> requiredField' "a" .= fst <*> requiredFieldWith' "b" voidCodec .= snd) :: JSONCodec (Text, Void)))
        `shouldBe` T.intercalate "\n" ["No value can be decoded:", "  in the schema \"Pair\":", "    the required key \"b\":", "      decodes nothing: it is a void codec"]

  describe "unionBranches" $ do
    it "lists the choices of nested choices of the same kind" $
      let c = possiblyJointEitherCodec (possiblyJointEitherCodec textCodec boolCodec) nullCodec
       in case root c of
            DocInline _ (DocUnion u v1 v2) ->
              map shapeName (toList (unionBranches u v1 <> unionBranches u v2))
                `shouldBe` ["PrimitiveTypeString", "PrimitiveTypeBool", "PrimitiveTypeNull"]
            v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "stops at a choice with docs" $
      let c = possiblyJointEitherCodec (possiblyJointEitherCodec textCodec boolCodec <?> "inner") nullCodec
       in case root c of
            DocInline _ (DocUnion u v1 v2) ->
              map shapeName (toList (unionBranches u v1 <> unionBranches u v2))
                `shouldBe` ["DocUnion", "PrimitiveTypeNull"]
            v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "stops at a choice of another kind" $
      let c = possiblyJointEitherCodec (disjointEitherCodec textCodec boolCodec) nullCodec
       in case root c of
            DocInline _ (DocUnion u v1 v2) ->
              map shapeName (toList (unionBranches u v1 <> unionBranches u v2))
                `shouldBe` ["DocUnion", "PrimitiveTypeNull"]
            v -> expectationFailure $ "Unexpected documentation: " <> show v

-- | The documentation of a codec that decodes something.
documented :: Either DocError (Documentation a) -> Documentation a
documented = either (\e -> error ("The codec decodes nothing: " <> show e)) id

-- | The documentation of a codec itself.
root :: ValueCodec input output -> DocValue
root = docRoot . documented . documentCodec

-- | The definition of a named schema that a codec refers to.
definition :: SchemaName -> ValueCodec input output -> Maybe DocValue
definition name = M.lookup name . docDefinitions . documented . documentCodec

-- | The docs of a part of the documentation: 'mempty' for a reference.
docValueDocs :: DocValue -> Docs JSON.Value
docValueDocs = \case
  DocReference _ -> mempty
  DocInline ds _ -> ds

-- | The constructor of a part of the documentation: 'DocReference', or that
-- of its shape.
shapeName :: DocValue -> Text
shapeName = \case
  DocReference {} -> "DocReference"
  DocInline _ shape -> case shape of
    DocAny -> "DocAny"
    DocPrimitive t -> case t of
      PrimitiveTypeNull -> "PrimitiveTypeNull"
      PrimitiveTypeBool -> "PrimitiveTypeBool"
      PrimitiveTypeString {} -> "PrimitiveTypeString"
      PrimitiveTypeTime {} -> "PrimitiveTypeTime"
      PrimitiveTypeUUID -> "PrimitiveTypeUUID"
      PrimitiveTypeNumber {} -> "PrimitiveTypeNumber"
    DocArray {} -> "DocArray"
    DocMap {} -> "DocMap"
    DocObjectOf {} -> "DocObjectOf"
    DocLiteral {} -> "DocLiteral"
    DocUnion {} -> "DocUnion"
