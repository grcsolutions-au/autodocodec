{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

module Autodocodec.DocumentSpec (spec) where

import Autodocodec
import Autodocodec.Usage
import qualified Data.Aeson as JSON
import Data.Foldable (toList)
import qualified Data.HashMap.Strict as HM
import qualified Data.Map as M
import Data.Text (Text)
import Data.Time (Day, fromGregorian)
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
          shapeName v2 `shouldBe` "DocString"
        v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "doesn't document the label" $
      docValueDocs (root (BoolCodec mempty (Just "B") :: JSONCodec Bool))
        `shouldBe` mempty
    it "refers to a named codec, and keeps its definition apart" $ do
      shapeName (root (codec @Recursive)) `shouldBe` "DocReference"
      M.keys (docDefinitions (documentCodec (codec @Recursive))) `shouldBe` ["Recurse", "recursive"]
    it "refers to a named codec inside itself by its name" $
      case definition "Recurse" (codec @Recursive) of
        Just (DocInline _ (DocObjectOf (DocRequiredKey "recurse" v _))) -> shapeName v `shouldBe` "DocReference"
        v -> expectationFailure $ "Unexpected definition: " <> show v
    it "makes a name around the same name one definition" $ do
      shapeName <$> definition "X" (named "X" (named "X" boolCodec)) `shouldBe` Just "DocBool"
    it "refers to a definition from every use" $
      case documentCodec (possiblyJointEitherCodec (named "X" boolCodec) (named "X" boolCodec)) of
        Documentation (DocInline _ (DocUnion _ (DocReference "X") (DocReference "X"))) defs -> M.keys defs `shouldBe` ["X"]
        d -> expectationFailure $ "Unexpected documentation: " <> show d
    it "has a definition for each schema of a mutual recursion" $
      M.keys (docDefinitions (documentCodec (codec @MutuallyRecursiveA))) `shouldBe` ["MutuallyRecursiveA", "MutuallyRecursiveB"]
    it "keeps the discriminated union, with the schema names of its choices" $
      case docRoot (documentObjectCodec (objectCodec @Expression)) of
        DocDiscriminatedUnion pn m -> do
          pn `shouldBe` "type"
          HM.keys m `shouldSatisfy` (not . null)
          length (discriminatedBranches pn m) `shouldBe` HM.size m
        o -> expectationFailure $ "Unexpected documentation: " <> show o

  describe "unionBranches" $ do
    it "lists the choices of nested choices of the same kind" $
      let c = possiblyJointEitherCodec (possiblyJointEitherCodec textCodec boolCodec) nullCodec
       in case root c of
            DocInline _ (DocUnion u v1 v2) ->
              map shapeName (toList (unionBranches u v1 <> unionBranches u v2))
                `shouldBe` ["DocString", "DocBool", "DocNull"]
            v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "stops at a choice with docs" $
      let c = possiblyJointEitherCodec (possiblyJointEitherCodec textCodec boolCodec <?> "inner") nullCodec
       in case root c of
            DocInline _ (DocUnion u v1 v2) ->
              map shapeName (toList (unionBranches u v1 <> unionBranches u v2))
                `shouldBe` ["DocUnion", "DocNull"]
            v -> expectationFailure $ "Unexpected documentation: " <> show v
    it "stops at a choice of another kind" $
      let c = possiblyJointEitherCodec (disjointEitherCodec textCodec boolCodec) nullCodec
       in case root c of
            DocInline _ (DocUnion u v1 v2) ->
              map shapeName (toList (unionBranches u v1 <> unionBranches u v2))
                `shouldBe` ["DocUnion", "DocNull"]
            v -> expectationFailure $ "Unexpected documentation: " <> show v

-- | The documentation of a codec itself.
root :: ValueCodec input output -> DocValue
root = docRoot . documentCodec

-- | The definition of a named schema that a codec refers to.
definition :: SchemaName -> ValueCodec input output -> Maybe DocValue
definition name = M.lookup name . docDefinitions . documentCodec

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
    DocNull -> "DocNull"
    DocVoid -> "DocVoid"
    DocAny -> "DocAny"
    DocBool -> "DocBool"
    DocString {} -> "DocString"
    DocNumber {} -> "DocNumber"
    DocArray {} -> "DocArray"
    DocMap {} -> "DocMap"
    DocObjectOf {} -> "DocObjectOf"
    DocLiteral {} -> "DocLiteral"
    DocUnion {} -> "DocUnion"
