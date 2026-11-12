{-# LANGUAGE LambdaCase #-}

-- | Helpers for tests about JSON values.
module Autodocodec.TestJSON (containsNull) where

import qualified Data.Aeson as JSON

-- | Whether a JSON value has a @null@ anywhere in it.
containsNull :: JSON.Value -> Bool
containsNull = \case
  JSON.Null -> True
  JSON.Array xs -> any containsNull xs
  JSON.Object o -> any containsNull o
  _ -> False
