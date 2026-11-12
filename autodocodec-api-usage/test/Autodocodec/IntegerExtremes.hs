{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Helpers for tests that every integer type is written in decimal.
module Autodocodec.IntegerExtremes (integerExtremes) where

import Autodocodec
import Data.Int
import Data.Word
import Numeric.Natural

-- | Apply a function to the smallest and largest value of every fixed-width
-- integer type, and to 'Integer's and 'Natural's too large for any of them.
integerExtremes :: forall r. (forall a. (HasCodec a, Show a) => a -> r) -> [r]
integerExtremes f =
  concat
    [ extremes (0 :: Int),
      extremes (0 :: Int8),
      extremes (0 :: Int16),
      extremes (0 :: Int32),
      extremes (0 :: Int64),
      extremes (0 :: Word),
      extremes (0 :: Word8),
      extremes (0 :: Word16),
      extremes (0 :: Word32),
      extremes (0 :: Word64),
      [f (-(10 ^ (30 :: Int)) :: Integer), f (10 ^ (30 :: Int) :: Integer)],
      [f (0 :: Natural), f (10 ^ (30 :: Int) :: Natural)]
    ]
  where
    -- The value is only there for its type.
    extremes :: (Bounded a, HasCodec a, Show a) => a -> [r]
    extremes a = [f (minBound `asTypeOf` a), f (maxBound `asTypeOf` a)]
