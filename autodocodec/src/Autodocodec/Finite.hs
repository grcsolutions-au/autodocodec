{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Finite values of a floating point type, for the bounds of a
-- 'Autodocodec.Codec.NumberTypeIEEE754'.
module Autodocodec.Finite
  ( Finite,
    unFinite,
    BoundError (..),
    prettyBoundError,
    toFinite,
    toFiniteLowerBound,
    toFiniteUpperBound,
    toFiniteTH,
    toFiniteLowerBoundTH,
    toFiniteUpperBoundTH,
    finiteToScientific,
  )
where

import Data.Scientific (Scientific, fromFloatDigits)
import Language.Haskell.TH.Syntax (Code, Lift, Q, liftCode)

-- $setup
-- >>> :set -XTemplateHaskell

-- | A value of a 'Double' or 'Float' that is a finite number: not @NaN@ or an
-- infinity.
--
-- Its constructor is hidden, so 'toFinite', 'toFiniteLowerBound' and
-- 'toFiniteUpperBound' are the only ways to make one.  'toFiniteTH',
-- 'toFiniteLowerBoundTH' and 'toFiniteUpperBoundTH' check a number when the
-- code compiles.
newtype Finite a = Finite a
  deriving (Show, Eq, Ord)

-- | The number that a 'Finite' holds.
unFinite :: Finite a -> a
unFinite (Finite a) = a

-- | Why a number isn't a finite number, or a bound.
data BoundError
  = -- | The number is @NaN@.
    BoundErrorNaN
  | -- | The number is an infinity, where it can't be one: anywhere for
    -- 'toFinite', positive infinity for a lower bound, or negative infinity
    -- for an upper bound.
    BoundErrorInvalidInfinity
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | A message for a 'BoundError'.
prettyBoundError :: BoundError -> String
prettyBoundError = \case
  BoundErrorNaN -> "NaN is not a number."
  BoundErrorInvalidInfinity ->
    "An infinity is not a finite number.  Only negative infinity as a lower bound, or positive infinity as an upper bound, is allowed, and means no bound."

-- | A finite number, or why it isn't one.
--
-- >>> toFinite (1.5 :: Double)
-- Right (Finite 1.5)
-- >>> toFinite (1 / 0 :: Double)
-- Left BoundErrorInvalidInfinity
-- >>> toFinite (0 / 0 :: Double)
-- Left BoundErrorNaN
toFinite :: (RealFloat a) => a -> Either BoundError (Finite a)
toFinite x
  | isNaN x = Left BoundErrorNaN
  | isInfinite x = Left BoundErrorInvalidInfinity
  | otherwise = Right (Finite x)

-- | A lower bound: a finite number, or no bound for negative infinity,
-- because every number is at least that.
--
-- >>> toFiniteLowerBound (1.5 :: Double)
-- Right (Just (Finite 1.5))
-- >>> toFiniteLowerBound (-(1 / 0) :: Double)
-- Right Nothing
-- >>> toFiniteLowerBound (1 / 0 :: Double)
-- Left BoundErrorInvalidInfinity
toFiniteLowerBound :: (RealFloat a) => a -> Either BoundError (Maybe (Finite a))
toFiniteLowerBound x
  | isInfinite x && x < 0 = Right Nothing
  | otherwise = Just <$> toFinite x

-- | An upper bound: a finite number, or no bound for positive infinity,
-- because every number is at most that.
--
-- >>> toFiniteUpperBound (1.5 :: Double)
-- Right (Just (Finite 1.5))
-- >>> toFiniteUpperBound (1 / 0 :: Double)
-- Right Nothing
-- >>> toFiniteUpperBound (-(1 / 0) :: Double)
-- Left BoundErrorInvalidInfinity
toFiniteUpperBound :: (RealFloat a) => a -> Either BoundError (Maybe (Finite a))
toFiniteUpperBound x
  | isInfinite x && x > 0 = Right Nothing
  | otherwise = Just <$> toFinite x

-- | 'toFinite', checked when the code compiles: a number that isn't finite
-- is a compile error.
--
-- >>> $$(toFiniteTH (1.5 :: Double))
-- Finite 1.5
toFiniteTH :: (RealFloat a, Show a, Lift a) => a -> Code Q (Finite a)
toFiniteTH x = case toFinite x of
  Left e -> boundErrorTH "toFiniteTH" x e
  Right _ -> [||either (\_ -> error "toFiniteTH: impossible") id (toFinite x)||]

-- | 'toFiniteLowerBound', checked when the code compiles: a number that
-- isn't a lower bound is a compile error.
--
-- >>> $$(toFiniteLowerBoundTH (0 :: Double))
-- Just (Finite 0.0)
toFiniteLowerBoundTH :: (RealFloat a, Show a, Lift a) => a -> Code Q (Maybe (Finite a))
toFiniteLowerBoundTH x = case toFiniteLowerBound x of
  Left e -> boundErrorTH "toFiniteLowerBoundTH" x e
  -- An infinity isn't lifted, because 'Lift' writes a number as a fraction.
  Right Nothing -> [||Nothing||]
  Right (Just _) -> [||Just (either (\_ -> error "toFiniteLowerBoundTH: impossible") id (toFinite x))||]

-- | 'toFiniteUpperBound', checked when the code compiles: a number that
-- isn't an upper bound is a compile error.
--
-- >>> $$(toFiniteUpperBoundTH (1 / 0 :: Double))
-- Nothing
toFiniteUpperBoundTH :: (RealFloat a, Show a, Lift a) => a -> Code Q (Maybe (Finite a))
toFiniteUpperBoundTH x = case toFiniteUpperBound x of
  Left e -> boundErrorTH "toFiniteUpperBoundTH" x e
  -- An infinity isn't lifted, because 'Lift' writes a number as a fraction.
  Right Nothing -> [||Nothing||]
  Right (Just _) -> [||Just (either (\_ -> error "toFiniteUpperBoundTH: impossible") id (toFinite x))||]

-- | Fail to compile, with a message for a 'BoundError'.
boundErrorTH :: (Show a) => String -> a -> BoundError -> Code Q b
boundErrorTH name x e = liftCode (fail (name <> ": " <> show x <> ": " <> prettyBoundError e))

-- | A finite number as a 'Scientific', with the shortest digits that are the
-- same number: see 'fromFloatDigits'.
--
-- >>> finiteToScientific <$> toFinite (1.5 :: Double)
-- Right 1.5
finiteToScientific :: (RealFloat a) => Finite a -> Scientific
finiteToScientific (Finite x) = fromFloatDigits x
