{-# LANGUAGE RebindableSyntax #-}

-- | Exact centre-and-radius intervals.
--
-- A 'Ball' denotes every value between 'lowerBall' and 'upperBall', inclusive.
-- Arithmetic is conservative for exact fields. 'ExactBallField' deliberately
-- keeps the operations away from floating-point types until directed rounding
-- is implemented.
module NumHask.Space.Ball
  ( Ball (..),
    ExactBallField,
    exactBall,
    fromEndpoints,
    endpoints,
    lowerBall,
    upperBall,
    memberBall,
    containsBall,
    widenBall,
    absBall,
    recipBall,
    hullBall,
    intersectionBall,
  )
where

import NumHask.Data.Positive
import NumHask.Prelude
import NumHask.Space.Range
import NumHask.Space.Types (Space)

-- | The exact fields for which Ball arithmetic is currently implemented.
--
-- The class has no methods; it marks the outward-rounding contract. The only
-- supplied instance is exact 'Rational' arithmetic.
class (Ord a, Field a, JoinSemiLattice a) => ExactBallField a

instance ExactBallField Rational

-- | A nonempty closed interval represented by its centre and positive radius.
-- Use 'fromEndpoints' when the endpoints are the primary representation.
data Ball a = Ball
  { centre :: a,
    radius :: Positive a
  }
  deriving stock (Eq, Show)

-- | A zero-radius interval containing exactly one value.
exactBall :: (Additive a) => a -> Ball a
exactBall a = Ball a zero

-- | Construct the hull of two endpoints, normalising reversed inputs.
fromEndpoints :: (ExactBallField a) => a -> a -> Ball a
fromEndpoints a b = Ball ((lo + hi) / two) (positive ((hi - lo) / two))
  where
    lo = min a b
    hi = max a b

-- | The inclusive lower endpoint.
lowerBall :: (Subtractive a) => Ball a -> a
lowerBall (Ball c r) = c - unPositive r

-- | The inclusive upper endpoint.
upperBall :: (Additive a) => Ball a -> a
upperBall (Ball c r) = c + unPositive r

-- | Expose the endpoints as a 'Range', allowing the existing 'Space' queries
-- to be used without giving 'Ball' an unsound total-intersection instance.
endpoints :: (Subtractive a) => Ball a -> Range a
endpoints b = Range (lowerBall b) (upperBall b)

-- | Inclusive point membership.
memberBall :: (Ord a, Subtractive a) => a -> Ball a -> Bool
memberBall a b = a >= lowerBall b && a <= upperBall b

-- | Whether the first Ball contains the second.
containsBall :: (Ord a, Subtractive a) => Ball a -> Ball a -> Bool
containsBall outer inner =
  lowerBall outer <= lowerBall inner && upperBall inner <= upperBall outer

-- | Increase the radius by a positive amount, leaving the centre unchanged.
widenBall :: (Additive a) => Positive a -> Ball a -> Ball a
widenBall r (Ball c old) = Ball c (r + old)

-- | Conservative addition of centres and radii.
instance (ExactBallField a) => Additive (Ball a) where
  Ball c r + Ball c' r' = Ball (c + c') (r + r')
  zero = Ball zero zero

-- | Negate the centre without changing the radius.
instance (ExactBallField a) => Subtractive (Ball a) where
  negate (Ball c r) = Ball (negate c) r

-- | Exact interval multiplication. All four endpoint products are considered,
-- so mixed signs and intervals containing zero are handled conservatively.
instance (ExactBallField a) => Multiplicative (Ball a) where
  a * b = fromEndpoints (minimum products) (maximum products)
    where
      products =
        [ lowerBall a * lowerBall b,
          lowerBall a * upperBall b,
          upperBall a * lowerBall b,
          upperBall a * upperBall b
        ]
  one = exactBall one

-- | Monotone absolute value. An interval crossing zero has lower endpoint zero.
absBall :: (ExactBallField a) => Ball a -> Ball a
absBall b
  | upperBall b <= zero = fromEndpoints (negate (upperBall b)) (negate (lowerBall b))
  | lowerBall b >= zero = b
  | otherwise = fromEndpoints zero (max (negate (lowerBall b)) (upperBall b))

-- | Reciprocal is defined only when zero is outside the interval.
recipBall :: (ExactBallField a) => Ball a -> Maybe (Ball a)
recipBall b
  | memberBall zero b = Nothing
  | otherwise = Just (fromEndpoints (recip (lowerBall b)) (recip (upperBall b)))

-- | The smallest Ball containing both arguments.
hullBall :: (ExactBallField a) => Ball a -> Ball a -> Ball a
hullBall a b =
  fromEndpoints
    (min (lowerBall a) (lowerBall b))
    (max (upperBall a) (upperBall b))

-- | Hull is the join for nonempty Balls.
instance (ExactBallField a) => JoinSemiLattice (Ball a) where
  (\/) = hullBall

-- | Intersection of two Balls. Disjoint nonempty Balls have no Ball intersection;
-- returning 'Maybe' avoids manufacturing a nonempty interval spanning the gap.
intersectionBall :: (ExactBallField a) => Ball a -> Ball a -> Maybe (Ball a)
intersectionBall a b
  | l <= u = Just (fromEndpoints l u)
  | otherwise = Nothing
  where
    l = max (lowerBall a) (lowerBall b)
    u = min (upperBall a) (upperBall b)
