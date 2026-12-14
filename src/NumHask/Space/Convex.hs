{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RebindableSyntax #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_GHC -Wno-pattern-namespace-specifier #-}

-- | Exact convex geometry for finite nonempty sets of planar points.
module NumHask.Space.Convex
  ( ConvexHull,
    pattern ConvexHull,
    vertices,
    convexHull,
    support,
    projectionWidth,
    meanWidthPlanar,
  )
where

import Control.Applicative (liftA2)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Ord (comparing)
import Data.Set qualified as Set
import NumHask.Prelude
import NumHask.Space.Point (Point (..), crossP, dotP)
import NumHask.Space.Types (Affinity (..))

-- $setup
-- >>> :m -Prelude
-- >>> :set -XRebindableSyntax
-- >>> import Data.List.NonEmpty (NonEmpty (..))
-- >>> import NumHask.Prelude
-- >>> import NumHask.Space
-- >>> let square = Point 0 0 :| [Point 1 0, Point 1 1, Point 0 1, Point 0.5 0.5, Point 0 0] :: NonEmpty (Point Double)
-- >>> let squareHull = convexHull square

-- | A nonempty counter-clockwise cycle of extreme vertices, without a repeated closing point.
newtype ConvexHull a = ConvexHull' (NonEmpty (Point a))

instance (Eq a) => Eq (ConvexHull a) where
  ConvexHull' a == ConvexHull' b = toList b `elem` rotations (toList a)
    where
      rotations xs = take (length xs) (iterate rotate xs)
      rotate [] = []
      rotate (x : xs) = xs <> [x]

instance (Ord a, Additive a, Show a) => Show (ConvexHull a) where
  show (ConvexHull' ps) = "ConvexHull " <> show (toList ps)
  showsPrec d p = showParen (d > app_prec) (showString (show p))
    where
      app_prec = 10

-- | Construct or match a convex hull. Construction recomputes the extreme vertices.
pattern ConvexHull :: (Ord a, Multiplicative a, Subtractive a) => NonEmpty (Point a) -> ConvexHull a
pattern ConvexHull ps <- ConvexHull' ps
  where
    ConvexHull ps = convexHull ps

{-# COMPLETE ConvexHull #-}

-- | The nonempty vertex cycle.
vertices :: ConvexHull a -> NonEmpty (Point a)
vertices (ConvexHull' ps) = ps

pointKey :: Point a -> (a, a)
pointKey (Point x y) = (x, y)

dedup :: (Ord a) => NonEmpty (Point a) -> NonEmpty (Point a)
dedup (p :| ps) = p :| go (Set.singleton (pointKey p)) ps
  where
    go _ [] = []
    go seen (q : qs)
      | pointKey q `Set.member` seen = go seen qs
      | otherwise = q : go (Set.insert (pointKey q) seen) qs

distanceSquared :: (Multiplicative a, Subtractive a) => Point a -> Point a -> a
distanceSquared p q = dotP d d
  where
    d = q - p

furthest :: (Ord a, Multiplicative a, Subtractive a) => Point a -> NonEmpty (Point a) -> Point a
furthest p = maximumBy (comparing (distanceSquared p))

quickHull :: (Ord a, Multiplicative a, Subtractive a) => Point a -> Point a -> [Point a] -> NonEmpty (Point a)
quickHull a b candidates =
  case candidates of
    [] -> a :| []
    p : ps ->
      let c = maximumBy (comparing clearance) (p :| ps)
       in quickHull a c (left a c) <> quickHull c b (left c b)
  where
    clearance q = crossP (b - a) (q - a)
    left x y = filter (\q -> crossP (y - x) (q - x) > zero) candidates

-- | Compute the convex hull without choosing a coordinate-ordered geometric pivot.
--
-- Duplicate, interior and non-extreme collinear points are discarded.
--
-- >>> convexHull square
-- ConvexHull [Point 1.0 1.0,Point 1.0 0.0,Point 0.0 0.0,Point 0.0 1.0]
-- >>> convexHull (Point 0 0 :| [Point 0.5 0.5, Point 1 1, Point 0 0] :: NonEmpty (Point Double))
-- ConvexHull [Point 1.0 1.0,Point 0.0 0.0]
-- >>> convexHull (Point 2 3 :| [Point 2 3] :: NonEmpty (Point Double))
-- ConvexHull [Point 2.0 3.0]
-- >>> convexHull square == convexHull (Point 0 1 :| [Point 0 0, Point 1 0, Point 1 1, Point 0.5 0.5])
-- True
-- >>> let cloud = Point (-2) (-1) :| [Point (-2) 1, Point 0 2, Point 3 1, Point 2 (-2), Point 0 0, Point 1 1, Point (-2) 0, Point 2 0] :: NonEmpty (Point Double)
-- >>> convexHull cloud
-- ConvexHull [Point 3.0 1.0,Point 2.0 (-2.0),Point (-2.0) (-1.0),Point (-2.0) 1.0,Point 0.0 2.0]
convexHull :: (Ord a, Multiplicative a, Subtractive a) => NonEmpty (Point a) -> ConvexHull a
convexHull points =
  case dedup points of
    unique@(_ :| []) -> ConvexHull' unique
    unique@(p :| _ : _) ->
      let a = furthest p unique
          b = furthest a unique
          candidates = toList unique
          side x y = filter (\q -> crossP (y - x) (q - x) > zero) candidates
       in ConvexHull' (quickHull a b (side a b) <> quickHull b a (side b a))

mapHull :: (Ord b, Multiplicative b, Subtractive b) => (Point a -> Point b) -> ConvexHull a -> ConvexHull b
mapHull f = convexHull . fmap f . vertices

liftHull2 :: (Ord a, Multiplicative a, Subtractive a) => (Point a -> Point a -> Point a) -> ConvexHull a -> ConvexHull a -> ConvexHull a
liftHull2 f a b = convexHull (liftA2 f (vertices a) (vertices b))

-- | Convex union of two hulls.
instance (Ord a, Multiplicative a, Subtractive a) => Semigroup (ConvexHull a) where
  a <> b = convexHull (vertices a <> vertices b)

-- | Minkowski addition, with the singleton origin as zero.
instance (Ord a, Multiplicative a, Subtractive a) => Additive (ConvexHull a) where
  (+) = liftHull2 (+)
  zero = ConvexHull' (pure zero)

instance (Ord a, Multiplicative a, Subtractive a) => Subtractive (ConvexHull a) where
  negate = mapHull negate

-- | Convex closure of componentwise Point multiplication, with a singleton one hull.
instance (Ord a, Multiplicative a, Subtractive a) => Multiplicative (ConvexHull a) where
  (*) = liftHull2 (*)
  one = ConvexHull' (pure one)

instance (Ord a, Divisive a, Subtractive a) => Divisive (ConvexHull a) where
  recip = mapHull recip

instance (Ord a, Multiplicative a, Subtractive a) => AdditiveAction (ConvexHull a) where
  type AdditiveScalar (ConvexHull a) = a
  h |+ a = mapHull (|+ a) h

instance (Ord a, Multiplicative a, Subtractive a) => SubtractiveAction (ConvexHull a) where
  h |- a = mapHull (|- a) h

-- | Scalar dilation of a convex hull.
instance (Ord a, Multiplicative a, Subtractive a) => MultiplicativeAction (ConvexHull a) where
  type Scalar (ConvexHull a) = a
  h |* a = mapHull (|* a) h

instance (Ord a, Divisive a, Subtractive a) => DivisiveAction (ConvexHull a) where
  h |/ a = mapHull (|/ a) h

-- | Affine images of hulls are hulls of the transformed vertices.
instance (Ord a, Multiplicative a, Subtractive a) => Affinity (ConvexHull a) a where
  transform t = mapHull (transform t)

-- | The support function: the greatest dot product with a direction.
--
-- >>> support (Point 1 0) squareHull
-- 1.0
-- >>> support (Point 1 1) (squareHull + convexHull (Point 2 3 :| []))
-- 7.0
-- >>> support (Point 1 0) (squareHull |* 3)
-- 3.0
-- >>> support (Point 1 0) (squareHull |* (-2)) == zero
-- True
-- >>> support (Point 1 0) (squareHull + convexHull (Point 0 0 :| [Point 2 0]))
-- 3.0
-- >>> support (Point 1 1) (convexHull (Point 0 0 :| [Point 2 0, Point 0 2] :: NonEmpty (Point Rational))) == 2
-- True
support :: (Ord a, Additive a, Multiplicative a) => Point a -> ConvexHull a -> a
support direction = maximum . fmap (dotP direction) . vertices

-- | Width of the projection onto a direction.
--
-- The direction need not have unit magnitude.
--
-- >>> projectionWidth (Point 1 0) squareHull
-- 1.0
-- >>> projectionWidth (Point 1 1) squareHull
-- 2.0
projectionWidth :: (Ord a, Multiplicative a, Subtractive a) => Point a -> ConvexHull a -> a
projectionWidth direction points = support direction points - support (negate direction) points

-- | Mean width in the plane, normalised so that a segment has its own length and a nonempty polygon has half its perimeter.
--
-- >>> meanWidthPlanar squareHull
-- 2.0
-- >>> meanWidthPlanar (convexHull (Point 0 0 :| [Point 3 4] :: NonEmpty (Point Double)))
-- 5.0
-- >>> meanWidthPlanar (convexHull (Point 2 3 :| [Point 2 3] :: NonEmpty (Point Double)))
-- 0.0
-- >>> meanWidthPlanar (squareHull + convexHull (Point 2 3 :| []))
-- 2.0
-- >>> meanWidthPlanar (squareHull |* 3)
-- 6.0
-- >>> meanWidthPlanar (negate squareHull)
-- 2.0
-- >>> zero + squareHull == squareHull
-- True
-- >>> squareHull * one == squareHull
-- True
-- >>> meanWidthPlanar (squareHull + convexHull (Point 0 0 :| [Point 2 0]))
-- 4.0
-- >>> meanWidthPlanar (squareHull * convexHull (Point 2 0 :| []))
-- 2.0
-- >>> meanWidthPlanar (squareHull * convexHull (Point 2 1 :| []))
-- 3.0
-- >>> meanWidthPlanar (squareHull |/ 2)
-- 1.0
-- >>> meanWidthPlanar (translate (Point 2 3) |. squareHull)
-- 2.0
meanWidthPlanar :: (ExpField a, Ord a) => ConvexHull a -> a
meanWidthPlanar h =
  case vertices h of
    _ :| [] -> zero
    a :| [b] -> magnitude (b - a)
    a :| b : rest ->
      let starts = a :| b : rest
          ends = b :| (rest <> [a])
       in sum (NE.zipWith (\u v -> magnitude (v - u)) starts ends) / (one + one)
