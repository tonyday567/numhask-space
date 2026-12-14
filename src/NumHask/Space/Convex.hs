{-# LANGUAGE RebindableSyntax #-}

-- | Exact convex geometry for finite nonempty sets of planar points.
module NumHask.Space.Convex
  ( convexHull,
    support,
    projectionWidth,
    meanWidthPlanar,
  )
where

import Data.List (nub, sortBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ord (comparing)
import NumHask.Prelude
import NumHask.Space.Point (Point (..), crossP, dotP)

-- $setup
-- >>> :m -Prelude
-- >>> :set -XRebindableSyntax
-- >>> import Data.List.NonEmpty (NonEmpty (..))
-- >>> import NumHask.Prelude
-- >>> import NumHask.Space
-- >>> let square = Point 0 0 :| [Point 1 0, Point 1 1, Point 0 1, Point 0.5 0.5, Point 0 0] :: NonEmpty (Point Double)

-- | Vertices of the convex hull in counter-clockwise order, without a repeated closing vertex.
--
-- Duplicate, interior and non-extreme collinear points are discarded.
--
-- >>> convexHull square
-- [Point 1.0 1.0,Point 1.0 0.0,Point 0.0 0.0,Point 0.0 1.0]
-- >>> convexHull (Point 0 0 :| [Point 0.5 0.5, Point 1 1, Point 0 0] :: NonEmpty (Point Double))
-- [Point 1.0 1.0,Point 0.0 0.0]
-- >>> convexHull (Point 2 3 :| [Point 2 3] :: NonEmpty (Point Double))
-- [Point 2.0 3.0]
convexHull :: (Ord a, Multiplicative a, Subtractive a) => NonEmpty (Point a) -> [Point a]
convexHull points
  | length unique <= 1 = unique
  | otherwise = dropLast (build unique) <> dropLast (build (reverse unique))
  where
    unique = nub (sortBy (comparing (\(Point x y) -> (x, y))) (toList points))
    build = foldl' add []
    add hull p =
      case hull of
        q : r : rest
          | crossP (q - r) (p - q) <= zero -> add (r : rest) p
        _ -> p : hull
    dropLast [] = []
    dropLast [_] = []
    dropLast (x : xs) = x : dropLast xs

-- | The support function of the points' convex hull: the greatest dot product with a direction.
--
-- >>> support (Point 1 0) square
-- 1.0
-- >>> support (Point 1 1) ((+ Point 2 3) <$> square)
-- 7.0
support :: (Ord a, Additive a, Multiplicative a) => Point a -> NonEmpty (Point a) -> a
support direction = maximum . fmap (dotP direction)

-- | Width of the projection onto a direction.
--
-- The direction need not have unit magnitude.
--
-- >>> projectionWidth (Point 1 0) square
-- 1.0
-- >>> projectionWidth (Point 1 1) square
-- 2.0
projectionWidth :: (Ord a, Multiplicative a, Subtractive a) => Point a -> NonEmpty (Point a) -> a
projectionWidth direction points = support direction points - support (negate direction) points

-- | Mean width in the plane, normalised so that a segment has its own length and a nonempty polygon has half its perimeter.
--
-- >>> meanWidthPlanar square
-- 2.0
-- >>> meanWidthPlanar (Point 0 0 :| [Point 3 4] :: NonEmpty (Point Double))
-- 5.0
-- >>> meanWidthPlanar (Point 2 3 :| [Point 2 3] :: NonEmpty (Point Double))
-- 0.0
-- >>> meanWidthPlanar ((+ Point 2 3) <$> square)
-- 2.0
-- >>> meanWidthPlanar ((|* 3) <$> square)
-- 6.0
meanWidthPlanar :: (ExpField a, Ord a) => NonEmpty (Point a) -> a
meanWidthPlanar points =
  case convexHull points of
    [] -> zero
    [_] -> zero
    [a, b] -> magnitude (b - a)
    hull -> sum (zipWith (\a b -> magnitude (b - a)) hull (rotate hull)) / (one + one)
  where
    rotate [] = []
    rotate (x : xs) = xs <> [x]
