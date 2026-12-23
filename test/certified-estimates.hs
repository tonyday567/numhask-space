{-# LANGUAGE RebindableSyntax #-}

module Main where

import Control.Monad (unless)
import NumHask.Data.Positive
import NumHask.Prelude
import NumHask.Space.Ball
import NumHask.Space.Range
import System.Exit (exitFailure)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") <> label)
  pure ok

interval :: Rational -> Rational -> Ball Rational
interval = fromEndpoints

ballEndpoints :: Bool
ballEndpoints =
  let b = interval (-2) 3
   in endpoints b == Range (-2) 3
        && memberBall (-2) b
        && memberBall 3 b
        && containsBall b (exactBall 0)
        && endpoints (widenBall (positive 1) b) == Range (-3) 4

ballAdditionAndNegation :: Bool
ballAdditionAndNegation =
  endpoints (interval 1 2 + interval 3 5) == Range 4 7
    && endpoints (negate (interval (-2) 3)) == Range (-3) 2

ballMultiplication :: Bool
ballMultiplication =
  endpoints (interval (-2) 3 * interval (-4) 5) == Range (-12) 15

ballMultiplicationDistributesOverHull :: Bool
ballMultiplicationDistributesOverHull =
  let a = interval (-2) 3
      b = interval (-5) (-1)
      c = interval 2 4
   in a * (b \/ c) == (a * b) \/ (a * c)

ballAbsoluteValue :: Bool
ballAbsoluteValue =
  endpoints (absBall (interval (-2) 3)) == Range 0 3
    && endpoints (absBall (interval (-3) (-2))) == Range 2 3
    && endpoints (absBall (interval 2 3)) == Range 2 3

ballReciprocal :: Bool
ballReciprocal =
  fmap endpoints (recipBall (interval 2 4)) == Just (Range 0.25 0.5)
    && fmap endpoints (recipBall (interval (-4) (-2))) == Just (Range (-0.5) (-0.25))
    && isNothing (recipBall (interval (-1) 2))

ballHullAndIntersection :: Bool
ballHullAndIntersection =
  let a = interval 0 2
      b = interval 1 3
      c = interval 4 5
   in endpoints (hullBall a b) == Range 0 3
        && fmap endpoints (intersectionBall a b) == Just (Range 1 2)
        && isNothing (intersectionBall a c)

-- Table 3, with each summed component kept as an exact Rational Ball. The two
-- decimal rows are 0.30 and 19.76 ppm; compound rows are expanded.
table3Contributions :: [Ball Rational]
table3Contributions =
  exactBall
    <$> [ 0.30,
          25,
          4,
          90,
          23,
          69,
          11,
          1,
          19.76,
          27,
          7,
          1.50
        ]

table3ExactEstimate :: Ball Rational
table3ExactEstimate = sum (absBall <$> table3Contributions)

reportedEstimatePpm :: Positive Rational
reportedEstimatePpm = positive (fromIntegral (ceiling (centre table3ExactEstimate)))

allowancePpm :: Positive Rational
allowancePpm = positive 405

remainingPpm :: Positive Rational
remainingPpm = allowancePpm ∸ reportedEstimatePpm

wronglyAddedEstimatePpm :: Positive Rational
wronglyAddedEstimatePpm = allowancePpm + reportedEstimatePpm

table3ExactSum :: Bool
table3ExactSum =
  centre table3ExactEstimate == 6964 :% 25
    && radius table3ExactEstimate == zero

table3RoundedEstimate :: Bool
table3RoundedEstimate = reportedEstimatePpm == positive 279

table3BudgetAndMonus :: Bool
table3BudgetAndMonus =
  reportedEstimatePpm < allowancePpm
    && remainingPpm == positive 126

-- This is deliberately wrong accounting: an allowance is not an estimate.
-- Adding it consumes all headroom instead of deriving the 126 ppm remainder.
negativeControlAllowanceAdded :: Bool
negativeControlAllowanceAdded =
  wronglyAddedEstimatePpm == positive 684
    && allowancePpm ∸ wronglyAddedEstimatePpm == zero
    && allowancePpm ∸ wronglyAddedEstimatePpm /= remainingPpm

main :: IO ()
main = do
  results <-
    sequence
      [ check "Ball endpoints, membership, containment and widening" ballEndpoints,
        check "Ball addition and negation" ballAdditionAndNegation,
        check "Ball multiplication considers every endpoint product" ballMultiplication,
        check "Ball multiplication distributes over hull" ballMultiplicationDistributesOverHull,
        check "Ball absolute value handles positive, negative and crossing intervals" ballAbsoluteValue,
        check "Ball reciprocal excludes intervals containing zero" ballReciprocal,
        check "Ball hull joins and disjoint intersection returns Nothing" ballHullAndIntersection,
        check "Table 3 absolute entries sum exactly to 6964/25 = 278.56 ppm" table3ExactSum,
        check "Table 3 exact sum rounds up to the reported 279 ppm" table3RoundedEstimate,
        check "279 ppm is below 405 ppm and Monus derives 126 ppm" table3BudgetAndMonus,
        check "negative control: adding allowance gives 684 ppm and zero room" negativeControlAllowanceAdded
      ]
  unless (and results) exitFailure
  putStrLn "All certified-estimates witnesses passed."
