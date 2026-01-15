module Main (main) where

import Control.Monad (unless, zipWithM_)
import Test.HUnit
import qualified Test.QuickCheck as QC

import App (simulateSequential)
import Interpolation
import Type

main :: IO ()
main = runTestTTAndExit tests

(~=) :: Double -> Double -> Bool
(~=) a b = abs (a - b) < 1e-4

approxFailure :: String -> Double -> Double -> Assertion
approxFailure label expected actual =
  assertBool label (actual ~= expected)

assertApprox :: String -> Double -> Maybe Double -> Assertion
assertApprox label expected actual =
  case actual of
    Nothing -> assertFailure (label ++ ": expected a value, got Nothing")
    Just value -> approxFailure (label ++ ": expected " ++ show expected ++ ", got " ++ show value) expected value

assertNothing :: String -> Maybe Double -> Assertion
assertNothing label actual =
  case actual of
    Nothing -> pure ()
    Just value -> assertFailure (label ++ ": expected Nothing, got " ++ show value)

assertApproxPair :: String -> (Double, Double) -> (Double, Double) -> Assertion
assertApproxPair label (expectedX, expectedY) (actualX, actualY) = do
  approxFailure (label ++ " for x") expectedX actualX
  approxFailure (label ++ " for y") expectedY actualY

pointsLinear :: [Point]
pointsLinear =
  [ Point 0 0
  , Point 2 2
  ]

pointsNewton :: [Point]
pointsNewton =
  [ Point 0 0
  , Point 1 1
  , Point 2 4
  , Point 3 9
  ]

linearTests :: Test
linearTests = TestLabel "linear interpolation" $ TestCase $ do
  assertApprox "point inside" 1.0 (linearValue pointsLinear 1)
  assertApprox "left boundary" 0.0 (linearValue pointsLinear 0)
  assertApprox "right boundary" 2.0 (linearValue pointsLinear 2)
  assertNothing "no segment" (linearValue pointsLinear (-1))

newtonTests :: Test
newtonTests = TestLabel "newton interpolation" $ TestCase $ do
  assertNothing "not enough points" (newtonValue 5 pointsNewton 1.5)
  assertApprox "quadratic function" 2.25 (newtonValue 4 pointsNewton 1.5)
  assertApprox "value at node" 9.0 (newtonValue 4 pointsNewton 3)

qcTest :: String -> QC.Property -> Test
qcTest label prop = TestLabel label $ TestCase $ do
  result <- QC.quickCheckWithResult QC.stdArgs { QC.chatty = False } prop
  unless (QC.isSuccess result) $ assertFailure (QC.output result)

-- generator for a linear interval and a linear function

genLineCase :: QC.Gen (Double, Double, Double, Double, Double)
genLineCase = do
  x1 <- QC.choose (-10.0, 10.0)
  dx <- QC.choose (1e-3, 5.0)
  a <- QC.choose (-5.0, 5.0)
  b <- QC.choose (-5.0, 5.0)
  t <- QC.choose (0.0, 1.0)
  pure (x1, dx, a, b, t)

prop_linearInterpolatesLine :: QC.Property
prop_linearInterpolatesLine = QC.forAll genLineCase $ \(x1, dx, a, b, t) ->
  let x2 = x1 + dx
      x = x1 + t * dx
      y1 = a * x1 + b
      y2 = a * x2 + b
      expected = a * x + b
      actual = linearValue [Point x1 y1, Point x2 y2] x
  in case actual of
       Nothing -> QC.counterexample "linearValue returned Nothing" False
       Just value -> QC.counterexample ("expected " ++ show expected ++ ", got " ++ show value) (value ~= expected)

prop_linearOutside :: QC.Property
prop_linearOutside = QC.forAll genLineCase $ \(x1, dx, a, b, _) ->
  let x2 = x1 + dx
      y1 = a * x1 + b
      y2 = a * x2 + b
      outsideLeft = x1 - dx
      outsideRight = x2 + dx
      pts = [Point x1 y1, Point x2 y2]
  in QC.conjoin
       [ QC.counterexample "value to the left" (linearValue pts outsideLeft == Nothing)
       , QC.counterexample "value to the right" (linearValue pts outsideRight == Nothing)
       ]

genNewtonCase :: QC.Gen (Int, [Point], Double, [Double])
genNewtonCase = do
  n <- QC.chooseInt (2, 5)
  x0 <- QC.choose (-10.0, 10.0)
  deltas <- QC.vectorOf (n - 1) (QC.choose (1e-3, 3.0))
  let xs = scanl (+) x0 deltas
  coeffs <- QC.vectorOf n (QC.choose (-3.0, 3.0))
  let polyValue x = sum [c * (x ** fromIntegral i) | (c, i) <- zip coeffs [0 ..]]
      pts = [Point x (polyValue x) | x <- xs]
  xtest <- QC.choose (-10.0, 10.0)
  pure (n, pts, xtest, coeffs)

prop_newtonMatchesPolynomial :: QC.Property
prop_newtonMatchesPolynomial = QC.forAll genNewtonCase $ \(n, pts, xtest, coeffs) ->
  let polyValue x = sum [c * (x ** fromIntegral i) | (c, i) <- zip coeffs [0 ..]]
      expected = polyValue xtest
      actual = newtonValue n pts xtest
  in case actual of
       Nothing -> QC.counterexample "newtonValue returned Nothing" False
       Just value -> QC.counterexample ("expected " ++ show expected ++ ", got " ++ show value) (value ~= expected)

tests :: Test
tests = TestList
  [ linearTests
  , newtonTests
  , qcTest "linear interpolates affine line" prop_linearInterpolatesLine
  , qcTest "linear outside interval" prop_linearOutside
  , qcTest "newton matches polynomial" prop_newtonMatchesPolynomial
  , simultaneousAlgorithmsTest
  ]

simultaneousAlgorithmsTest :: Test
simultaneousAlgorithmsTest = TestLabel "simultaneous algorithms" $ TestCase $ do
  let pts =
        [ Point 0 0
        , Point 1 1
        , Point 2 4
        , Point 3 9
        ]
      outputs = simulateSequential 0.5 [AlgLinear, AlgNewton 4] pts
      linearOutputs = [ (x, y) | (AlgLinear, x, y) <- outputs ]
      newtonOutputs = [ (x, y) | (AlgNewton _, x, y) <- outputs ]
      expectedLinear =
        [ (0.0, 0.0)
        , (0.5, 0.5)
        , (1.0, 1.0)
        , (1.5, 2.5)
        , (2.0, 4.0)
        , (2.5, 6.5)
        , (3.0, 9.0)
        ]
      expectedNewton =
        [ (0.0, 0.0)
        , (0.5, 0.25)
        , (1.0, 1.0)
        , (1.5, 2.25)
        , (2.0, 4.0)
        , (2.5, 6.25)
        , (3.0, 9.0)
        ]
  assertEqual "linear algorithm produced the correct number of values" (length expectedLinear) (length linearOutputs)
  assertEqual "Newton's algorithm produced the correct number of values" (length expectedNewton) (length newtonOutputs)
  zipWithM_ (assertApproxPair "linear algorithm") expectedLinear linearOutputs
  zipWithM_ (assertApproxPair "Newton's algorithm") expectedNewton newtonOutputs