module Interpolation
  ( Algorithm(..)
  , algorithmName
  , linearValue
  , newtonValue
  ) where

import Type (Point(..))

data Algorithm
  = AlgLinear
  | AlgNewton Int
  deriving (Eq, Show)

algorithmName :: Algorithm -> String
algorithmName AlgLinear      = "linear"
algorithmName (AlgNewton _)  = "newton"

linearValue :: [Point] -> Double -> Maybe Double
linearValue pts x = go pts
  where
    go (p1:p2:rest)
      | x < x1                 = Nothing
      | x <= x2 && x2 > x1     = Just (y1 + (y2 - y1) * (x - x1) / (x2 - x1))
      | otherwise              = go (p2:rest)
      where
        x1 = px p1
        y1 = py p1
        x2 = px p2
        y2 = py p2
    go _ = Nothing

newtonValue :: Int -> [Point] -> Double -> Maybe Double
newtonValue n pts x
  | n <= 0        = Nothing
  | length pts < n = Nothing
  | otherwise     = do
      window <- selectWindow n x pts
      pure (evalNewton window x)

selectWindow :: Int -> Double -> [Point] -> Maybe [Point]
selectWindow n x pts
  | length pts < n = Nothing
  | otherwise      = Just (take n (drop startIndex pts))
  where
    xs        = map px pts
    len       = length pts
    position  = length (takeWhile (<= x) xs)  
    half      = n `div` 2
    rawStart  = position - half
    maxStart  = len - n

    startIndex
      | rawStart < 0      = 0
      | rawStart > maxStart = maxStart
      | otherwise         = rawStart

evalNewton :: [Point] -> Double -> Double
evalNewton pts x = sum (zipWith basisTerm coeffs [0..])
  where
    xs     = map px pts
    ys     = map py pts
    coeffs = dividedDiffCoeffs xs ys

    basisTerm c k = c * product [ x - (xs !! j) | j <- [0 .. k - 1] ]

dividedDiffCoeffs :: [Double] -> [Double] -> [Double]
dividedDiffCoeffs xs ys = go ys 0
  where
    n = length xs

    go :: [Double] -> Int -> [Double]
    go [] _ = []
    go current@(c:_) level
      | level >= n = []
      | otherwise  =
          let next =
                [ (current !! (i + 1) - current !! i)
                    / (xs !! (i + level + 1) - xs !! i)
                | i <- [0 .. n - level - 2]
                ]
          in c : go next (level + 1)
