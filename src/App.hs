module App
  ( Options(..)
  , AlgoState(..)
  , Output
  , parseArgs
  , initialAlgoStates
  , advanceAlgorithms
  , simulateSequential
  , formatLine
  ) where

import Interpolation (Algorithm(..), algorithmName, linearValue, newtonValue)
import Text.Read (readMaybe)
import Type (Point(..))
import Data.Maybe

data Options = Options
  { optStep       :: Double
  , optAlgorithms :: [Algorithm]
  } deriving (Show)


data AlgoState = AlgoState
  { stAlgorithm :: Algorithm
  , stNextX     :: Maybe Double
  } deriving (Eq, Show)

type Output = (Algorithm, Double, Double)

parseArgs :: [String] -> Either String Options
parseArgs args =
  case parse args defaultOptions of
    Left err   -> Left err
    Right opts -> validate opts
  where
    defaultOptions :: Options
    defaultOptions = Options { optStep = 1.0, optAlgorithms = [] }

    parse :: [String] -> Options -> Either String Options
    parse [] opts = Right opts

    parse ("--linear":rest) opts =
      parse rest (addAlgorithm AlgLinear opts)

    parse ("--newton":value:rest) opts =
      case readMaybe value of
        Just n | n >= 2 -> parse rest (addAlgorithm (AlgNewton n) opts)
        _               -> Left "--newton expects an integer >= 2"

    parse ["--newton"] _ =
      Left "--newton expects a parameter"

    parse ("--step":value:rest) opts =
      case readMaybe value of
        Just s | s > 0  -> parse rest (opts { optStep = s })
        _               -> Left "--step expects a positive number"

    parse ["--step"] _ =
      Left "--step expects a parameter"

    parse ("-h":_) _      = Left ""
    parse ("--help":_) _  = Left ""

    parse (unknown:_) _ =
      Left ("Unknown argument: " ++ unknown)

    addAlgorithm :: Algorithm -> Options -> Options
    addAlgorithm alg opts
      | alg `elem` optAlgorithms opts = opts
      | otherwise =
          opts { optAlgorithms = optAlgorithms opts ++ [alg] }

    validate :: Options -> Either String Options
    validate opts
      | null (optAlgorithms opts) = Left "You must choose at least one algorithm (e.g. --linear)."
      | optStep opts <= 0         = Left "Step must be a positive number."
      | otherwise                 = Right opts

initialAlgoStates :: [Algorithm] -> [AlgoState]
initialAlgoStates algs = [AlgoState alg Nothing | alg <- algs]

advanceAlgorithms :: Double -> [Point] -> [AlgoState] -> ([AlgoState], [Output])
advanceAlgorithms step pts = foldr go ([], [])
  where
    go st (statesAcc, outAcc) =
      let (st', out') = advanceOne step pts st
      in (st' : statesAcc, out' ++ outAcc)

advanceOne :: Double -> [Point] -> AlgoState -> (AlgoState, [Output])
advanceOne _ [] st = (st, [])
advanceOne step pts (AlgoState alg nextX) =
  let firstX = px (head pts)
      lastX  = px (last pts)

      startX = Data.Maybe.fromMaybe firstX nextX

      loop :: Double -> [Output] -> (AlgoState, [Output])
      loop current acc
        | current > lastX = (AlgoState alg (Just current), reverse acc)
        | otherwise =
        case evalAlgorithm alg pts current of
                    Nothing ->
                        (AlgoState alg (Just current), reverse acc)
                    Just y  ->
                        loop (current + step) ((alg, current, y) : acc)
        in loop startX []

evalAlgorithm :: Algorithm -> [Point] -> Double -> Maybe Double
evalAlgorithm AlgLinear      = linearValue
evalAlgorithm (AlgNewton n)  = newtonValue n

formatLine :: Algorithm -> Double -> Double -> String
formatLine alg x y = algorithmName alg ++ ": " ++ show x ++ " " ++ show y

simulateSequential :: Double -> [Algorithm] -> [Point] -> [Output]
simulateSequential step algs = go [] (initialAlgoStates algs)
    where
        go :: [Point] -> [AlgoState] -> [Point] -> [Output]
        go _ _ [] = []
        go seen states (p:rest) =
            let seen'             = seen ++ [p]
                (states', output) = advanceAlgorithms step seen' states
            in output ++ go seen' states' rest
