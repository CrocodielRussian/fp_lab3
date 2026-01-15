module Main (main) where

import App
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, isEOF, stderr)
import Text.Read (readMaybe)
import Type (Point(..))

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr err
      printUsage
      exitFailure
    Right opts ->
      runProgram opts

runProgram :: Options -> IO ()
runProgram opts = loop [] (initialAlgoStates (optAlgorithms opts))
  where
    step :: Double
    step = optStep opts

    loop :: [Point] -> [AlgoState] -> IO ()
    loop points states = do
      eof <- isEOF
      if eof
        then do
          let outputs = snd (advanceAlgorithms step points states)
          mapM_ (putStrLn . renderLine) outputs
        else do
          line <- getLine
          case parsePoint line of
            Left err -> do
              hPutStrLn stderr err
              exitFailure
            Right Nothing ->
              loop points states
            Right (Just p) ->
              if not (isOrdered points p)
                then do
                  hPutStrLn stderr "Input points must be sorted by increasing x."
                  exitFailure
                else do
                  let points' = points ++ [p]
                      (states', outputs) = advanceAlgorithms step points' states
                  mapM_ (putStrLn . renderLine) outputs
                  loop points' states'

    isOrdered :: [Point] -> Point -> Bool
    isOrdered [] _ = True
    isOrdered xs p = px p > px (last xs)

    renderLine :: Output -> String
    renderLine (alg, x, y) = formatLine alg x y

parsePoint :: String -> Either String (Maybe Point)
parsePoint raw =
  case words (map replaceDelim raw) of
    [] ->
      Right Nothing
    [sx, sy] ->
      case (readMaybe sx, readMaybe sy) of
        (Just x, Just y) -> Right (Just (Point x y))
        _                -> Left ("Unable to parse point: " ++ raw)
    _ ->
      Left ("Invalid line format: " ++ raw)
  where
    replaceDelim :: Char -> Char
    replaceDelim ';' = ' '
    replaceDelim c   = c

printUsage :: IO ()
printUsage = do
  putStrLn "Usage: interpolation [--linear] [--newton N] [--step S]"
  putStrLn "  --linear        linear interpolation"
  putStrLn "  --newton N      Newton interpolation using N points (N >= 2)"
  putStrLn "  --step S        X-axis step (positive number, default 1.0)"
