module Main (main) where

import Data.List (nub)
import Interpolation
import Numeric (readFloat, readSigned)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (BufferMode (LineBuffering), hSetBuffering, isEOF, stdout)
import Text.Read (readMaybe)

main :: IO ()
main = do
  args <- getArgs
  if args == ["--help"]
    then putStrLn usage
    else do
      (methods, width, step) <-
        case options [] 4 1 args of
          Left message -> die (message ++ "\n" ++ usage)
          Right config -> pure config
      hSetBuffering stdout LineBuffering
      first <- readPoint 1
      case first of
        Nothing -> die "empty input"
        Just point -> loop 2 (fst point) [(method, start method width step point) | method <- methods]

usage :: String
usage = "my_lab3 [--linear] [--newton] [--lagrange] [--forward] [--backward] [--step STEP] [-n WINDOW]"

options :: [Method] -> Int -> Rational -> [String] -> Either String ([Method], Int, Rational)
options methods width step [] = Right (if null methods then [Linear] else nub (reverse methods), width, step)
options methods width step (flag : rest) =
  case flag of
    "--linear" -> select Linear
    "--newton" -> select Newton
    "--lagrange" -> select Lagrange
    "--forward" -> select Forward
    "--backward" -> select Backward
    "--step" ->
      let invalidStep = Left "--step requires a positive number"
       in case rest of
            value : more ->
              case number value of
                Just next | next > 0 -> options methods width next more
                _ -> invalidStep
            [] -> invalidStep
    "-n" ->
      let invalidWidth = Left "-n requires an integer of at least 2"
       in case rest of
            value : more ->
              case readMaybe value of
                Just next | next >= 2 -> options methods next step more
                _ -> invalidWidth
            [] -> invalidWidth
    _ -> Left ("unknown option: " ++ flag)
  where
    select method = options (method : methods) width step rest

number :: String -> Maybe Rational
number input =
  case readSigned readFloat input of
    [(value, "")] -> Just value
    _ -> Nothing

readPoint :: Int -> IO (Maybe Point)
readPoint lineNumber = do
  ended <- isEOF
  if ended
    then pure Nothing
    else do
      input <- getLine
      let invalidPoint = die ("invalid point on line " ++ show lineNumber)
      case words (map (\c -> if c == ';' then ' ' else c) input) of
        [x, y] ->
          case (number x, number y) of
            (Just px, Just py) -> pure (Just (px, py))
            _ -> invalidPoint
        _ -> invalidPoint

loop :: Int -> Rational -> [(Method, Window)] -> IO ()
loop lineNumber previous windows = do
  incoming <- readPoint lineNumber
  case incoming of
    Nothing ->
      mapM_
        ( \(method, window) ->
            case finish window of
              Left message -> die message
              Right points -> emit method points
        )
        windows
    Just point
      | fst point <= previous -> die "input x values must be strictly increasing"
      | otherwise -> do
          updated <- mapM (advance point) windows
          loop (lineNumber + 1) (fst point) updated

advance :: Point -> (Method, Window) -> IO (Method, Window)
advance point (method, window) =
  case push point window of
    Left message -> die message
    Right (updatedWindow, output) -> do
      emit method output
      pure (method, updatedWindow)

emit :: Method -> [Point] -> IO ()
emit method = mapM_ (\(x, y) -> putStrLn (label method ++ ": " ++ decimal x ++ " " ++ decimal y))
  where
    decimal value = show (fromRational value :: Double)

label :: Method -> String
label Linear = "linear"
label Newton = "newton"
label Lagrange = "lagrange"
label Forward = "forward"
label Backward = "backward"
