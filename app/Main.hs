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
      (methods, width, step) <- either (die . (++ "\n" ++ usage)) pure (options [] 4 1 args)
      hSetBuffering stdout LineBuffering
      first <- readPoint 1
      case first of
        Nothing -> die "empty input"
        Just point -> loop 2 (fst point) [(method, start method width step point) | method <- methods]

usage :: String
usage = "my_lab3 [--linear] [--newton] [--lagrange] [--forward] [--backward] [--step STEP] [-n WINDOW]"

options :: [Method] -> Int -> Rational -> [String] -> Either String ([Method], Int, Rational)
options methods width step [] = Right (if null methods then [Linear] else nub (reverse methods), width, step)
options methods width step (flag : rest) = case flag of
  "--linear" -> select Linear
  "--newton" -> select Newton
  "--lagrange" -> select Lagrange
  "--forward" -> select Forward
  "--backward" -> select Backward
  "--step" -> case rest of
    value : more | Just next <- number value, next > 0 -> options methods width next more
    _ -> Left "--step requires a positive number"
  "-n" -> case rest of
    value : more | Just next <- readMaybe value, next >= 2 -> options methods next step more
    _ -> Left "-n requires an integer of at least 2"
  _ -> Left ("unknown option: " ++ flag)
  where
    select method = options (method : methods) width step rest

number :: String -> Maybe Rational
number input = case readSigned readFloat input of
  [(value, "")] -> Just value
  _ -> Nothing

readPoint :: Int -> IO (Maybe Point)
readPoint lineNumber = do
  ended <- isEOF
  if ended
    then pure Nothing
    else do
      input <- getLine
      case words (map (\c -> if c == ';' then ' ' else c) input) of
        [x, y] | Just px <- number x, Just py <- number y -> pure (Just (px, py))
        _ -> die ("invalid point on line " ++ show lineNumber)

loop :: Int -> Rational -> [(Method, Window)] -> IO ()
loop lineNumber previous windows = do
  incoming <- readPoint lineNumber
  case incoming of
    Nothing -> mapM_ (\(method, window) -> either die (emit method) (finish window)) windows
    Just point
      | fst point <= previous -> die "input x values must be strictly increasing"
      | otherwise -> do
          updated <- mapM (advance point) windows
          loop (lineNumber + 1) (fst point) updated

advance :: Point -> (Method, Window) -> IO (Method, Window)
advance point (method, window) = do
  (next, output) <- either die pure (push point window)
  emit method output
  pure (method, next)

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
