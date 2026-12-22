module Main (main) where

import Control.Monad (forM_)
import Interpolation
import System.Exit (die)

main :: IO ()
main = do
  let linear = start Linear 4 (7 / 10) (0, 0)
  (first, prefix) <- checked (push (1, 1) linear)
  expect "linear prefix" [(0, 0), (7 / 10, 7 / 10)] prefix
  (second, middle) <- checked (push (2, 2) first)
  expect "linear grid continues" [(14 / 10, 14 / 10)] middle
  expect "linear EOF has no duplicates" (Right []) (finish second)

  forM_ [Newton, Lagrange, Forward, Backward] $ \method -> do
    let initial = start method 4 (1 / 2) (0, 0)
    (a, outA) <- checked (push (1, 1) initial)
    (b, outB) <- checked (push (2, 4) a)
    (c, outC) <- checked (push (3, 9) b)
    (d, outD) <- checked (push (4, 16) c)
    tailPoints <- checked (finish d)
    expect "wait for full window" [] (outA ++ outB)
    expect "first window emits before EOF" (squareGrid 0 2) outC
    expect "next window emits central interval" (squareGrid (5 / 2) 3) outD
    expect "EOF finishes tail" (squareGrid (7 / 2) 4) tailPoints

  forM_ [Newton, Lagrange] $ \method -> do
    let initial = start method 3 1 (0, 0)
    (a, _) <- checked (push (1, 1) initial)
    (b, out) <- checked (push (4, 16) a)
    tailPoints <- checked (finish b)
    expect "uneven nodes" [(x, x * x) | x <- [0 .. 4]] (out ++ tailPoints)

  (irregular, _) <- checked (push (1, 1) (start Forward 3 1 (0, 0)))
  case push (4, 16) irregular of
    Left _ -> pure ()
    Right _ -> die "finite differences accepted uneven nodes"
  case finish (start Newton 4 1 (0, 0)) of
    Left _ -> pure ()
    Right _ -> die "accepted incomplete window"
  putStrLn "All interpolation tests passed"

squareGrid :: Rational -> Rational -> [Point]
squareGrid first lastX = [(x, x * x) | x <- [first, first + 1 / 2 .. lastX]]

checked :: Either String a -> IO a
checked = either die pure

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect name expected actual =
  if expected == actual
    then pure ()
    else die (name ++ ": expected " ++ show expected ++ ", got " ++ show actual)
