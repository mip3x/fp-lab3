module Interpolation
  ( Point,
    Method (..),
    Window,
    start,
    push,
    finish,
  )
where

type Point = (Rational, Rational)

data Method = Linear | Newton | Lagrange | Forward | Backward
  deriving (Eq)

-- Each method tracks its own next grid point and its latest input window.
data Window = Window Method Int Rational Rational [Point]

start :: Method -> Int -> Rational -> Point -> Window
start method width step point =
  Window method (if method == Linear then 2 else width) step (fst point) [point]

push :: Point -> Window -> Either String (Window, [Point])
push point (Window method width step next points)
  | length updated < width = Right (window next, [])
  | otherwise = do
      curve <- polynomial method updated
      let -- Use the right middle node for an even-sized window.
          limit = fst (updated !! (width `div` 2))
          output = sample curve step next limit
          following = next + fromInteger (floor ((limit - next) / step) + 1) * step
      pure (window (max next following), output)
  where
    updated = (if length points == width then drop 1 points else points) ++ [point]
    window x = Window method width step x updated

finish :: Window -> Either String [Point]
finish (Window method width step next points)
  | length points < width = Left "not enough input points for the selected window"
  | otherwise = do
      curve <- polynomial method points
      pure (sample curve step next (fst (last points)))

sample :: (Rational -> Rational) -> Rational -> Rational -> Rational -> [Point]
sample curve step first limit =
  [(x, curve x) | x <- takeWhile (<= limit) [first, first + step ..]]

polynomial :: Method -> [Point] -> Either String (Rational -> Rational)
polynomial Linear [(x0, y0), (x1, y1)] =
  Right (\x -> y0 + (x - x0) * (y1 - y0) / (x1 - x0))
polynomial Linear _ = Left "linear interpolation requires two points"
polynomial Newton points = Right (newton points)
polynomial Lagrange points = Right (lagrange points)
polynomial Forward points = finiteNewton points
polynomial Backward points = finiteNewton (reverse points)

newton :: [Point] -> Rational -> Rational
newton points = evaluate xs (coefficients 1 (map snd points))
  where
    xs = map fst points
    coefficients order (value : rest) =
      value : coefficients (order + 1) (zipWith (/) (zipWith (-) rest (value : rest)) distances)
      where
        distances = zipWith (-) (drop order xs) xs
    coefficients _ [] = []

evaluate :: [Rational] -> [Rational] -> Rational -> Rational
evaluate nodes coefficients x =
  foldr (\(node, coefficient) total -> coefficient + (x - node) * total) 0 (zip nodes coefficients)

lagrange :: [Point] -> Rational -> Rational
lagrange points x =
  sum [y * product [(x - other) / (node - other) | (other, _) <- points, other /= node] | (node, y) <- points]

-- Reversing the window gives backward differences with a negative spacing.
finiteNewton :: [Point] -> Either String (Rational -> Rational)
finiteNewton points@((first, _) : (second, _) : _)
  | any (/= spacing) (zipWith (-) (drop 1 xs) xs) =
      Left "forward and backward Newton require equally spaced x values"
  | otherwise = Right (evaluate xs coefficients)
  where
    xs = map fst points
    spacing = second - first
    coefficients = zipWith (/) (differences (map snd points)) (scanl (*) 1 [spacing * k | k <- [1 ..]])
    differences [] = []
    differences (value : rest) = value : differences (zipWith (-) rest (value : rest))
finiteNewton _ = Left "finite differences require at least two points"
