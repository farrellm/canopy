-- Every constructor named; wildcards inside patterns, a lambda's argument
-- and a signature's arguments are not alternatives; nor are a function's
-- only equation, guarded, and equations that name their constructors.
module Total (f, g, h, k) where

f :: Maybe (Int, Int) -> Int
f m = case m of
  Just (n, _) -> n
  Nothing -> 0

g ::
  a ->
  b ->
  [Int]
g _ _ = map (\_ -> 0) [1 :: Int]

h :: Int -> Int
h n
  | n > 0 = n
  | otherwise = 0

k :: Int -> [Int] -> Int
k _ [] = 0
k n (x : _) = n + x

-- A guard that names no constructor, with another after it, is no pattern.
guarded :: Maybe Int -> Int -> Int
guarded m k = case m of
  Just n
    | n == k -> negate n
    | otherwise -> n
  Nothing -> k
