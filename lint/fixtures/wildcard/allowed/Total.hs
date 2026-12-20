-- Every constructor named; wildcards inside patterns, a lambda's argument
-- and a signature's arguments are not alternatives.
module Total (f, g) where

f :: Maybe (Int, Int) -> Int
f m = case m of
  Just (n, _) -> n
  Nothing -> 0

g ::
  a ->
  b ->
  [Int]
g _ _ = map (\_ -> 0) [1 :: Int]
