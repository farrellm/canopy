-- A bare variable is a catch-all too.
module Variable (f) where

f :: Maybe Int -> Int
f m = case m of
  Just n -> n
  other -> length other
