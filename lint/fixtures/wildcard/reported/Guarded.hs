-- A guarded wildcard is still a catch-all.
module Guarded (f) where

f :: Bool -> Maybe Int -> Int
f b m = case m of
  Just n -> n
  _
    | b -> 1
    | otherwise -> 0
