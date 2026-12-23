-- A wildcard alternative handles a new constructor silently.
module Wildcard (f) where

f :: Maybe Int -> Int
f m = case m of
  Just n -> n
  _ -> 0
