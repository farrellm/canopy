-- A pattern of wildcards alone matches anything.
module Tuple (f) where

f :: (Maybe Int, Bool) -> Int
f m = case m of
  (Just n, True) -> n
  (_, _) -> 0
