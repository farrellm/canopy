-- So does a named one.
module As (f) where

f :: Maybe Int -> Int
f m = case m of
  Just n -> n
  other@_ -> length other
