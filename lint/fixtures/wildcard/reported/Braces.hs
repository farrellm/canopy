-- In explicit layout.
module Braces (f) where

f :: Maybe Int -> Int
f m = case m of Just n -> n; _ -> 0
