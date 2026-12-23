-- A function's last equation.
module Equation (f) where

f :: Maybe Int -> Int
f (Just n) = n
f _ = 0
