-- On one line after \case.
module LambdaCase (f) where

f :: Maybe Int -> Int
f = \case _ -> 0
