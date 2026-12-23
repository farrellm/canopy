{-# LANGUAGE LambdaCase #-}

-- An alternative of several arguments.
module LambdaCases (f) where

f :: Maybe Int -> Maybe Int -> Int
f = \cases
  (Just a) (Just b) -> a + b
  _ _ -> 0
