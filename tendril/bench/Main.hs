module Main (main) where

import Bench.Tendril.Edit qualified
import Bench.Tendril.Render qualified
import Test.Tasty.Bench (bgroup, defaultMain)

main :: IO ()
main = defaultMain [bgroup "tendril" [Bench.Tendril.Edit.benchmarks, Bench.Tendril.Render.benchmarks]]
