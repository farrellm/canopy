module Main (main) where

import Bench.Canopy.Child qualified
import Test.Tasty.Bench (bgroup, defaultMain)

main :: IO ()
main = defaultMain [bgroup "canopy" [Bench.Canopy.Child.benchmarks, Bench.Canopy.Child.throughput]]
