{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The state operators over @effectful@'s static local state (DESIGN.md
-- §2.7): 'use', '.=', '%=', and 'zoomMaybe' with its
-- targets present and absent.
module Test.Canopy.Optics (tests) where

import Canopy.Optics (use, zoomMaybe, (%=), (.=))
import Effectful (runPureEff)
import Effectful.State.Static.Local (get, gets, modify, put, runState)
import Optics (Lens', makeFieldLabelsNoPrefix, makePrismLabels, (%))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

data Phase
  = Idle
  | Running Int
  | Paused Job
  deriving stock (Eq, Show)

data Job = Job
  { done :: Int,
    notes :: [Text]
  }
  deriving stock (Eq, Show)

data S = S
  { count :: Int,
    phase :: Phase
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''S
makeFieldLabelsNoPrefix ''Job
makePrismLabels ''Phase

-- A named optic: its type says the state is an 'S'.
countL :: Lens' S Int
countL = #count

tests :: TestTree
tests =
  testGroup
    "Canopy.Optics"
    [ testCase "use reads, .= sets and %= modifies through a label" $ do
        let (r, s) = runPureEff . runState (S 1 Idle) $ do
              a <- use #count
              #count .= 10
              #count %= (+ a)
              use #count
        (r, s) @?= (11, S 11 Idle),
      testCase "an optic of a known type names the state itself" $ do
        let (r, s) = runPureEff . runState (S 1 Idle) $ do
              countL .= 4
              countL %= (* 3)
              use countL
        (r, s) @?= (12, S 12 Idle),
      testCase "zoomMaybe runs on a target that is there, with nothing named" $ do
        let (r, s) = runPureEff . runState (S 0 (Running 5)) $
              zoomMaybe (#phase % #_Running) $ do
                modify (* 2)
                get
        (r, s) @?= (Just 10, S 0 (Running 10)),
      testCase "zoomMaybe does not run on a target that is not there" $ do
        let (r, s) =
              runPureEff . runState (S 0 Idle) $
                zoomMaybe (#phase % #_Running) $
                  put 1
        (r, s) @?= (Nothing, S 0 Idle),
      testCase "zoomMaybe's action reads and writes its target by label" $ do
        let (r, s) = runPureEff . runState (S 0 (Paused (Job 1 []))) $
              zoomMaybe (#phase % #_Paused) $ do
                n <- use #done
                #done .= n + 1
                #notes %= ("resumed" :)
                use #done
        (r, s) @?= (Just 2, S 0 (Paused (Job 2 ["resumed"]))),
      testCase "zoomMaybe nests, each action seeing its own target" $ do
        let (r, s) = runPureEff . runState (S 0 (Paused (Job 1 []))) $
              zoomMaybe (#phase % #_Paused) $ do
                _ <- zoomMaybe #notes $ modify ("inner" :)
                #done %= (+ 1)
                gets (.notes)
        (r, s) @?= (Just ["inner"], S 0 (Paused (Job 2 ["inner"])))
    ]
