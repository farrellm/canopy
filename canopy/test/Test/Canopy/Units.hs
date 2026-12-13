{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

-- | Spaces (DESIGN.md §10.1, D30): a line's or a position's space, and a
-- position's unit, cannot be changed by 'coerce'. Each 'Coercion' here must
-- not type-check; deferred, the type error is thrown when it is evaluated.
-- 'Line' is imported without its constructor, as every user has it: with it
-- in scope, the newtype would unwrap whatever the role.
module Test.Canopy.Units (tests) where

import Canopy.Units (Line, Pos (..), Space (..), Unit (..), fromLine, line, offset)
import Control.Exception (TypeError (..), evaluate, try)
import Data.Type.Coercion (Coercion (..))
import Optics ((.~))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Units"
    [ refused "coerce cannot change a line's space" lineInputToShadow,
      refused "coerce cannot change a position's space" posInputToShadow,
      refused "coerce cannot change a position's unit" posByteToUtf16,
      testCase "a position reads by record dot and updates by label" $ do
        let p = Pos (line 3) (offset 7) :: Pos 'Input 'CodePoint
            q = p & #col .~ offset 9 & #line .~ line 4
        fromLine p.line @?= 3
        q @?= Pos (line 4) (offset 9)
    ]

-- Each its own binding, so its deferred error is a thunk the test forces.
lineInputToShadow :: Coercion (Line 'Input) (Line 'ShadowDoc)
lineInputToShadow = Coercion

posInputToShadow :: Coercion (Pos 'Input 'Byte) (Pos 'ShadowDoc 'Byte)
posInputToShadow = Coercion

posByteToUtf16 :: Coercion (Pos 'Input 'Byte) (Pos 'Input 'Utf16)
posByteToUtf16 = Coercion

-- | The coercion did not type-check: evaluating it throws its deferred
-- type error.
refused :: String -> Coercion a b -> TestTree
refused name c = testCase name $ do
  r <- try (evaluate c)
  case r of
    Left (TypeError _) -> pass
    Right Coercion -> assertFailure (name <> ": it coerced")
