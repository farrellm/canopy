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
    [ testCase "coerce cannot change a line's space" $ do
        r <- try (evaluate lineInputToShadow)
        case r of
          Left (TypeError _) -> pass
          Right (_ :: Coercion (Line 'Input) (Line 'ShadowDoc)) -> assertFailure "a Line 'Input coerces to a Line 'ShadowDoc",
      testCase "coerce cannot change a position's space" $ do
        r <- try (evaluate posInputToShadow)
        case r of
          Left (TypeError _) -> pass
          Right (_ :: Coercion (Pos 'Input 'Byte) (Pos 'ShadowDoc 'Byte)) -> assertFailure "a Pos 'Input coerces to a Pos 'ShadowDoc",
      testCase "coerce cannot change a position's unit" $ do
        r <- try (evaluate posByteToUtf16)
        case r of
          Left (TypeError _) -> pass
          Right (_ :: Coercion (Pos 'Input 'Byte) (Pos 'Input 'Utf16)) -> assertFailure "a Pos 'Input 'Byte coerces to a Pos 'Input 'Utf16",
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
