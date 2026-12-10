-- | Brackets as structure (DESIGN.md §5.2): 'bracketEnclosing' held against
-- a model that cancels each matched pair, by a forward pass over the whole
-- text, instead of walking out from the range.
module Test.Tendril.Edit.Bracket (tests) where

import Tendril.Edit.Bracket (bracketEnclosing)
import Tendril.Text.Buffer (fromText)
import Tendril.Text.Units (Offset, Range, Unit (..), offset, range)
import Test.QuickCheck (Gen, choose, cover, elements, forAll, frequency, listOf, resize, sized, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "Tendril.Edit.Bracket"
    [ testProperty "the pair is the model's: the nearest opener left over before the range, closed by the first closer left over after it" $
        forAll genCase $ \(cs, i, j) ->
          let at k = offset (sum (map (fromIntegral . length) (take k cs)))
              expected = model cs i j
           in cover 15 (isJust expected) "a pair" $
                bracketEnclosing (fromText (toText (concat cs))) (range (at i) (at j)) === expected
    ]

-- | Clusters of nested pairs, with a stray bracket now and then; an opener
-- with a combining mark after it, and other text, one cluster of two code
-- points; and two cluster boundaries, in order.
genCase :: Gen ([String], Int, Int)
genCase = do
  cs <- sized (\n -> resize (min 24 n) (clusters (min 24 n)))
  i <- choose (0, length cs)
  j <- choose (i, length cs)
  pure (cs, i, j)
  where
    clusters n = concat <$> listOf (frequency [(3, other), (1, stray), (if n > 2 then 3 else 0, pair n)])
    other = (: []) <$> elements ["a", " ", "e\x0301"]
    stray = (: []) <$> elements [")", "]", "}", "("]
    pair n = do
      (o, c) <- elements [("(", ")"), ("[", "]"), ("{", "}"), ("[\x0301", "]")]
      inner <- resize (n `div` 2) (clusters (n `div` 2))
      pure ([o] <> inner <> [c])

-- | Cancel each opener and the closer of its kind right after it, as a
-- stack does going forward. What is left before the range must end with the
-- pair's opener, and what is left after it must start with its closer:
-- anything else (no bracket, a closer before, an opener after, two kinds)
-- is no pair.
model :: [String] -> Int -> Int -> Maybe (Range 'CodePoint)
model cs i j = do
  (s, _, Opening k) <- viaNonEmpty last (reduce before)
  (_, e, Closing k') <- viaNonEmpty head (reduce after)
  guard (k == k')
  pure (range s e)
  where
    placed = zip3 starts ends cs
    starts = scanl (+) 0 (map (fromIntegral . length) cs) :: [Word]
    ends = drop 1 starts
    brackets ps = [(offset s, offset e, b) | (s, e, c) <- ps, Just b <- [kind c]]
    before = brackets (take i placed)
    after = brackets (drop j placed)

-- | The brackets with each matched pair cancelled, in order.
reduce :: [(Offset 'CodePoint, Offset 'CodePoint, Facing)] -> [(Offset 'CodePoint, Offset 'CodePoint, Facing)]
reduce = reverse . foldl' push []
  where
    push ((_, _, Opening k) : rest) (_, _, Closing k') | k == k' = rest
    push stack x = x : stack

-- | A bracket, by the opener of its kind.
data Facing = Opening Char | Closing Char

-- | The bracket a cluster starts with, if any.
kind :: String -> Maybe Facing
kind = \case
  '(' : _ -> Just (Opening '(')
  '[' : _ -> Just (Opening '[')
  '{' : _ -> Just (Opening '{')
  ')' : _ -> Just (Closing '(')
  ']' : _ -> Just (Closing '[')
  '}' : _ -> Just (Closing '{')
  _ -> Nothing
