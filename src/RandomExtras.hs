-- Drop-in replacement for the parts of the (unmaintained, no longer on
-- Stackage) random-extras package's Data.Random.Extras that this project uses.
-- Semantics match random-extras: `choice` errors on an empty list, the `safe*`
-- variants return Nothing instead, `choices` samples with replacement and
-- `sample` samples without replacement.
module RandomExtras
( choice
, safeChoice
, choices
, safeChoices
, sample
, choiceExtract
, shuffle
) where

import ClassyPrelude

import Data.RVar (RVar)
import Data.Random.Distribution.Uniform (uniform)
import Data.Random.List (shuffle)

-- | Pick one element uniformly at random. Errors on an empty list.
choice :: [a] -> RVar a
choice [] = error "RandomExtras.choice: empty list"
choice xs = unsafeIndex xs <$> uniform 0 (length xs - 1)

-- | Like 'choice', but Nothing on an empty list.
safeChoice :: [a] -> Maybe (RVar a)
safeChoice [] = Nothing
safeChoice xs = Just $ choice xs

-- | Pick n elements, with replacement. Errors on an empty list (unless n == 0).
choices :: Int -> [a] -> RVar [a]
choices n xs = replicateM n (choice xs)

-- | Like 'choices', but Nothing on an empty list.
safeChoices :: Int -> [a] -> Maybe (RVar [a])
safeChoices _ [] = Nothing
safeChoices n xs = Just $ choices n xs

-- | Pick n distinct elements (without replacement), in random order.
-- If n exceeds the list length, the whole list is returned shuffled.
sample :: Int -> [a] -> RVar [a]
sample n xs = take n <$> shuffle xs

-- | Remove a random element, returning (the rest of the list, the element).
-- Nothing on an empty list.
choiceExtract :: [a] -> Maybe (RVar ([a], a))
choiceExtract [] = Nothing
choiceExtract xs = Just $ do
  i <- uniform 0 (length xs - 1)
  let (before, after) = splitAt i xs
  return $ case after of
    (x:rest) -> (before ++ rest, x)
    []       -> error "RandomExtras.choiceExtract: impossible index"
