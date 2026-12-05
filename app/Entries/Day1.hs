module Entries.Day1 where
import Entries.Prelude
import qualified Lib as L
import qualified Data.Map as M
import Data.Function (on)
import Data.List (sortBy)

counts :: Ord a => [a] -> M.Map a Int
counts = foldl' f mempty where
  f m i = M.insertWith (+) i 1 m

sortedCountsBy :: Ord a => (Int -> Int -> Ordering) -> [a] -> [a]
sortedCountsBy f = map fst . sortBy (f `on` snd) . M.toList . counts

sortedCounts :: Ord a => [a] -> [a]
sortedCounts = sortedCountsBy (flip compare)

sortedCountsDesc :: Ord a => [a] -> [a]
sortedCountsDesc = sortedCountsBy compare

top3Counted :: Ord a => [a] -> Maybe (a, a, a)
top3Counted l = case sortedCounts l of
  x:y:z:_ -> Just (x, y, z)
  _ -> Nothing

top3Multiplied :: (Ord a, Num a) => [a] -> Maybe a
top3Multiplied = fmap (\(a, b, c) -> a * b * c) . top3Counted

bottom3Counted :: Ord a => [a] -> Maybe (a, a, a)
bottom3Counted l = case sortedCountsDesc l of
  x:y:z:_ -> Just (x, y, z)
  _ -> Nothing

bottom3Multiplied :: (Ord a, Num a) => [a] -> Maybe a
bottom3Multiplied = fmap (\(a, b, c) -> a * b * c) . bottom3Counted

numbers :: L.Parser [Int]
numbers = L.many (L.integer <* L.char '\n')

run :: AOC ()
run = do
  aocPutStrLn "=== DAY 1 ==="
  nums <- liftIO $ L.runParserIO numbers "app/Entries/day1-input.txt"
  aocPrint (nums >>= top3Multiplied)
  aocPutStrLn "== PART 2 =="
  aocPrint (nums >>= bottom3Multiplied)
