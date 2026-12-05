{-# LANGUAGE LambdaCase #-}
module Entries.Day2 where
import Entries.Prelude
import qualified Lib as L
import Lib (Color(..), colors, colorP)
import Control.Monad.State
import Data.List (partition, sortBy)
import Data.Function (on)

colorMod6Offset :: Color -> Int
colorMod6Offset = \case
  R -> 0
  O -> 1
  Y -> 2
  G -> 3
  B -> 4
  V -> 5

nextWaypoint :: Color -> State Int Int
nextWaypoint c = state $ \i ->
  let o = colorMod6Offset c
      io = i `mod` 6
      d = o - io
      d' = if d <= 0 then d + 6 else d
      in (d', i + d')

runProgram :: [Color] -> Int
runProgram = snd . flip runState 0 . inner where
  inner [] = pure ()
  inner (x:xs) = nextWaypoint x *> inner xs

colorsByDistanceFromSource :: Color -> [Color]
colorsByDistanceFromSource color = let origO = colorMod6Offset color in
  sortBy (flip compare `on` trans origO) colors where
  trans origO' color' = let o = colorMod6Offset color' - origO' in
    if o <= 0 then o + 6 else o

optimallyReorderProgram :: [Color] -> [Color]
optimallyReorderProgram program = iter (colorsByDistanceFromSource R) program where
  iter [] _ = []
  iter (x:xs) p = let (a, as) = partition (== x) p in
    a ++ iter xs as

runOptimallyReorderedProgram :: [Color] -> Int
runOptimallyReorderedProgram = runProgram . optimallyReorderProgram

programP :: L.Parser [Color]
programP = L.many colorP <* L.char '\n'

run :: AOC ()
run = do
  aocPutStrLn "=== DAY 2 ==="
  program <- liftIO $ L.runParserIO programP "app/Entries/day2-input.txt"
  aocPrint (runProgram <$> program)
  aocPutStrLn "== PART 2 =="
  aocPrint (runOptimallyReorderedProgram <$> program)
