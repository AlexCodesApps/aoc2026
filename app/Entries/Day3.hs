module Entries.Day3 where
import Entries.Prelude
import qualified Lib as L
import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.List ((!?))

parseTreeGrid :: L.Parser (L.Grid Bool)
parseTreeGrid = L.parserFlattenMaybe $ L.grid <$> L.many row where
  row = L.many (tree <|> nothing) <* L.char '\n'
  tree = L.char '#' *> pure True
  nothing = L.char '.' *> pure False

gridPositions :: L.Grid a -> [(Int, Int)]
gridPositions grid' = [(x, y) | x <- [0..L.gridWidth grid' - 1], y <- [0..L.gridHeight grid' - 1]]

gridCountSquares :: L.Grid Bool -> Int
gridCountSquares grid' = length inner where
  setAt x y = ((L.gridInner grid') !! y) !! x
  inner = do
    (x1, y1) <- gridPositions grid'
    when (not $ setAt x1 y1) []
    x2 <- [x1 + 1 .. L.gridWidth grid' - 1]
    when (not $ setAt x2 y1) []
    let squareOff = x2 - x1
        y2 = y1 + squareOff
    when (y1 + squareOff >= L.gridHeight grid') []
    when (not $ setAt x1 y2) []
    when (not $ setAt x2 y2) []
    pure ()

gridCountRotatedSquares :: L.Grid Bool -> Int
gridCountRotatedSquares grid' = length inner where
  safeSetAt x y = maybe False id $ (L.gridInner grid' !? y) >>= (!? x)
  setAt x y = ((L.gridInner grid') !! y) !! x
  gridPositions' = gridPositions grid'
  setPositions = filter (uncurry setAt) gridPositions'
  inner = do
    (x1, y1) <- setPositions
    (x2, y2) <- setPositions
    when (y1 > y2 || x1 >= x2) []
    let dy = y2 - y1
        dx = x2 - x1
    when (not $ safeSetAt (x1 - dy) (y1 + dx)) []
    when (not $ safeSetAt (x2 - dy) (y2 + dx)) []
    pure ()

run :: AOC ()
run = do
  aocPutStrLn "=== DAY 3 ==="
  grid' <- liftIO $ L.runParserIO parseTreeGrid "app/Entries/day3-input.txt"
  aocPrint (gridCountSquares <$> grid')
  aocPutStrLn "== PART 2 =="
  aocPrint (gridCountRotatedSquares <$> grid')
