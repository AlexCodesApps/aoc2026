module Entries.Day4 where
import Entries.Prelude
import qualified Lib as L
import Lib (Color(..), colorP)
import Control.Applicative ((<|>))
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Sequence as S
import Data.Maybe
import Data.Foldable
import Data.Sequence ((|>))
import Control.Monad (join)

type Item = Maybe Color

type IncompleteBarcode = NonEmpty Item

type Barcode = NonEmpty Color

incompleteBarcodeP :: L.Parser IncompleteBarcode
incompleteBarcodeP = L.many1 char' <* L.char '\n'
  where char' = (Just <$> colorP) <|> (pure Nothing <* L.char '?')

inputP :: L.Parser [IncompleteBarcode]
inputP = L.many incompleteBarcodeP

type Pattern = NonEmpty Item

itemPattern :: Item -> Pattern
itemPattern = NE.singleton

barcodeFromPattern :: Pattern -> Barcode
barcodeFromPattern = fmap (maybe R id)

matches' :: S.Seq Item -> [Item] -> [Item] -> Maybe Pattern
matches' a ps [] = Just $ NE.fromList $ toList a ++ ps
matches' a [] x = matches' mempty (toList a) x
matches' a (p:ps) (x:xs) | isNothing x = matches' (a |> p) ps xs
                         | isNothing p = matches' (a |> x) ps xs
                         | p == x = matches' (a |> p) ps xs
                         | otherwise = Nothing

matches :: Pattern -> [Item] -> Maybe Pattern
matches p [] = Just p
matches (p :| ps) (x:xs)   | p == x = matches' (S.singleton p) ps xs
                           | isNothing x = matches' (S.singleton p) ps xs
                           | isNothing p = matches' (S.singleton x) ps xs
                           | otherwise = Nothing

inferRestPattern :: Pattern -> [Item] -> Pattern
inferRestPattern pattern [] = pattern
inferRestPattern pattern (x:xs) = case matches pattern (x:xs) of
  Just pat -> pat
  Nothing -> inferRestPattern (NE.appendList pattern [x]) xs

inferBarcodePattern :: IncompleteBarcode -> Pattern
inferBarcodePattern (x :| xs) = inferRestPattern (itemPattern x) xs

completeBarcode :: IncompleteBarcode -> Barcode
completeBarcode = barcodeFromPattern . inferBarcodePattern

completedBarcodeLength :: IncompleteBarcode -> Int
completedBarcodeLength = length . completeBarcode

giantIncompleteBarcodeP :: L.Parser IncompleteBarcode
giantIncompleteBarcodeP = join <$> L.many1 incompleteBarcodeP

run :: AOC ()
run = do
  aocPutStrLn "=== DAY 4 ==="
  text <- liftIO $ L.readTextFile "app/Entries/day4-input.txt"
  let barcodes = L.runWholeParser inputP =<< text
  aocPrint (sum . fmap completedBarcodeLength <$> barcodes)
  aocPutStrLn "== PART 2 =="
  let giantBarcode = L.runWholeParser giantIncompleteBarcodeP =<< text
  aocPrint (completedBarcodeLength <$> giantBarcode)
