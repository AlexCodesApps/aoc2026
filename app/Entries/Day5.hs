{-# LANGUAGE FlexibleContexts #-}
module Entries.Day5 where
import Entries.Prelude
import qualified Lib as L
import qualified Data.Set as S
import Control.Applicative ((<|>))
import Data.Foldable
import Control.Monad.State
import Control.Monad (when)

data Action
  = Append Int
  | Multiply Int
  | DivFloor Int
  | Replace Int Int
  | Octal
  | Backspace
  deriving (Show, Eq, Ord)

data ScreenState = ScreenState {
    screenNumber :: Int
  } deriving (Show, Eq, Ord)

defaultScreenState :: ScreenState
defaultScreenState = ScreenState {
  screenNumber = 0
}

intDigits :: Int -> Int -> [Int]
intDigits _ 0 = [0]
intDigits radix num = inner [] radix num where
  inner accum radix' num' = if num' == 0
    then accum
    else let (q, r) = divMod num' radix' in
      inner (r : accum) radix' q

digitsAsDecimal :: [Int] -> Int
digitsAsDecimal = foldl' (\a b -> a * 10 + b) 0

dropEnd1 :: [a] -> [a]
dropEnd1 [] = []
dropEnd1 [_] = []
dropEnd1 (x:y:xs) = x:dropEnd1 (y:xs)

fourDigitsMax :: Int
fourDigitsMax = 9999

runAction :: Action -> ScreenState -> ScreenState
runAction action state' = let n = screenNumber state' in
  ScreenState $ case action of
    Append i -> if n == 0
      then i
      else digitsAsDecimal $ intDigits 10 n ++ intDigits 10 i
    Multiply i -> n * i
    DivFloor 0 -> error "unspecified behavior"
    DivFloor i -> div n i
    Backspace -> case dropEnd1 (intDigits 10 n) of
      [] -> 0
      (x:xs) -> digitsAsDecimal (x:xs)
    Octal -> digitsAsDecimal (intDigits 8 n)
    -- this assumes only digits because the challenge won't
    -- make sense otherwise
    Replace needle repl ->
      digitsAsDecimal $ replace needle repl (intDigits 10 n) where
        replace _ _ [] = []
        replace n' r (x:xs) = let
           e = if n' == x then r else x
           in e:replace n' r xs

runActions :: [Action] -> ScreenState -> ScreenState
runActions = flip (foldl' (flip runAction))

digits :: [Int]
digits = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]

-- only allow digits as numbers
allActionPermutations :: [Action]
allActionPermutations
  = (Append <$> digits)
  ++ (Multiply <$> digits)
  ++ (DivFloor <$> drop 1 digits)
  ++ (Replace <$> digits <*> digits)
  ++ [Octal, Backspace]

branch :: [a] -> [a] -> [a]
branch r n = do
  choice <- [True, False]
  if choice then r else n

threeActionPermutations :: [Action] -> [[Action]]
threeActionPermutations perms = do
  fst' <- perms
  branch (pure [fst']) $ do
    snd' <- perms
    branch (pure [fst', snd']) $ do
      thrd <- perms
      pure [fst', snd', thrd]

threeActionStatePermutations :: [Action] -> S.Set ScreenState
threeActionStatePermutations =
         S.fromList
         . fmap (flip runActions defaultScreenState)
         . threeActionPermutations

sumThreeActionStatePermutations :: [Action] -> Int
sumThreeActionStatePermutations =
  sum . fmap screenNumber . toList . threeActionStatePermutations

runAction4Digits :: Action -> ScreenState -> ScreenState
runAction4Digits action state' =
  let state'' = runAction action state' in
  if screenNumber state'' > fourDigitsMax
    then state'
    else state''

fourDigitsBoundedStatePermutations :: [Action] -> S.Set ScreenState
fourDigitsBoundedStatePermutations actions
    = snd $ runState (inner defaultScreenState) mempty where
  inner :: ScreenState -> State (S.Set ScreenState) ()
  inner state' = do
    for_ actions $ \action -> do
      (nstate, unique) <- runAction' action state'
      when unique (inner nstate)
  runAction' :: Action -> ScreenState -> State (S.Set ScreenState) (ScreenState, Bool)
  runAction' action state' = do
    let output = runAction4Digits action state'
    s <- get
    let s' = S.insert output s
    put s'
    pure (output, length s' > length s)

sumFourDigitsBoundedStatePermutations :: [Action] -> Int
sumFourDigitsBoundedStatePermutations =
  sum . fmap screenNumber . toList . fourDigitsBoundedStatePermutations

actionP :: L.Parser Action
actionP = L.char '[' *> inner <* L.char ']' where
  inner
    =   L.string "oct" *> pure Octal
    <|> L.string "bksp" *> pure Backspace
    <|> L.char '*' *> (Multiply <$> L.integer)
    <|> L.char '/' *> (DivFloor <$> L.integer)
    <|> leadingInt
  leadingInt = do
    n <- L.integer
    L.string "->" *> (Replace n <$> L.integer)
      <|> pure (Append n)

actionsP :: L.Parser [Action]
actionsP = L.manySep (L.char ' ') actionP <* L.char '\n'

run :: AOC ()
run = do
  aocPutStrLn "=== DAY 5 ==="
  actions <- liftIO $ L.runParserIO actionsP "app/Entries/day5-input.txt"
  aocPrint (sumThreeActionStatePermutations <$> actions)
  aocPutStrLn "== PART 2 =="
  aocPrint (sumFourDigitsBoundedStatePermutations <$> actions)
  pure ()
