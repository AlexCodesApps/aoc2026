{-# LANGUAGE DeriveFunctor, GeneralisedNewtypeDeriving #-}
{-# LANGUAGE RankNTypes #-}
module Lib where
import qualified Data.Text as T
import qualified Data.Map as M
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Data.List.NonEmpty (NonEmpty (..))
import Control.Monad.State
import Control.Applicative (Alternative, (<|>))
import Data.Char
import Control.Monad.Trans.Maybe
import Control.Monad.Reader
import Control.Concurrent
import Control.Exception
import Data.Function (fix)
import Control.Monad.Identity

data Env = Env {
  envPutStrLn' :: String -> IO ()
}

newtype AOC a = AOC {
  runAOC :: ReaderT Env IO a
} deriving (Functor, Applicative, Monad, MonadIO)

aocPutStrLn :: String -> AOC ()
aocPutStrLn output = do
  env <- AOC ask
  liftIO (envPutStrLn' env output)

aocPrint :: Show a => a -> AOC ()
aocPrint = aocPutStrLn . show

newtype Parser a = Parser {
  unParser :: StateT T.Text Maybe a
} deriving (Functor, Applicative, Monad, Alternative)

runParser :: Parser a -> T.Text -> Maybe (a, T.Text)
runParser parser = runStateT (unParser parser)

anyChar :: Parser Char
anyChar = Parser $ StateT T.uncons

satisfy :: (Char -> Bool) -> Parser Char
satisfy predicate = Parser $ StateT $ \t -> do
  (x, xs) <- T.uncons t
  if predicate x then Just (x, xs) else Nothing

char :: Char -> Parser Char
char c = satisfy (== c)

string :: String -> Parser String
string = sequenceA . fmap char

maybe :: Parser a -> Parser (Maybe a)
maybe parser = Parser $ StateT $ \t ->
  case runParser parser t of
    Nothing -> pure (Nothing, t)
    Just (x, xs) -> pure (Just x, xs)

many :: Parser a -> Parser [a]
many parser = ((:) <$> parser <*> many parser)
          <|> pure []

many1 :: Parser a -> Parser (NonEmpty a)
many1 parser = (:|) <$> parser <*> many parser

manySep :: Parser b -> Parser a -> Parser [a]
manySep sep parser = inner <|> pure [] where
  inner = do
    a <- parser
    fmap (a :) $ (sep *> inner) <|> pure []

digit :: Parser Char
digit = satisfy isDigit

digit' :: Parser Int
digit' = subtract (ord '0') . ord <$> digit

neFoldl :: (a -> a -> a) -> NonEmpty a -> a
neFoldl f (x :| xs) = foldl' f x xs

integer :: Parser Int
integer = neFoldl iter <$> many1 digit' where
  iter accum dig = accum * 10 + dig

eof :: Parser ()
eof = Parser $ StateT $ \t -> if T.null t then pure ((), t) else Nothing

runWholeParser :: Parser a -> T.Text -> Maybe a
runWholeParser parser = fmap fst . runParser (parser <* eof)

readTextFile :: FilePath -> IO (Maybe T.Text)
readTextFile path = runMaybeT $ do
  bytes <- lift $ BS.readFile path
  hoistMaybe $ case TE.decodeUtf8' bytes of
    Right ok -> Just ok
    Left _ -> Nothing

runParserIO :: Parser a -> FilePath -> IO (Maybe a)
runParserIO parser path = runMaybeT $ do
  text <- MaybeT $ readTextFile path
  hoistMaybe $ runWholeParser parser text

parserFlattenMaybe :: Parser (Maybe a) -> Parser a
parserFlattenMaybe parser = do
  inner <- parser
  Parser $ lift $ inner

data Grid x = UnsafeGrid {
    gridWidth :: Int,
    gridHeight :: Int,
    gridInner :: [[x]]
  }

instance Show x => Show (Grid x) where
  show grid' = show (gridInner grid')

grid :: [[x]] -> Maybe (Grid x)
grid [] = Just (UnsafeGrid 0 0 [])
grid (x:xs) = let
  w = length x
  h = 1 + length xs
  in if any ((/= w) . length) xs
    then Nothing
    else Just (UnsafeGrid w h (x:xs))

gridPositions :: Grid a -> [(Int, Int)]
gridPositions grid' = [(x, y) | x <- [0..gridWidth grid' - 1], y <- [0..gridHeight grid' - 1]]

data Color = R | O | Y | G | B | V
  deriving (Show, Eq)

colors :: [Color]
colors = [R, O, Y, G, B, V]

colorP :: Parser Color
colorP = (char 'r' *> pure R)
    <|> (char 'o' *> pure O)
    <|> (char 'y' *> pure Y)
    <|> (char 'g' *> pure G)
    <|> (char 'b' *> pure B)
    <|> (char 'v' *> pure V)

data Task a = Task ThreadId (MVar (Either SomeException a))

spawnTask :: IO a -> IO (Task a)
spawnTask io = do
  m <- newEmptyMVar
  tid <- forkFinally io (putMVar m)
  pure (Task tid m)

cancelTask :: Task a -> IO ()
cancelTask (Task tid _) = killThread tid

waitTask :: Task a -> IO a
waitTask (Task _ m) = do
  v <- readMVar m
  either throwIO pure v

pollTask :: Task a -> IO (Maybe a)
pollTask (Task _ m) = do
  v <- tryReadMVar m
  case v of
    Nothing -> pure Nothing
    Just e -> either throwIO (pure . Just) e

memoize :: Ord a =>
  (forall m. Monad m => (a -> m b) -> a -> m b)
  -> a -> b
memoize f a = evalState (rec a) mempty where
  rec = f inner
  inner a' = do
    m <- get
    case M.lookup a' m of
      Just b -> pure b
      Nothing -> do
        b <- rec a'
        modify (M.insert a' b)
        pure b

dontMemoize :: Ord a =>
  (forall m. Monad m => (a -> m b) -> a -> m b)
  -> a -> b
dontMemoize f a = runIdentity $ fix f a

fibNaive :: Monad m => (Int -> m Int) -> Int -> m Int
fibNaive rec n | n <= 1 = pure 1
               | otherwise = (+) <$> rec (n - 1) <*> rec (n - 2)
