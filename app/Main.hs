module Main (main) where
import qualified Lib as L
import qualified Entries.Day1 as Day1
import qualified Entries.Day2 as Day2
import qualified Entries.Day3 as Day3
import qualified Entries.Day4 as Day4
import qualified Entries.Day5 as Day5
import Control.Monad.Reader
import Data.Traversable
import Data.Foldable
import Data.IORef

days :: [L.AOC ()]
days = [Day1.run, Day2.run, Day3.run, Day4.run, Day5.run]

runDayPureish :: L.AOC () -> IO [String]
runDayPureish day = do
  io <- newIORef []
  let env = L.Env {
    L.envPutStrLn' = modifyIORef io . (:)
  }
  runReaderT (L.runAOC day) env
  reverse <$> readIORef io

runDay :: L.AOC () -> IO ()
runDay day = runReaderT (L.runAOC day) env where
  env = L.Env {
    L.envPutStrLn' = putStrLn
  }

runDays :: [L.AOC ()] -> IO ()
runDays days' = do
  tasks <- for days' $ L.spawnTask . runDayPureish
  for_ tasks $ \task -> do
    result <- L.waitTask task
    traverse_ putStrLn result

main :: IO ()
main = runDays days
