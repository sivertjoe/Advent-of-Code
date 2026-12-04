import qualified Data.Map as Map
import Control.Exception (evaluate)
import Control.Monad (foldM)
import Data.Maybe (isJust)
import GHC.Clock (getMonotonicTime)
import Text.Printf (printf)

valid :: Int -> String -> Bool
valid p line = isJust (foldM step Map.empty (zip [0..] line))
  where
    step seen (j, ch)
      | ch == '?' = Just seen
      | otherwise = case Map.lookup slot seen of
          Nothing -> Just (Map.insert slot ch seen)
          Just c
            | c /= ch   -> Nothing
            | otherwise -> Just seen
      where slot = j `mod` p

count :: String -> Int
count line = until (\i -> valid i line) (+ 1) 1

time :: String -> Int -> IO ()
time label result = do
    t0 <- getMonotonicTime
    n  <- evaluate result
    t1 <- getMonotonicTime
    let ms = round ((t1 - t0) * 1000) :: Int
    printf "%-8s%s: %d\n" ("(" ++ show ms ++ "ms)") label n

main :: IO ()
main = do
    input <- readFile "input"
    let ls = lines input
    time "Task one" (sum (map count ls))
    time "Task two" (count (concat ls))
