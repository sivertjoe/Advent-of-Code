import System.Environment (getArgs)
import System.CPUTime (getCPUTime)
import Data.List (splitOn)

seriesValue :: Int -> Int -> Int
seriesValue n len = len + n * (n + 1) `div` 2

seriesIndex :: Int -> Int -> Int
seriesIndex x len =
    floor ((sqrt (toFloat (8 * (x - len) + 1)) - 1) / 2)

seriesFloor :: Int -> Int -> Int
seriesFloor x len = seriesValue (seriesIndex x len) len

parse :: String -> (String, Int, Int)
parse content =
    let ls = lines content
    in (
        splitOn ": " (ls !! 0) !! 1,
        read (splitOn ": " (ls !! 1) !! 1),
        read (splitOn ": " (ls !! 2) !! 1)
    )

get :: String -> Int -> Char
get seed n =
    case drop n seed of
        (c:_) -> c
        []    -> get seed next
    where
        len  = length seed
        step = seriesIndex n len
        bs   = seriesValue step len
        next = step * 2 - (n - bs)

solve :: (String, Int, Int) -> String
solve (seed, start, len) =
    map (get seed) (take len [start - 1 ..])

time :: String -> String -> IO ()
time label result = do
    t0 <- getCPUTime
    t1 <- result `seq` getCPUTime
    let ms = "(" ++ show (t1 - t0) ++ "ms)"
    putStrLn (ms ++ replicate (max 0 (8 - length ms)) ' '
                 ++ label ++ ": " ++ result)

main :: IO ()
main = do
    args <- getArgs
    let file = case args of
            []    -> "input"
            (f:_) -> f
    content <- readFile file
    time "Task one" $ solve $ parse content
    time "Task two" $ solve $ (\(s, x, l) -> (s, x + 100000000000000, l)) $ parse content
