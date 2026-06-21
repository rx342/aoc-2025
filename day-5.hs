import Data.List (sortBy)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import System.Environment
import System.IO

splitOnChar :: Char -> String -> [String]
splitOnChar c x = go c x ""
  where
    go :: Char -> String -> String -> [String]
    go c [] current = [current]
    go c (x : xs) current
      | x == c = [current] ++ go c xs ""
      | otherwise = go c xs (current ++ [x])

parseInput :: [String] -> Bool -> ([(Int, Int)], [Int]) -> ([(Int, Int)], [Int])
parseInput [] _ result = result
parseInput (line : lines) switch (ranges, queries)
  | line == "" = parseInput lines True (ranges, queries)
  | switch = parseInput lines switch (ranges, queries ++ [read line])
  | otherwise = parseInput lines switch (ranges ++ [(read minVal, read maxVal)], queries)
  where
    [minVal, maxVal] = splitOnChar '-' line

isFresh :: Int -> [(Int, Int)] -> Bool
isFresh _ [] = False
isFresh x ((minVal, maxVal) : ranges)
  | x >= minVal && x <= maxVal = True
  | otherwise = isFresh x ranges

collapseRanges :: [(Int, Int)] -> [(Int, Int)] -> [(Int, Int)]
collapseRanges [] result = result
collapseRanges [x] result = result ++ [x]
collapseRanges ((minVal, maxVal) : (minVal', maxVal') : remaining) result
  | minVal' >= minVal && minVal' <= maxVal && maxVal' >= maxVal = collapseRanges ((minVal, maxVal') : remaining) result
  | minVal' >= minVal && minVal' <= maxVal && maxVal' <= maxVal = collapseRanges ((minVal, maxVal) : remaining) result
  | otherwise = collapseRanges ((minVal', maxVal') : remaining) (result ++ [(minVal, maxVal)])

numFreshInRanges :: (Int, Int) -> Int
numFreshInRanges (minVal, maxVal) = maxVal - minVal + 1

part1 :: [(Int, Int)] -> [Int] -> Int
part1 ranges = foldl' (\acc query -> acc + if isFresh query ranges then 1 else 0) 0

part2 :: [(Int, Int)] -> Int
part2 ranges = foldl' (\acc range -> acc + numFreshInRanges range) 0 . collapseRanges (sortBy (\(x, _) (x', _) -> compare x x') ranges) $ []

main :: IO ()
main = do
  args <- getArgs
  case nonEmpty args of
    Just (x :| xs) -> process x
    Nothing -> doNothing
  where
    process :: FilePath -> IO ()
    process filePath = do
      h <- openFile filePath ReadMode
      contents <- hGetContents h
      let (ranges, queries) = parseInput (lines contents) False ([], [])
      putStrLn $ "Part 1: " ++ (show $ part1 ranges queries)
      putStrLn $ "Part 2: " ++ (show $ part2 ranges)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
