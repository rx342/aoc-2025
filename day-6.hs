import Data.List (transpose)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import System.Environment
import System.IO

parseInputPart1 :: [String] -> ([[Int]], [Char]) -> ([[Int]], [Char])
parseInputPart1 [] result = result
parseInputPart1 (x : xs) (numbers, ops)
  | null xs = (transpose numbers, ops')
  | otherwise = parseInputPart1 xs (numbers ++ [numbers'], ops)
  where
    ops' = filter (/= ' ') x
    numbers' = map read . words $ x

parseInputPart2 :: [String] -> ([[Int]], [Char])
parseInputPart2 lines = (numbers, ops)
  where
    n = length lines
    (numberLines, opsLine) = splitAt (n - 1) lines
    opsLine' = opsLine !! 0
    ops = filter (/= ' ') opsLine'
    m = length opsLine'
    subss = getSubsequences opsLine' (m - 1) (m - 2) []
    numbers = extractNumbersFromSubsequences numberLines subss

maxLength :: [String] -> Int
maxLength = foldl' (\acc l -> max acc (length l)) 0

padString :: Int -> String -> String
padString n s
  | m < n = s ++ (take (n - m) . repeat $ ' ')
  | otherwise = s
  where
    m = length s

getSubsequences :: String -> Int -> Int -> [(Int, Int)] -> [(Int, Int)]
getSubsequences _ 0 _ result = result
getSubsequences line start 0 result = result ++ [(start, 0)]
getSubsequences line start current result
  | x == '+' || x == '*' = getSubsequences line (current - 2) (current - 3) (result ++ [(start, current)])
  | otherwise = getSubsequences line start (current - 1) result
  where
    n = length line
    x = line !! current

extractNumbersFromSubsequence :: [String] -> (Int, Int) -> [Int]
extractNumbersFromSubsequence lines (start, end) = map (\ind -> read . foldl' (\acc line -> acc ++ [line !! ind]) "" $ lines) . reverse $ [end .. start]

extractNumbersFromSubsequences :: [String] -> [(Int, Int)] -> [[Int]]
extractNumbersFromSubsequences lines = map (extractNumbersFromSubsequence lines) . reverse

computeOp :: [Int] -> Char -> Int -> Int
computeOp numbers op result = case op of
  '+' -> foldl' (+) 0 numbers
  '*' -> foldl' (*) 1 numbers

compute :: [[Int]] -> [Char] -> Int
compute numbers ops = foldl' (\acc (ns, op) -> acc + computeOp ns op 0) 0 . zip numbers $ ops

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
      let (numbers, ops) = parseInputPart1 (lines contents) ([], "")
      putStrLn $ "Part 1: " ++ (show $ compute numbers ops)
      let paddedLines = map (padString . maxLength . lines $ contents) . lines $ contents
      let (numbers, ops) = parseInputPart2 paddedLines
      putStrLn $ "Part 2: " ++ (show $ compute numbers ops)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
