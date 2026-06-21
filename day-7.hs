import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.MemoTrie (memo2)
import System.Environment
import System.IO

getStart :: String -> Int
getStart line = case lookup 'S' . zip line $ [0 ..] of
  Just x -> x

hasSplitterAt :: Int -> String -> Bool
hasSplitterAt ind line = line !! ind == '^'

part1 :: [String] -> ([Int], Int) -> Int
part1 [] (_, x) = x
part1 (l : ls) (inds, numSplits) = part1 ls (inds'', numSplits')
  where
    (inds', numSplits') = foldl' (\(inds', numSplits) i -> if hasSplitterAt i l then (inds' ++ [(i - 1), (i + 1)], numSplits + 1) else (inds' ++ [i], numSplits)) ([], numSplits) inds
    inds'' = nub . sort $ inds'

splitPossibilities :: String -> Int -> [Int]
splitPossibilities line ind = result
  where
    result =
      if hasSplitterAt ind line
        then [(ind - 1), (ind + 1)]
        else [ind]

part2 :: [String] -> Int -> Int
part2 lines = dfs' 0
  where
    dfs :: Int -> Int -> Int
    dfs lineInd ind
      | lineInd == length lines = 1
      | hasSplitterAt ind line = (dfs' (lineInd + 1) (ind - 1)) + (dfs' (lineInd + 1) (ind + 1))
      | otherwise = dfs' (lineInd + 1) ind
      where
        line = lines !! lineInd

    dfs' = memo2 dfs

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
      let ([l], ls) = splitAt 1 . lines $ contents
      let startInd = getStart l
      putStrLn $ "Part 1: " ++ (show $ part1 ls ([startInd], 0))
      putStrLn $ "Part 2: " ++ (show $ part2 ls startInd)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
