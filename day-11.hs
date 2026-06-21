import Data.List.NonEmpty qualified as NE
import Data.Map (Map)
import Data.Map qualified as Map
import Data.MemoTrie (memo2)
import Data.Set (Set)
import Data.Set qualified as Set
import System.Environment
import System.IO

parseInput :: [String] -> Map String (Set String)
parseInput xs = go xs Map.empty
  where
    go :: [String] -> Map String (Set String) -> Map String (Set String)
    go [] result = result
    go (x : xs) result = go xs result'
      where
        (key : values) = words x
        key' = take (length key - 1) key
        result' = Map.insert key' (Set.fromList values) result

part1 :: Map String (Set String) -> Int
part1 = dfs "you"
  where
    dfs :: String -> Map String (Set String) -> Int
    dfs node graph
      | node == "out" = 1
      | otherwise = foldl' (\acc child -> dfs child graph + acc) 0 children
      where
        children = case Map.lookup node graph of
          Just x -> x
          Nothing -> Set.empty

part2 :: Map String (Set String) -> Int
part2 graph = dfs graph "svr" (False, False)
  where
    dfs :: Map String (Set String) -> String -> (Bool, Bool) -> Int
    dfs graph node (dacVisited, fftVisited)
      | node == "out" = if dacVisited && fftVisited then 1 else 0
      | otherwise = foldl' (\acc child -> dfs' child (dacVisited', fftVisited') + acc) 0 children
      where
        children = case Map.lookup node graph of
          Just x -> x
          Nothing -> Set.empty
        dacVisited' = dacVisited || node == "dac"
        fftVisited' = fftVisited || node == "fft"

    dfs' = memo2 (dfs graph)

main :: IO ()
main = do
  args <- getArgs
  case NE.nonEmpty args of
    Just (x NE.:| xs) -> process x
    Nothing -> doNothing
  where
    process :: FilePath -> IO ()
    process filePath = do
      h <- openFile filePath ReadMode
      contents <- hGetContents h
      let xs = parseInput . lines $ contents
      putStrLn $ "Part 1: " <> (show $ part1 xs)
      putStrLn $ "Part 2: " <> (show $ part2 xs)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
