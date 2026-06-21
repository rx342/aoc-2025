import Data.List qualified
import Data.List.NonEmpty qualified as NE
import Data.Map (Map)
import Data.Map qualified as Map
import System.Environment
import System.IO

type Shape = [[Int]]

type Size = (Int, Int)

type Frequencies = Map Int Int

type Grid = (Size, Frequencies)

splitOnChar :: Char -> String -> [String]
splitOnChar c x = go c x ""
  where
    go :: Char -> String -> String -> [String]
    go c [] current = [current]
    go c (x : xs) current
      | x == c = [current] <> go c xs ""
      | otherwise = go c xs (current <> [x])

parseShape :: [String] -> Shape
parseShape xs = go xs []
  where
    go :: [String] -> Shape -> Shape
    go [] result = result
    go (x : xs) result = go xs (result <> [((\x -> if x == '#' then 1 else 0) <$> x)])

parseShapes :: [String] -> [Shape]
parseShapes xs = go xs []
  where
    go :: [String] -> [Shape] -> [Shape]
    go [] result = result
    go (_ : x1 : x2 : x3 : _ : xs) result = go xs (result <> [parseShape (x1 : x2 : [x3])])

parseGrid :: String -> Grid
parseGrid x = (size', freqs')
  where
    ([size], freqs) = splitAt 1 . words $ x
    [w, h] = splitOnChar 'x' . take (length size - 1) $ size
    size' = (read w, read h)

    freqs' = Map.fromList . filter (\(_, x) -> x > 0) . (<$>) (\(i, x) -> (i, read x)) . zip [0 ..] $ freqs

parseInput :: [String] -> ([Shape], [Grid])
parseInput xs = (shapes, grids')
  where
    (blocks, grids) = splitAt 30 xs
    shapes = parseShapes blocks
    grids' = parseGrid <$> grids

canFitIntoGrid :: [Shape] -> Grid -> Bool
canFitIntoGrid _ ((width, height), freqs) = numShapes <= numFree
  where
    getFreq :: Int -> Int
    getFreq k = case Map.lookup k freqs of
      Just x -> x
      Nothing -> 0

    numShapes = foldl' (\acc k -> acc + getFreq k) 0 . Map.keys $ freqs
    numFree = (div width 3) * (div height 3)

part1 :: [Shape] -> [Grid] -> Int
part1 shapes grids = foldl' (\acc grid -> acc + if canFitIntoGrid shapes grid then 1 else 0) 0 grids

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
      let (shapes, grids) = parseInput . lines $ contents
      putStrLn $ "Part 1: " <> (show $ part1 shapes grids)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
