import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import System.Environment
import System.IO

type Tile = (Int, Int)

type Rect = (Int, Int, Int, Int)

splitOnChar :: Char -> String -> [String]
splitOnChar c x = go c x ""
  where
    go :: Char -> String -> String -> [String]
    go c [] current = [current]
    go c (x : xs) current
      | x == c = current : go c xs ""
      | otherwise = go c xs (current <> [x])

parseInput :: [String] -> [Tile]
parseInput = (<$>) go
  where
    go :: String -> Tile
    go line = (read x, read y)
      where
        [x, y] = splitOnChar ',' line

getArea :: Tile -> Tile -> Int
getArea (x, y) (x', y') = (abs (x - x') + 1) * (abs (y - y') + 1)

computeAreas :: [Tile] -> [(Tile, Tile, Int)]
computeAreas tiles = reverse $ sortOn (\(_, _, a) -> a) [(t, t', getArea t t') | t <- tiles, t' <- tiles]

convertToRect :: (Tile, Tile) -> Rect
convertToRect ((x, y), (x', y')) = (min x x', min y y', max x x', max y y')

segmentIntersectRect :: Rect -> (Tile, Tile) -> Bool
segmentIntersectRect (x1, y1, x2, y2) ((sx1, sy1), (sx2, sy2)) = not $ sxmax <= x1 || sxmin >= x2 || symax <= y1 || symin >= y2
  where
    sxmin = min sx1 sx2
    symin = min sy1 sy2
    sxmax = max sx1 sx2
    symax = max sy1 sy2

isValid :: [(Tile, Tile)] -> (Tile, Tile, Int) -> Bool
isValid segments (t, t', _) = not . any (segmentIntersectRect . convertToRect $ (t, t')) $ segments

part1 :: [Tile] -> Int
part1 tiles = case listToMaybe . (<$>) (\(_, _, a) -> a) . computeAreas $ tiles of
  Just x -> x

part2 :: [Tile] -> Int
part2 tiles = case listToMaybe . (<$>) (\(_, _, a) -> a) . filter (isValid segments) . computeAreas $ tiles of
  Just x -> x
  where
    segmentsFn :: [Tile] -> [(Tile, Tile)]
    segmentsFn (t : ts) = zip (t : ts) (ts ++ [t])

    segments = segmentsFn tiles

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
      let tiles = parseInput . lines $ contents
      putStrLn $ "Part 1: " <> (show $ part1 tiles)
      putStrLn $ "Part 2: " <> (show $ part2 tiles)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
