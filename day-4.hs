import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import System.Environment
import System.IO

type Position = Char

type Positions = [Position]

hasRollAt :: Int -> Maybe Positions -> Bool
hasRollAt _ Nothing = False
hasRollAt i (Just positions)
  | i >= 0 && i < n = positions !! i == '@'
  | otherwise = False
  where
    n = length positions

countRollsAt :: [Int] -> Maybe Positions -> Int
countRollsAt indices pos = foldl' (\acc i -> acc + if hasRollAt i pos then 1 else 0) 0 indices

countRollsNeighbors :: Int -> (Maybe Positions, Maybe Positions, Maybe Positions) -> Int
countRollsNeighbors i (prev, current, next)
  | hasRollAt i current = countRollsAt [(i - 1), i, (i + 1)] prev + countRollsAt [(i - 1), (i + 1)] current + countRollsAt [(i - 1), i, (i + 1)] next
  | otherwise = 0

getPrev :: Int -> Maybe Int
getPrev j
  | j > 0 = Just $ j - 1
  | otherwise = Nothing

getNext :: Int -> Int -> Maybe Int
getNext j numPositions
  | j < numPositions - 1 = Just $ j + 1
  | otherwise = Nothing

countAccessedAtLine :: Int -> [Positions] -> Int
countAccessedAtLine j grid = foldl' (\acc i -> acc + if countRollsNeighbors i (prev, current, next) < 4 && hasRollAt i current then 1 else 0) 0 [0 .. (n - 1)]
  where
    n = length (grid !! j)
    numPositions = length grid
    prev = getPrev j >>= (\j -> Just (grid !! j))
    current = Just $ grid !! j
    next = getNext j numPositions >>= (\j -> Just (grid !! j))

updatePosition :: Int -> (Maybe Positions, Maybe Positions, Maybe Positions) -> (Position, Int)
updatePosition ind (prev, (Just current), next)
  | current !! ind == '.' = ('.', 0)
  | numRollsNeighbors < 4 = ('.', 1)
  | otherwise = (current !! ind, 0)
  where
    numRollsNeighbors = countRollsNeighbors ind (prev, Just current, next)

updateLine :: (Maybe Positions, Maybe Positions, Maybe Positions) -> (Positions, Int)
updateLine (prev, Just current, next) = foldl' (\acc ind -> go ind (prev, Just current, next) acc) ("", 0) [0 .. (n - 1)]
  where
    n = length current
    go :: Int -> (Maybe Positions, Maybe Positions, Maybe Positions) -> (Positions, Int) -> (Positions, Int)
    go ind (prev, current, next) (pos, result) = (pos ++ [pos'], result + acc)
      where
        (pos', acc) = updatePosition ind (prev, current, next)

removeRollsOfGrid :: [Positions] -> Int -> ([Positions], Int)
removeRollsOfGrid grid result = go grid result
  where
    numPositions = length grid

    go :: [Positions] -> Int -> ([Positions], Int)
    go grid result = foldl' (\acc j -> updateLine' (prev j, current j, next j) acc) ([], 0) [0 .. (numPositions - 1)]
      where
        numPositions = length grid
        prev j = getPrev j >>= (\j -> Just (grid !! j))
        current j = Just $ grid !! j
        next j = getNext j numPositions >>= (\j -> Just (grid !! j))

        updateLine' :: (Maybe Positions, Maybe Positions, Maybe Positions) -> ([Positions], Int) -> ([Positions], Int)
        updateLine' (prev, current, next) (grid, result) = (grid ++ [newG], result + acc)
          where
            (newG, acc) = updateLine (prev, current, next)

part1 :: [Positions] -> Int
part1 grid = foldl' (\acc j -> acc + countAccessedAtLine j grid) 0 [0 .. (numPositions - 1)]
  where
    numPositions = length grid

part2 :: [Positions] -> Int -> Int
part2 grid result
  | grid' == grid = result
  | otherwise = part2 grid' (result + result')
  where
    (grid', result') = removeRollsOfGrid grid result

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
      let grid = lines contents :: [Positions]
      putStrLn $ "Part 1: " ++ (show $ part1 grid)
      putStrLn $ "Part 2: " ++ (show $ part2 grid 0)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
