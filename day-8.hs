import Control.Applicative
import Data.List (delete, sortBy, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Maybe (fromJust)
import Data.Set (Set, empty, fromList, member, union)
import Data.Set qualified as Set
import System.Environment
import System.IO

type JBox = (Int, Int, Int)

type Circuit = Set JBox

splitOnChar :: Char -> String -> [String]
splitOnChar c x = go c x ""
  where
    go :: Char -> String -> String -> [String]
    go c [] current = [current]
    go c (x : xs) current
      | x == c = [current] <> go c xs ""
      | otherwise = go c xs (current <> [x])

parseInput :: [String] -> [JBox]
parseInput ls = go <$> ls
  where
    go :: String -> JBox
    go line = (x', y', z')
      where
        [x, y, z] = splitOnChar ',' line
        x' = read x
        y' = read y
        z' = read z

squaredl2Dist :: JBox -> JBox -> Int
squaredl2Dist (x, y, z) (x', y', z') = (x - x') ^ 2 + (y - y') ^ 2 + (z - z') ^ 2

getDists :: JBox -> Set (JBox, JBox) -> [JBox] -> ([(JBox, JBox, Int)], Set (JBox, JBox))
getDists b exclude bs = foldl' (\acc b' -> go b b' acc) ([], Data.Set.empty) bs
  where
    compute :: JBox -> JBox -> (Maybe (JBox, JBox, Int), Set (JBox, JBox))
    compute b b'
      | b == b' || Data.Set.member p exclude = (Nothing, exclude)
      | otherwise = (Just result, Data.Set.fromList [p])
      where
        p = if b < b' then (b, b') else (b', b)
        d = squaredl2Dist b b'
        result = if b < b' then (b, b', d) else (b', b, d)

    resultToList :: Maybe (JBox, JBox, Int) -> [(JBox, JBox, Int)]
    resultToList x = case x of
      Nothing -> []
      Just x -> [x]

    go :: JBox -> JBox -> ([(JBox, JBox, Int)], Set (JBox, JBox)) -> ([(JBox, JBox, Int)], Set (JBox, JBox))
    go b b' (result, exclude) = (resultToList result' <> result, Data.Set.union exclude exclude')
      where
        (result', exclude') = compute b b'

getAllDists :: [JBox] -> [(JBox, JBox, Int)]
getAllDists bs = sortOn (\(_, _, d) -> d) $ go bs bs Data.Set.empty []
  where
    go :: [JBox] -> [JBox] -> Set (JBox, JBox) -> [(JBox, JBox, Int)] -> [(JBox, JBox, Int)]
    go _ [] _ result = result
    go all (b : bs) exclude result = go all bs exclude' (result <> result')
      where
        (result', exclude') = getDists b exclude bs

removeDist :: [(JBox, JBox, Int)] -> [(JBox, JBox)]
removeDist = (<$>) (\(b, b', _) -> (b, b'))

getCircuit :: JBox -> [Set JBox] -> Maybe Circuit
getCircuit b [] = Nothing
getCircuit b (circuit : circuits) =
  if Data.Set.member b circuit
    then Just circuit
    else getCircuit b circuits

addPairJBoxesToCircuit :: (JBox, JBox) -> [Circuit] -> [Circuit]
addPairJBoxesToCircuit (b, b') circuits = case (c, c') of
  (Nothing, Nothing) -> newCircuit : circuits
  (Just circuit, Just circuit') ->
    if circuit == circuit'
      then Data.Set.union newCircuit circuit : delete circuit circuits
      else Data.Set.union circuit circuit' : delete circuit (delete circuit' circuits)
  otherwise -> Data.Set.union newCircuit circuit : delete circuit circuits
    where
      circuit = fromJust $ c <|> c'
  where
    c = getCircuit b circuits
    c' = getCircuit b' circuits
    newCircuit = Data.Set.fromList [b, b']

createCircuits :: [(JBox, JBox)] -> [Circuit]
createCircuits ps = go ps []
  where
    go :: [(JBox, JBox)] -> [Circuit] -> [Circuit]
    go [] x = x
    go (p : ps) circuits = go ps (addPairJBoxesToCircuit p circuits)

finalPairMerge :: Int -> [(JBox, JBox)] -> [Circuit] -> (JBox, JBox)
finalPairMerge n (p : ps) circuits
  | length (circuits' !! 0) == n = p
  | otherwise = finalPairMerge n ps circuits'
  where
    circuits' = addPairJBoxesToCircuit p circuits

part1 :: Int -> [JBox] -> Int
part1 n = foldl' (*) 1 . take 3 . sortBy (flip compare) . (<$>) length . createCircuits . removeDist . take n . getAllDists

part2 :: [JBox] -> Int
part2 bs = x * x'
  where
    ((x, _, _), (x', _, _)) = finalPairMerge (length bs) (removeDist . getAllDists $ bs) []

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
      let points = parseInput . lines $ contents
      putStrLn $ "Part 1: " <> (show $ part1 1000 points)
      putStrLn $ "Part 2: " <> (show $ part2 points)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
