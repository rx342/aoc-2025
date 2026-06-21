import Data.Char (digitToInt)
import Data.List.NonEmpty qualified as NE
import Data.Set (Set)
import Data.Set qualified as Set
import System.Environment
import System.IO

type Lights = String

type ButtonSchematic = Set Int

type ButtonSchematics = [ButtonSchematic]

type Joltage = [Int]

splitOnChar :: Char -> String -> [String]
splitOnChar c x = go c x ""
  where
    go :: Char -> String -> String -> [String]
    go c [] current = [current]
    go c (x : xs) current
      | x == c = current : go c xs ""
      | otherwise = go c xs (current <> [x])

parseLights :: String -> Lights
parseLights xs = go xs ""
  where
    go :: String -> Lights -> Lights
    go [] result = result
    go (l : ls) result
      | l == '[' || l == ']' = go ls result
      | l == '.' = go ls (result <> "0")
      | l == '#' = go ls (result <> "1")

parseButtonSchematics :: [String] -> ButtonSchematics
parseButtonSchematics xs = (<$>) (\s -> go s) xs
  where
    go :: String -> ButtonSchematic
    go xs = Set.fromList . (<$>) read . splitOnChar ',' $ xs'
      where
        numElements = length xs
        xs' = drop 1 . take (numElements - 1) $ xs

parseJoltage :: String -> Joltage
parseJoltage xs = (<$>) read . splitOnChar ',' $ xs'
  where
    numElements = length xs
    xs' = drop 1 . take (numElements - 1) $ xs

parseInput :: [String] -> [(Lights, ButtonSchematics, Joltage)]
parseInput lines = lines >>= (convert . extract)
  where
    extract :: String -> (String, [String], String)
    extract line = (slights !! 0, sbuttons, sjoltage !! 0)
      where
        elements = splitOnChar ' ' line
        (slights, elements') = splitAt 1 elements
        numElements = length elements'
        (sbuttons, sjoltage) = splitAt (numElements - 1) elements'

    convert :: (String, [String], String) -> [(Lights, ButtonSchematics, Joltage)]
    convert (slights, sbuttons, sjoltage) = [(parseLights slights, parseButtonSchematics sbuttons, parseJoltage sjoltage)]

toggleButtons :: ButtonSchematic -> Lights -> Lights
toggleButtons buttons = (<$>) convert . zip [0 ..]
  where
    toggle :: Char -> Char
    toggle l = if l == '0' then '1' else '0'

    convert :: (Int, Char) -> Char
    convert (i, l) =
      if Set.member i buttons
        then toggle l
        else l

bfs :: (Lights, ButtonSchematics) -> Set Lights -> [(Lights, Int)] -> Int
bfs (target, buttons) visited ((current, val) : nodes)
  | current == target = val
  | otherwise = bfs (target, buttons) visited' nodes'
  where
    newLights = filter (\lights -> not $ Set.member lights visited) . (<$>) (\button -> toggleButtons button current) $ buttons

    visited' = visited <> (Set.fromList newLights)
    nodes' = nodes <> (<$>) (\l -> (l, val + 1)) newLights

part1 :: [(Lights, ButtonSchematics, Joltage)] -> Int
part1 xs = foldl' go 0 xs
  where
    go :: Int -> (Lights, ButtonSchematics, Joltage) -> Int
    go acc (lights, buttons, _) = acc + bfs (lights, buttons) Set.empty [(initLights, 0)]
      where
        sizeLights = length lights
        initLights = take sizeLights . repeat $ '0'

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
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
