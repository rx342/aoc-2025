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

processInput :: String -> [(Int, Int)]
processInput s = ranges
  where
    convertToTuple :: [a] -> (a, a)
    convertToTuple (x : y : _) = (x, y)

    parseRange :: String -> (Int, Int)
    parseRange s = convertToTuple $ map read $ splitOnChar '-' s

    ranges = map (\x -> parseRange x) $ splitOnChar ',' s

countRepeatedBlockInRange :: (Int, Int) -> Int
countRepeatedBlockInRange (a, b) = foldl' (\acc x -> acc + go x) 0 [a .. b]
  where
    isRepeated :: String -> Bool
    isRepeated x = case mod n 2 of
      0 -> s1 == s2
      _ -> False
      where
        n = length x
        mid = div n 2
        (s1, s2) = splitAt mid x

    go :: Int -> Int
    go x =
      if isRepeated $ show x
        then x
        else 0

isPresent :: String -> String -> Bool
isPresent _ [] = True
isPresent query xs = sub == query && isPresent query rest
  where
    n = length query
    (sub, rest) = splitAt n xs

isRepeated :: String -> Bool
isRepeated xs = any (\(query, xs') -> isPresent query xs') candidates
  where
    n = length xs
    candidates = [splitAt i xs | i <- [1 .. div n 2]]

countRepeatedInRange :: (Int, Int) -> Int
countRepeatedInRange (a, b) = foldl' (\acc x -> acc + go x) 0 [a .. b]
  where
    go :: Int -> Int
    go x =
      if isRepeated $ show x
        then x
        else 0

part1 :: [(Int, Int)] -> Int
part1 xs = foldl' (\acc x -> acc + countRepeatedBlockInRange x) 0 xs

part2 :: [(Int, Int)] -> Int
part2 xs = foldl' (\acc x -> acc + countRepeatedInRange x) 0 xs

main :: IO ()
main = do
  args <- getArgs
  case nonEmpty args of
    Just (x :| xs) -> process $ x
    Nothing -> doNothing
  where
    process :: FilePath -> IO ()
    process filePath = do
      h <- openFile filePath ReadMode
      contents <- hGetContents h
      let input = processInput contents
      putStrLn $ "Part 1: " ++ (show $ part1 input)
      putStrLn $ "Part 2: " ++ (show $ part2 input)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
