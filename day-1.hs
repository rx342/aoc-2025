import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import System.Environment
import System.IO

rotate :: [String] -> Int -> Int -> Int
rotate [] _ res = res
rotate ((dir : delta) : cs) pos res = rotate cs newPos newRes
  where
    n = read delta

    newPos = case dir of
      'L' -> mod (pos - n) 100
      'R' -> mod (pos + n) 100

    newRes = res + (if newPos == 0 then 1 else 0)

rotate' :: [String] -> Int -> Int -> Int
rotate' [] _ res = res
rotate' ((dir : delta) : cs) pos res = rotate' cs newPos' newRes
  where
    n = read delta

    newPos = case dir of
      'L' -> pos - n
      'R' -> pos + n

    newPos' = case dir of
      'L' -> mod newPos 100
      'R' -> mod newPos 100

    newRes
      | pos == 0 = res + div n 100
      | dir == 'L' && newPos <= 0 = res + 1 + div (n - pos) 100
      | dir == 'R' && newPos >= 100 = res + 1 + div (n - (100 - pos)) 100
      | otherwise = res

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
      let rotations = lines contents
      putStrLn $ "Part 1: " ++ (show $ rotate rotations 50 0)
      putStrLn $ "Part 2: " ++ (show $ rotate' rotations 50 0)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
