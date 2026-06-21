import Data.Char (digitToInt)
import Data.List (sortBy)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Maybe (listToMaybe)
import System.Environment
import System.IO

type Battery = Char

type Bank = [Battery]

pick2Batteries :: Bank -> Int
pick2Batteries bank = result
  where
    n = length bank

    max' :: [(Int, Int)] -> (Int, Int)
    max' (x : xs) = foldl (\acc x -> go x acc) x xs
      where
        go :: (Int, Int) -> (Int, Int) -> (Int, Int)
        go x acc =
          if (snd x) > (snd acc)
            then x
            else acc

    batter = take (n - 1) bank
    (firstBatteryInd, firstBattery) = max' . map (\(ind, c) -> (ind, read [c])) . zip [0 .. n - 1] $ batter

    attery = drop (firstBatteryInd + 1) bank
    secondBattery = maximum . map digitToInt $ attery

    result = read $ show firstBattery ++ show secondBattery

getNextMaxInd :: Bank -> [Int] -> Int -> Int
getNextMaxInd bank exclude remainingNumBatteries
  | n - result >= remainingNumBatteries = result
  | otherwise = getNextMaxInd bank (exclude ++ [result]) remainingNumBatteries
  where
    n = length bank
    result = case r of
      Nothing -> 0
      Just r' -> r'
      where
        r = listToMaybe . map fst . sortBy (\(_, x) (_, x') -> compare (digitToInt x') (digitToInt x)) . filter (\(i, _) -> not . elem i $ exclude) . zip [0 ..] $ bank

pickNBatteries :: Int -> Bank -> Int
pickNBatteries numBatteries bank = go bank ""
  where
    n = length bank

    go :: Bank -> String -> Int
    go bank result
      | length result == numBatteries = read result
      | otherwise = go bank' result'
      where
        nextMaxInd = getNextMaxInd bank [] (numBatteries - length result)
        bank' = drop (nextMaxInd + 1) bank
        n' = length bank'
        result' = result ++ [bank !! nextMaxInd]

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
      let banks = lines contents
      putStrLn $ "Part 1: " ++ (show . sum . map pick2Batteries $ banks)
      putStrLn $ "Part 2: " ++ (show . sum . map (\bank -> pickNBatteries 12 bank) $ banks)
      hClose h

    doNothing :: IO ()
    doNothing = do
      putStrLn "No arguments, exiting..."
      return ()
