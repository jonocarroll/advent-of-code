module Day01 where

import Data.List (sortOn, group, sort)

parse :: String -> [Int]
parse = map read . lines

threeFrequent :: ([[Int]] -> [[Int]]) -> [Int] -> Int
threeFrequent ordering xs = product . map (!! 0) . take 3 . ordering . sortOn length . group . sort $ xs

day01 :: IO ()
day01 = do
  p <- readFile "../R/inst/input01.txt"
  let p1 = threeFrequent reverse . parse $ p
  let p2 = threeFrequent id . parse $ p
  print p1
  print p2