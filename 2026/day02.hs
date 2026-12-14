module Day2 where

import FileReader
import Data.List
waypoints = cycle "roygbv"

main :: IO ()
main = do
  contents <- readF 2
  let s = head contents
  --print s
  let p1 = travel s waypoints
  print $ "Part 1: " ++ show p1
  let p2 = travel (sortBy c s) waypoints
  print $ "Part 2: " ++ show p2 

travel :: String -> String -> Int
travel [] _ = 0
travel (a:as) xs = n + travel as xs'
  where
    n = travel' a (tail xs) + 1
    xs' = drop n xs

travel' :: Char -> String -> Int
travel' _ [] = 0
travel' c (x:xs)
  | c == x = 0
  | otherwise = 1 + travel' c xs

c :: Char -> Char -> Ordering
c 'r' _ = LT
c _ 'r' = GT
c 'v' _ = LT
c _ 'v' = GT
c 'b' _ = LT
c _ 'b' = GT
c 'g' _ = LT
c _ 'g' = GT
c 'y' _ = LT
c _ 'y' = GT
c 'o' _ = LT
c _ 'o' = GT
