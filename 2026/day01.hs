module Day1 where

import FileReader
import Data.List

main :: IO ()
main = do
  contents <- readF 1
  let ns = map (\x -> read x :: Int) contents
  let ranked = topNumbers ns []
  let top = map fst $ take 3 ranked
  print $ "Part 1: " ++ show (product top)
  let bot = map fst $ take 3 $ reverse ranked
  print $ "Part 2: " ++ show (product bot)

topNumbers :: [Int] -> [(Int, Int)] -> [(Int, Int)]
topNumbers [] [] = []
topNumbers [] top = sortBy compare' top
topNumbers (x:xs) top
  | findCount x top == -1 = topNumbers xs (top ++ [(x,1)])
  | otherwise = topNumbers xs (replace top (x, findCount x top + 1))
  


findCount :: Int -> [(Int, Int)] -> Int
findCount _ [] = -1
findCount x ((a,b):xs) 
  | x == a = b
  | otherwise = findCount x xs


replace :: [(Int,Int)] -> (Int, Int) -> [(Int, Int)]
replace [] _ = []
replace ((a,b):as) (x,y)
  | a == x = (x,y):as
  | otherwise = (a,b) : replace as (x,y)

compare' :: (Int, Int) -> (Int, Int) -> Ordering
compare' (_,a) (_,b)
  | a < b = GT
  | a > b = LT
  | otherwise = EQ