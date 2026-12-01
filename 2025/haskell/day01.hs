{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
import FileReader
import Data.List

main :: IO ()
main = do
  readContents <- readF' "test"
  -- print readContents
  print $ part1 (convert readContents) 50

data OpInt = L Int | R Int deriving (Show, Eq)

convert :: [String] -> [OpInt]
convert [] = []
convert (('L':xs):rest) = L (read xs) : convert rest
convert (('R':xs):rest) = R (read xs) : convert rest

part1 :: [OpInt] -> Int -> Int
part1 [] curr = 0
part1 (op : rest) curr = zcount + part1 rest curr'
  where curr' = doMath curr op
        zcount = if curr' == 0 then 1 else 0

doMath :: Int -> OpInt -> Int
doMath curr x
  | curr' > 99 = curr' - 100
  | curr' < 0 = 100 - negate curr'
  | otherwise = curr'
  where curr' = curr + (case x of
                      L n -> -n
                      R n -> n)