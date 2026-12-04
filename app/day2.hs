module Day2 where

import qualified Data.Map as M
import qualified Data.Sort as S
import Data.Maybe

solve :: String -> (Int,[Int])
solve = part2

dict :: M.Map Char Int 
dict =
  M.fromList 
    [
      ('r', 0),
      ('o', 1),
      ('y', 2),
      ('g', 3),
      ('b', 4),
      ('v', 5)
    ]

part1 :: String -> (Int,[Int])
part1 input = 
  let inputInt = map (\x -> fromJust $ M.lookup x dict) input 
  in 
    (fst $ foldl (\(sums, latest) next -> 
    (sums + 1 +
    (next - (latest + 1)) `mod` 6
    ,next)
  ) (0,0) inputInt,inputInt)


part2 :: String -> (Int,[Int])
part2 input = 
  let dictn = M.insert 'r' 6 dict in
  let inputInt = reverse $ S.sort $ map (\x -> fromJust $ M.lookup x dictn) input
  in 
    (fst $ foldl (\(sums, latest) next -> 
    (sums + 1 +
    (next - (latest + 1)) `mod` 6
    ,next)
  ) (0,0) inputInt,inputInt)
