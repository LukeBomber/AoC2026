module Day1 where

import qualified Data.HashMap as HM    
import qualified Data.Sort as S


solve :: [String] -> (Int,[(Int,Int)])
solve input =
    let part1 = False in
    -- swap a2, b2 to swap between a2,b2
    let parse = S.sortBy (\(_,a2) (_,b2) -> if part1 then compare b2 a2 else compare a2 b2) $ HM.toList $ foldl (\hashmap x ->  (HM.insertWith (\new old -> old+new) (read x) (1 :: Int)) hashmap) HM.empty input 
    in (foldl (\acc (x,_) -> acc*x) 1 (take 3 parse), [])

  