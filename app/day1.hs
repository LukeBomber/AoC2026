module Day1 where

import qualified Data.HashMap as HM    
import qualified Data.Sort as S


solve :: [String] -> (Int,[(Int,Int)])
solve input = 
    let parse = S.sortBy (\(_,a2) (_,b2) -> compare a2 b2) $ HM.toList $ foldl (\hashmap x ->  (HM.insertWith (\new old -> old+new) (read x) (1 :: Int)) hashmap) HM.empty input 
    --let parse = reverse parse 
    in (foldl (\acc (x,_) -> acc*x) 1 (take 3 parse), [])
    --in 3