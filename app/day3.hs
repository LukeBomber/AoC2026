{-# LANGUAGE PackageImports #-}
module Day3 where 
import Data.HashMap
import Data.Maybe
import Data.Array
import qualified "unordered-containers" Data.HashSet as S

solve = part1 

-- I should have used fucking arrays
-- And I should have made them sets
helper :: [String] -> Map Int [Int] -> Map Int [Int] -> Int -> (Map Int [Int], Map Int [Int])
helper input rows cols i = 
      case input of 
        [] -> (rows,cols)
        (hd : tl) -> 
          let (newrow, newcols, _) = 
                                    foldl (\(rowlst, columns, j) element -> 
                                      if (element == '#') then (j : rowlst, insertWith (\new old -> new ++ old) j [i] columns, j+1)
                                      else (rowlst, columns, j+1)
                                        ) ([], cols, 0) hd 
          in helper tl (insert i (reverse newrow) rows) newcols (i+1)

part1 :: [String] -> (Int)
part1 input = 
  let (rowss, tmp1) = helper input empty empty 0 in
  let colss = Data.HashMap.map reverse tmp1 in
  
  -- changed my mind, back to arrays
  let h = length input in 
  let w = length (head input) in
  let inputA = listArray ((0,0), (h-1,w-1)) (concat input) in
  let tmp2 = Prelude.map (
              uncurry (\(i,j) element -> 
                if (element /= '#') then 0 
                else  
                  case (Data.HashMap.lookup i rowss, Data.HashMap.lookup j colss) of 
                    (Just r, Just c) -> 
                      let r1 = Prelude.map (\bruh -> bruh-j) r in 
                      let c1 = Prelude.map (\bruhalso -> bruhalso-i) c in
                                foldl (\acc idx -> 
                                  if (inputA Data.Array.! (idx+i,idx+j)) == '#' then acc+1 else acc ) 0 
                                  (S.toList (S.fromList (Prelude.filter (>0) r1) `S.intersection` S.fromList (Prelude.filter (>0) c1)))
                    (_, _) -> 0
                )) (Data.Array.assocs inputA)
  in sum tmp2

  --in (fromJust $ Data.HashMap.lookup 1 rowss, fromJust $ Data.HashMap.lookup 1 colss)
