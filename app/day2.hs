module Day1 where

import qualified Dict 

solve = part1


dict :: Dict Char Int 
dict =
  Dict.fromList 
    [
      ('r', 0),
      ('o', 1),
      ('y', 2),
      ('g', 3),
      ('b', 4),
      ('v', 5)
    ]

part1 :: String -> Int 
part1 input = 
  let input = map (\x -> fromJust $ get x dict)
