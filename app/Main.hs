--import Day1 
--import Day2
import Day3

printTable :: Show a => [a] -> IO ()
printTable [] = print()
printTable [line] = putStr $ (show line) ++ "\n"
printTable (line:xs) = (putStr $ (show line) ++ " ") >> printTable xs

main :: IO ()
main = do
    let (test, day) = (True, "3")
    let path = (if test then "test" else "input") ++ day ++ ".txt"
    input <- fmap (map (filter (/= '\r')) . lines) $ readFile path
    let res = solve input 
    print $ res
