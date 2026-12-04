--import qualified Day1 
import Day2

printTable :: Show a => [a] -> IO ()
printTable [] = print()
printTable [line] = putStr $ (show line) ++ "\n"
printTable (line:xs) = (putStr $ (show line) ++ " ") >> printTable xs

main :: IO ()
main = do
    let (test, day) = (False, "2")
    let path = (if test then "test" else "input") ++ day ++ ".txt"
    input <- readFile path
    let res = solve input 
    print $ fst res
    printTable $ snd res
