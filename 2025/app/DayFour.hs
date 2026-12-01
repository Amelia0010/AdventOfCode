module DayFour where

calculate :: IO ()
calculate = do
    contents <- readFile "4.txt"
    putStrLn ("Part one: " ++ show (reachableRolls (lines contents)))

reachableRolls :: [String] -> Int
