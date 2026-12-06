import Data.Char (isSpace)
import Data.List (elemIndex)
import Data.Maybe (fromJust)

{-
colorIndex :: Char -> Integer
colorIndex 'r' = 0
colorIndex 'o' = 1
colorIndex 'y' = 2
colorIndex 'g' = 3
colorIndex 'b' = 4
colorIndex 'v' = 5
colorIndex c = error ("Invalid color: " ++ [c])
-}

colorIndex :: Char -> Int
colorIndex c = fromJust (elemIndex c "roygbv")

distance :: Char -> Char -> Int
distance from to =
    ((colorIndex to - colorIndex from - 1) `mod` 6) + 1

solve :: String -> Int
solve program =
    sum $ zipWith distance ('r' : program) program

rearrange :: String -> String
rearrange xs =
    concatMap (\c -> filter (== c) xs) "rvbgyo"

main :: IO ()
main = do
    contents <- readFile "./data/input_part2.txt"
    let program = filter (not . isSpace) contents

    {- print (solve program) -}
    putStrLn $ "Part 1: " ++ show (solve program)
    putStrLn $ "Part 2: " ++ show (solve (rearrange program))
