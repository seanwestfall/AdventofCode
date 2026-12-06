import Data.Char (isSpace)

colorIndex :: Char -> Integer
colorIndex 'r' = 0
colorIndex 'o' = 1
colorIndex 'y' = 2
colorIndex 'g' = 3
colorIndex 'b' = 4
colorIndex 'v' = 5
colorIndex c = error ("Invalid color: " ++ [c])

distance :: Char -> Char -> Integer
distance from to =
    ((colorIndex to - colorIndex from - 1) `mod` 6) + 1

solve :: String -> Integer
solve program =
    sum $ zipWith distance ('r' : program) program

main :: IO ()
main = do
    contents <- readFile "./data/input_part1.txt"
    let program = filter (not . isSpace) contents
    print (solve program)
