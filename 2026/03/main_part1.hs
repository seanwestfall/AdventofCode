import qualified Data.Set as Set

type Point = (Int, Int)

parseGrid :: [String] -> Set.Set Point
parseGrid rows =
    Set.fromList
        [ (x, y)
        | (y, row) <- zip [0..] rows
        , (x, c)   <- zip [0..] row
        , c == '#'
        ]

solve :: [String] -> Int
solve rows =
    length
        [ ()
        | (x, y) <- Set.toList trees
        , d <- [1 .. min (width - x - 1) (height - y - 1)]
        , Set.member (x + d, y) trees
        , Set.member (x, y + d) trees
        , Set.member (x + d, y + d) trees
        ]
    where
        trees  = parseGrid rows
        height = length rows
        width  = length (head rows)

main :: IO ()
main = do
    contents <- readFile "./data/input_part1.txt"
    print (solve (lines contents))
