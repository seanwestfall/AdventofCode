import qualified Data.Set as Set

type Point = (Int, Int)
type Vector = (Int, Int)

add :: Point -> Vector -> Point
add (x, y) (dx, dy) = (x + dx, y + dy)

sub :: Point -> Point -> Vector
sub (x, y) (u, v) = (x - u, y - v)

rotate90 :: Vector -> Vector
rotate90 (x, y) = (-y, x)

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
    (`div` 4) $ length
        [ ()
        | a <- points
        , b <- points
        , a /= b
        , let v = rotate90 (b `sub` a)
        , Set.member (a `add` v) trees
        , Set.member (b `add` v) trees
        ]
    where
        trees  = parseGrid rows
        points = Set.toList trees

main :: IO ()
main =
    readFile "./data/input_part1.txt"
    >>= print . solve . lines
