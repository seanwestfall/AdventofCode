import Data.List (sort, group, sortOn)
import Data.Ord (Down(..))

solve :: [Integer] -> Integer
solve =
    product
    . map fst
    . take 3
    . sortOn (Down . snd)
    . map (\xs -> (head xs, length xs))
    . group
    . sort

main :: IO ()
main = do
    contents <- readFile "./data/input.txt"
    let ids = map read (lines contents) :: [Integer]
    print (solve ids)
