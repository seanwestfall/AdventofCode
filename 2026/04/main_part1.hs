import Data.List (nub)

validPeriod :: String -> Int -> Bool
validPeriod barcode k =
    all compatible [0 .. k - 1]
    where
        indexed = zip [0..] barcode

        compatible r =
            length (nub
                [ c
                | (i, c) <- indexed
                , i `mod` k == r
                , c /= '?'
                ]) <= 1

minInstructions :: String -> Int
minInstructions barcode =
    head
        [ k
        | k <- [1 .. length barcode]
        , validPeriod barcode k
        ]

solve :: [String] -> Int
solve = sum . map minInstructions

main :: IO ()
main = do
    contents <- readFile "./data/input.txt"
    print (solve (filter (not . null) (lines contents)))

