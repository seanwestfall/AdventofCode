
import qualified Data.IntMap.Strict as IM
import Data.Char (isSpace)

type Barcode = String
type Constraint = (Int, Char)

knownColors :: Barcode -> [Constraint]
knownColors =
    filter ((/= '?') . snd) . zip [0..]

validPeriod :: [Constraint] -> Int -> Bool
validPeriod known k = go IM.empty known
    where
        go _ [] = True

        go seen ((i, c):xs) =
            let r = i `mod` k
            in case IM.lookup r seen of
                Nothing ->
                    go (IM.insert r c seen) xs

                Just previous ->
                    previous == c && go seen xs

minInstructions :: Barcode -> Int
minInstructions barcode =
    head
        [ k
        | k <- [1..]
        , validPeriod known k
        ]
    where
        known = knownColors barcode

main :: IO ()
main = do
    contents <- readFile "./data/input.txt"
    let barcode = filter (not . isSpace) contents
    print (minInstructions barcode)

