
import qualified Data.Set as Set
import Numeric (showOct)

type Button = Integer -> Integer

append :: Integer -> Button
append a n =
    n * 10 ^ length (show a) + a

multiply :: Integer -> Button
multiply a n = n * a

divide :: Integer -> Button
divide a n = n `div` a

replace :: Char -> Char -> Button
replace a b n =
    read $ map (\c -> if c == a then b else c) (show n)

octal :: Button
octal n = read (showOct n "")

backspace :: Button
backspace n = n `div` 10

buttons :: [Button]
buttons =
    [ append 5
    , multiply 6
    , replace '1' '9'
    , octal
    , divide 3
    , append 3
    , multiply 7
    , backspace
    , replace '0' '9'
    ]

step :: [Button] -> Set.Set Integer -> Set.Set Integer
step bs states =
    Set.fromList
        [ button n
        | n <- Set.toList states
        , button <- bs
        ]

reachable :: [Button] -> Int -> Set.Set Integer
reachable bs presses =
    Set.unions
        $ take (presses + 1)
        $ iterate (step bs) (Set.singleton 0)

solve :: [Button] -> Integer
solve bs = sum (reachable bs 3)

main :: IO ()
main = print (solve buttons)

