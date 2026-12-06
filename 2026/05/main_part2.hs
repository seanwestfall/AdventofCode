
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

safePress :: Button -> Integer -> Integer
safePress button n =
    let result = button n
    in if result > 9999 then n else result

reachable :: [Button] -> Set.Set Integer
reachable bs = go initial initial
    where
        initial = Set.singleton 0

        go visited frontier
            | Set.null frontier = visited
            | otherwise =
                let candidates = Set.fromList
                        [ safePress button n
                        | n <- Set.toList frontier
                        , button <- bs
                        ]

                    newStates = Set.difference candidates visited
                    visited'  = Set.union visited newStates

                in go visited' newStates

solve :: [Button] -> Integer
solve = sum . reachable

main :: IO ()
main = print (solve buttons)

