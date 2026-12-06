import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import qualified Data.Sequence as Q
import Data.Sequence (ViewL(..), (|>))
import Data.List (foldl', minimumBy)
import Data.Ord (comparing)

type Node = Int
type Edge = (Node, Node)
type Graph = IM.IntMap IS.IntSet

splitOn :: Char -> String -> [String]
splitOn delimiter xs =
    case break (== delimiter) xs of
        (a, [])     -> [a]
        (a, _:rest) -> a : splitOn delimiter rest

parseLine :: String -> [Edge]
parseLine line =
    let (a, rest) = break (== '-') line
        neighbors = splitOn ',' (drop 1 rest)
    in [(read a, read b) | b <- neighbors]

buildGraph :: [Edge] -> Graph
buildGraph = foldl' addEdge IM.empty
    where
        addEdge graph (a, b) =
            IM.insertWith IS.union b (IS.singleton a)
            $ IM.insertWith IS.union a (IS.singleton b)
            $ graph

bfs :: Graph -> Node -> IM.IntMap Int
bfs graph start =
    go (Q.singleton start) (IM.singleton start 0)
    where
        go queue distances =
            case Q.viewl queue of
                EmptyL -> distances

                node :< rest ->
                    let d = distances IM.! node

                        neighbors =
                            IM.findWithDefault IS.empty node graph

                        unseen =
                            filter (`IM.notMember` distances)
                            (IS.toList neighbors)

                        distances' =
                            foldl'
                                (\m n -> IM.insert n (d + 1) m)
                                distances
                                unseen

                        queue' = foldl' (|>) rest unseen

                    in go queue' distances'

type Point = (Int, Int)
type Transform = Point -> Point

add :: Point -> Point -> Point
add (x, y) (a, b) = (x + a, y + b)

sub :: Point -> Point -> Point
sub (x, y) (a, b) = (x - a, y - b)

reconstruct :: Graph -> IM.IntMap Point
reconstruct graph =
    IM.mapWithKey coordinates distA
    where
        corners =
            IM.keys $ IM.filter ((== 2) . IS.size) graph

        a = head corners

        distA = bfs graph a

        b = minimumBy
                (comparing (distA IM.!))
                (filter (/= a) corners)

        distB = bfs graph b

        l = distA IM.! b

        coordinates node da =
            let db = distB IM.! node
                x = (da - db + l) `div` 2
                y = (da + db - l) `div` 2
            in (x, y)

orientations :: [Transform]
orientations =
    [ \(x,y) -> ( x,  y)
    , \(x,y) -> (-y,  x)
    , \(x,y) -> (-x, -y)
    , \(x,y) -> ( y, -x)
    , \(x,y) -> (-x,  y)
    , \(x,y) -> (-y, -x)
    , \(x,y) -> ( x, -y)
    , \(x,y) -> ( y,  x)
    ]

solve :: Graph -> Point
solve graph =
    head
        [ transform (positions IM.! 2026)
        | orientation <- orientations

        , let offset =
                (47, 30) `sub`
                orientation (positions IM.! 1)

        , let transform p =
                orientation p `add` offset

        , transform (positions IM.! 2) == (29, 59)
        , transform (positions IM.! 3) == (56, 35)
        ]
    where
        positions = reconstruct graph

main :: IO ()
main = do
    contents <- readFile "./data/input.txt"

    let edges = concatMap parseLine
              $ filter (not . null)
              $ lines contents

        graph = buildGraph edges

        (x, y) = solve graph

    putStrLn (show x ++ "," ++ show y)

