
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

solve :: Graph -> Node
solve graph =
    minimumBy (comparing score) (IM.keys graph)
    where
        corners =
            IM.keys $ IM.filter ((== 2) . IS.size) graph

        distances =
            map (bfs graph) corners

        score node =
            maximum [d IM.! node | d <- distances]

main :: IO ()
main = do
    contents <- readFile "./data/input.txt"

    let edges = concatMap parseLine
              $ filter (not . null)
              $ lines contents

        graph = buildGraph edges

    print (solve graph)

