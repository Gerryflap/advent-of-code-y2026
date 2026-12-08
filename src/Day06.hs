module Day06 (
    computeDistanceMap,
    day6q1,
    findAnswerDay06q1,
    findAnswerDay06q1test,
    parseInputQ1,
    fillNeighbours
) where

import qualified Data.Map as M
import Data.Foldable (maximumBy)
import Data.Ord (comparing)
import Util ( runOnFile )

type NeighbourMap = M.Map Int [Int]

type DistMap = M.Map Int Int

data DState = S {
    nbs :: NeighbourMap,
    dists :: DistMap
}

computeDistanceMap :: [(Int, Int)] -> DistMap
computeDistanceMap edges = dists.snd $ computeDistanceMap' initState seededFrontier
                        where
                            initState = S {
                                nbs = fillNeighbours edges,
                                dists = M.empty
                            }

                            -- For all nodes with exactly 2 neighbours (the corners of the grid), add them to the frontier with new distance 0
                            seededFrontier = map (\(n, _) -> (n, 0)) $ filter (\(_, nbss) -> (length nbss) == 2) $ M.toList (nbs initState)

fillNeighbours :: [(Int, Int)] -> NeighbourMap
fillNeighbours [] = M.empty
fillNeighbours ((v1, v2):edges) = M.insertWith (++) v1 [v2] $ fillNeighbours edges

computeDistanceMap' :: DState -> [(Int, Int)] -> ([(Int, Int)], DState)
computeDistanceMap' s [] = ([], s)
computeDistanceMap' s (node:frontier) = computeDistanceMap' s' (toAdd ++ frontier)
                            where
                                (toAdd, s') = updateState s node


updateState :: DState -> (Int, Int) -> ([(Int, Int)], DState)
updateState s (node, ndist) | dist == -1 || ndist < dist = (toExplore, nstate)
                            | otherwise = ([], s)
                            where
                                -- Lookup the currently known shortest distance to a corner
                                dist :: Int
                                dist = M.findWithDefault (-1) node (dists s)

                                -- Neighbours for the current node (this map should always have a value for every node)
                                nbsv :: [Int]
                                nbsv = (nbs s) M.! node

                                -- List of (node, new distance) to add to the frontier. 
                                -- Note: this value is only computed when the distance of the current node is updated
                                toExplore :: [(Int, Int)]
                                toExplore = map (\n -> (n, ndist + 1)) nbsv

                                -- Update the dists in the new state, only evaluated when a new state is needed
                                nstate :: DState
                                nstate = s {
                                    dists = M.insert node ndist (dists s)
                                }


day6q1 :: [(Int, Int)] -> Int
day6q1 edges = fst $ maximumBy (comparing snd) $ M.toList $ computeDistanceMap edges

-- Parses the input string and returns edges. Note: if (x,y) exists, so will (y,x). Duplicates may occur depending on the input
parseInputQ1 :: String -> [(Int, Int)]
parseInputQ1 s = edges ++ edgesInv
                where
                    edges = concat $ map (\l -> parseInputLine l [] (-1)) $ lines s
                    edgesInv = map (\(x,y) -> (y,x)) edges


-- Parses input lines of form "123-45,67,8,9" and returns a directed set of edges, in this case [(123,45), (123,67), (123,8), (123,9)]
parseInputLine :: String -> String -> Int -> [(Int, Int)]
-- Terminal case, no more string to parse on this line
parseInputLine [] [] _ = error "Unexpected EOF"
parseInputLine [] token n = [(n, read $ reverse token)]
-- Matching of the '-' token, which ends the initial node number and thus sets it for the rest of the parsed line
parseInputLine ('-':cs) token (-1) = parseInputLine cs [] (read $ reverse token)
parseInputLine str@('-':_) _ _ = error ("Encountered a second '-' in a string: \"" ++ str ++ "\"!")
-- Matching ',' values
parseInputLine (',':_) _ (-1) = error ("Encountered a ',' while no '-' was encountered. This is not very nice :'(")
-- If ',' happens and an n is set, add edge between the n and the number that was just parsed before (called "token") and clear token
parseInputLine (',':cs) token n = (n, read $ reverse token):parseInputLine cs [] n
-- Othewise, just expand the token
parseInputLine (c:cs) token n = parseInputLine cs (c:token) n

-- ============= Final functions =============
findAnswerDay06q1 :: IO ()
findAnswerDay06q1 = runOnFile day6q1 parseInputQ1 "data/real06.txt"

findAnswerDay06q1test :: IO ()
findAnswerDay06q1test = runOnFile day6q1 parseInputQ1 "data/test06.txt"