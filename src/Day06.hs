module Day06 (
    computeDistanceMap,
    day6q1,
    findAnswerDay06q1,
    findAnswerDay06q1test,
    findAnswerDay06q2,
    findAnswerDay06q2test,
    parseInputQ1,
    fillNeighbours,
    day6q2
) where

import qualified Data.Map as M
import Data.Foldable (maximumBy, find)
import Data.Ord (comparing)
import Util ( runOnFile )
import Data.Maybe (fromJust)
import Debug.Trace (trace)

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

-- Part 2: electric graphaloo

-- Okay, so, I have a brilliant plan.
-- We do the following:
-- - Pick one corner, this is to be (0,0) in our coordinate system
-- - Pick one neigbour, this will be the x-axis direction. All vertices with 3 or 2 neighbours will be 0 distance from the x-axis
-- - The other neighbour, and everything along that edge, will be 0 distance to y
-- - Compute the x and y min distance maps to get x and y coordinates
-- - Compute the conversion between our system and the given system. Use ID 1 as the pivot point and 2 for determining + or - for x and y axis
-- - Convert the position for ID 2026 and return it

day6q2 :: (Int, Int) -> (Int, Int) -> Int -> [(Int, Int)] ->  (Int, Int)
day6q2 (v1x, v1y) (v2x, v2y) i edges = trace (show rot ++ ", " ++ (show (xv, yv)) ++ (show (xo, yo))) (x, y)
                where
                    -- Init the neighbor set and init state
                    nbss = fillNeighbours edges
                    initState = S {
                                nbs = nbss,
                                dists = M.empty
                            }

                    -- Select a zero point as one of the corners
                    zeroPoint = fst $ fromJust $ find (\(_,v) -> (length v) == 2) $ M.toList $ nbss
                    -- It'll be fine
                    (xn:yn:[]) = nbss M.! zeroPoint

                    xfrontier = genFrontier nbss zeroPoint (Just xn)
                    yfrontier = genFrontier nbss zeroPoint (Just yn)

                    xmap = dists.snd $ computeDistanceMap' initState xfrontier
                    ymap = dists.snd $ computeDistanceMap' initState yfrontier

                    xmax = maximum $ map snd $ M.toList xmap
                    ymax = maximum $ map snd $ M.toList ymap

                    (x1, y1) = (xmap M.! 1, ymap M.! 1)
                    (x2, y2) = (xmap M.! 2, ymap M.! 2)

                    rot = getRot (x1 - x2, y1 - y2) (v1x - v2x, v1y - v2y) (xmax, ymax)
                    (x1r, y1r) = applyRot rot (x1, y1)
                    (xo, yo) = (v1x - x1r, v1y - y1r)
                    (xv, yv) = applyRot rot (xmap M.! i, ymap M.! i)
                    (x, y) = (xo + xv, yo + yv)

                    

                    
getRot :: (Int, Int) -> (Int, Int) -> (Int, Int)-> Int
getRot (xd, yd) (rxd, ryd)  (xm,ym) | rxd == xd && ryd == yd = 0
                                    | rxd == yd && ryd == (- xd) = 1
                                    | rxd == (- xd) && ryd == (- yd) = 2
                                    | rxd == (- yd) && ryd == xd = 3
                                    | otherwise = error $ "World is broken " ++ (show (xd, yd)) ++ ", " ++ (show (rxd, ryd)) ++ "; " ++ (show (xm,ym))

applyRot :: Int -> (Int, Int) -> (Int, Int)
applyRot 0 (x, y) = (x, y)
applyRot 1 (x, y) = (y, -x)
applyRot 2 (x, y) = (-x, -y)
applyRot 3 (x, y) = (-y, x)
applyRot _ _ = error "YOU ARE A BAD USER!"


genFrontier :: NeighbourMap -> Int -> Maybe Int -> [(Int, Int)]
genFrontier _ prev Nothing = [(prev, 0)]
genFrontier nbss prev (Just curr)   | length c_nbs == 3 = (prev, 0):(genFrontier nbss curr nxt)
                                    | otherwise = [(prev, 0), (curr, 0)]
                            where 
                                c_nbs = nbss M.! curr
                                nxt = find (\n -> n /= prev && 4 > (length $ nbss M.! n)) $ c_nbs


-- ============= Final functions =============
findAnswerDay06q1 :: IO ()
findAnswerDay06q1 = runOnFile day6q1 parseInputQ1 "data/real06.txt"

findAnswerDay06q1test :: IO ()
findAnswerDay06q1test = runOnFile day6q1 parseInputQ1 "data/test06.txt"

findAnswerDay06q2 :: IO ()
findAnswerDay06q2 = runOnFile (day6q2 (47,30) (29,59) 2026) parseInputQ1 "data/real06.txt"

findAnswerDay06q2test :: IO ()
findAnswerDay06q2test = runOnFile (day6q2 (11,20) (10,22) 7) parseInputQ1 "data/test06.txt"