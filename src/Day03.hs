module Day03 (
    testGrid,
    testGrid2,
    day3q1,
    findAnswerDay03q1,
    findAnswerDay03q1test,
    findAnswerDay03q2,
    findAnswerDay03q2test,
    genRotBox',
    genRotBox,
    isRotBox,
    inBounds
) where

import qualified Data.Array as A
import Util
import Data.List (transpose)

type Grid = A.Array (Int, Int) Bool


testGrid :: Grid
testGrid = A.listArray ((0,0), (3,3)) [
        True ,False,False, True,
        False,False,False,False,
        False,False,False,False,
        True ,False,False, True
    ]

testGrid2 :: Grid
testGrid2 = A.listArray ((0,0), (4,4)) [
        False, False ,False, True, False,
        True, False, False, False, False,
        False, False, False, False, False,
        False, False, False, False, True,
        False, True, False, False, False
    ]

-- ============= Part 1 =============

-- Counts the number of boxes from the given coordinates, at all possible distances from that point
-- The point will always be seen as the top-left corner of the box, only boxes that are possible in that sense are counted
countBoxesAt :: Grid -> (Int, Int) -> Int
countBoxesAt g (x, y)  =  length $ filter isBox $ [1..maxSize]
                        where
                            -- The maximum size that we can expand
                            (_, (xmax,ymax)) = A.bounds g
                            xdiff = xmax - x
                            ydiff = ymax - y
                            maxSize = min xdiff ydiff

                            -- Checks all 4 corners of the box, returning true if they all contain trees
                            isBox :: Int -> Bool
                            isBox l = (g A.! (x,y))  && (g A.! (x,y + l)) && (g A.! (x + l,y + l)) && (g A.! (x + l,y))

parseGrid :: String -> Grid
parseGrid s = A.listArray ((0,0), (xmax, ymax)) bools
            where
                ls = transpose $ lines s
                h = length ls
                -- Haskell doesn't like that we don't know for sure whether there are elements here. But we do, so it'll just have to deal with it.
                -- Sowwy Haskell :3
                w = length $ head ls

                xmax = w - 1
                ymax = h - 1

                -- I use `concat ls` here because it's an easy way to get rid of those pesky newlines
                bools = map ((==) '#') $ concat ls


day3q1 :: Grid -> Int
day3q1 g = sum $ map (countBoxesAt g) $ A.indices g


-- ============= Part 2 =============
-- This solution describes a rotated box as an (x,y) starting point and 
--  a (dx,dy) tuple of deltas. 
-- A box from part 1 will always be of the form (0, y) in this notation.
-- After generating a corner, (dx, dy) are rotated 90 degrees to generate the next corner, etc

-- Returns whether the given indices are within bounds of the grid
inBounds :: Grid -> (Int, Int) -> Bool
inBounds g (x,y) = xmin <= x && x <= xmax && ymin <= y && y <= ymax
                    where
                        ((xmin, ymin), (xmax, ymax)) = A.bounds g

-- Whether the given grid contains a rotated box starting at (x,y) with deltas (dx,dy)
isRotBox :: Grid -> (Int, Int) -> (Int, Int) -> Bool
isRotBox g coords diffs | allInBounds = allTrees
                        | otherwise = False
                        where
                            boxCoords = genRotBox coords diffs
                            allInBounds = all (inBounds g) boxCoords
                            allTrees = all ((A.!) g) boxCoords


                        
-- Generates the 4 corners of a rotated box with starting at (x,y) and with delta (dx, dy) to the next corner
genRotBox :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
genRotBox coords diffs = take 4 $ genRotBox' coords diffs

-- Generates an infinite list of corners of a rotated box with starting at (x,y) and with delta (dx, dy)
genRotBox' :: (Int, Int) -> (Int, Int) -> [(Int, Int)]
genRotBox'(x, y) (xdiff, ydiff) = (x, y):(genRotBox' (nx, ny) (ydiff, -1 * xdiff))
                                where
                                    nx = x + xdiff
                                    ny = y + ydiff

-- Counts the number of boxes from the given coordinates, at all possible distances and rotations from that point
-- The point will always be seen as the top-left corner of the box, only boxes that are possible in that sense are counted
countRotBoxesAt :: Grid -> (Int, Int) -> Int
countRotBoxesAt g (x, y)    | g A.! (x,y) = length $ filter (isRotBox g (x,y)) $ concat $ map coords $ [1..maxSize]
                            | otherwise = 0
                        where
                            -- The maximum size that we can expand
                            (_, (xmax,ymax)) = A.bounds g
                            xdiff = xmax - x
                            ydiff = ymax - y
                            maxSize = ydiff

                            -- This is correct because it is correct (proof left to reader)
                            xdiffs = [-x..0]

                            -- Coords for a given length
                            coords :: Int -> [(Int, Int)]
                            coords l = map (\xd -> (xd, l)) xdiffs

day3q2 :: Grid -> Int
day3q2 g = sum $ map (countRotBoxesAt g) $ A.indices g


-- ============= Final functions =============
findAnswerDay03q1test :: IO ()
findAnswerDay03q1test = runOnFile day3q1 parseGrid "data/test03.txt"

findAnswerDay03q1 :: IO ()
findAnswerDay03q1 = runOnFile day3q1 parseGrid "data/real03.txt"

findAnswerDay03q2test :: IO ()
findAnswerDay03q2test = runOnFile day3q2 parseGrid "data/test03-2.txt"

findAnswerDay03q2 :: IO ()
findAnswerDay03q2 = runOnFile day3q2 parseGrid "data/real03.txt"