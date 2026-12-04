module Day03 (
    testGrid,
    day3q1,
    findAnswerDay03q1,
    findAnswerDay03q1test
) where

import qualified Data.Array as A
import Util

type Grid = A.Array (Int, Int) Bool


testGrid :: Grid
testGrid = A.listArray ((0,0), (3,3)) [
        True ,False,False, True,
        False,False,False,False,
        False,False,False,False,
        True ,False,False, True
    ]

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
                ls = lines s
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

-- ============= Final functions =============
findAnswerDay03q1test :: IO ()
findAnswerDay03q1test = runOnFile day3q1 parseGrid "data/test03.txt"

findAnswerDay03q1 :: IO ()
findAnswerDay03q1 = runOnFile day3q1 parseGrid "data/real03.txt"