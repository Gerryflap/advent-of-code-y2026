module Day02 (
    day2q1,
    day2q2,
    findAnswerDay02q1,
    findAnswerDay02q2
) where

import qualified Data.List as List
import Data.Maybe (fromJust)   
import Util

cycle1 :: [Char]
cycle1 = "roygbv"

-- Distance from char "from" to char "to" in the given pattern "elems", assuming we can cycle through the string
distance :: [Char] -> Char -> Char -> Int
distance elems from to  | idx1 < idx2 = idx2 - idx1
                        | otherwise = idx2 - idx1 + (length elems)
                        where 
                            idx1 = fromJust $ List.elemIndex from elems
                            idx2 = fromJust $ List.elemIndex to elems


distance1 :: Char -> Char -> Int
distance1 = distance cycle1

day2q1 :: [Char] -> Int
day2q1 instr = foldr (+) 0 $ map (uncurry distance1) $ zip ('r':instr) instr

-- Why try to be smart when you can just hard-code it :3
optimalOrder :: String
optimalOrder = "rvbgyo"


optimalProgram :: String -> String
optimalProgram = optimalProgram' optimalOrder

optimalProgram' :: String -> String -> String 
optimalProgram' [] program = []
optimalProgram' (c:cs) program = c_rep ++ (optimalProgram' cs program)
                            where
                                amnt = (length $ filter (==c) program)
                                c_rep = take amnt (repeat c)

day2q2 :: [Char] -> Int
day2q2 = day2q1.optimalProgram

-- ============= Final functions =============
findAnswerDay02q1 :: IO ()
findAnswerDay02q1 = runOnFile day2q1 id "data/real02.txt"

findAnswerDay02q2 :: IO ()
findAnswerDay02q2 = runOnFile day2q2 id "data/real02.txt"