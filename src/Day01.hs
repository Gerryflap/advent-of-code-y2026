module Day01 (
    buildMap,
    day01q1,
    findAnswerDay01q1_test
) where

import qualified Data.Map as Map
import Data.List as List
import Util

-- Builds a map/dictionary of IDs -> count
buildMap :: [Int] -> (Map.Map Int Int)
buildMap inp = foldr incrementValue Map.empty inp
                where 
                    incrementValue :: Int -> (Map.Map Int Int) -> (Map.Map Int Int)
                    incrementValue v m = Map.insertWith (+) v 1 m

-- Computes day 1, part 1
day01q1 :: [Int] -> Int
day01q1 inp = foldr (*) 1 $ map fst $ take 3 $ sortedCounts
                where sortedCounts = reverse $ List.sortOn snd $ Map.toList $ buildMap inp

findAnswerDay01q1_test = runOnFile day01q1 parseLinesToInts "data/test01.txt"
                  where parseLinesToInts = parseLinesToType :: (String -> [Int])