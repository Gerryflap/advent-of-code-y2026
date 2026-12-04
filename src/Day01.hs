module Day01 (
    buildMap,
    findAnswerDay01q1_test,
    findAnswerDay01q1,
    findAnswerDay01q2_test,
    findAnswerDay01q2
) where

import qualified Data.Map as Map
import qualified Data.List as List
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

-- Computes day 1, part 2. Do the same, but then without the reverse :3
day01q2 :: [Int] -> Int
day01q2 inp = foldr (*) 1 $ map fst $ take 3 $ sortedCounts
                where sortedCounts = List.sortOn snd $ Map.toList $ buildMap inp


-- ============= Final functions =============
findAnswerDay01q1_test :: IO ()
findAnswerDay01q1_test = runOnFile day01q1 parseLinesToInts "data/test01.txt"
                        where parseLinesToInts = parseLinesToType :: (String -> [Int])

findAnswerDay01q1 :: IO ()
findAnswerDay01q1 = runOnFile day01q1 parseLinesToInts "data/real01.txt"
                    where parseLinesToInts = parseLinesToType :: (String -> [Int])

findAnswerDay01q2_test :: IO ()
findAnswerDay01q2_test = runOnFile day01q2 parseLinesToInts "data/test01.txt"
                        where parseLinesToInts = parseLinesToType :: (String -> [Int])

findAnswerDay01q2 :: IO ()
findAnswerDay01q2 = runOnFile day01q2 parseLinesToInts "data/real01.txt"
                    where parseLinesToInts = parseLinesToType :: (String -> [Int])