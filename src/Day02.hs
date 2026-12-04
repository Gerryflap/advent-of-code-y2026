module Day02 (
    day1q1
) where

import qualified Data.List as List

cycle1 :: [Char]
cycle1 = "roygbv"

-- Distance from char "from" to char "to" in the given pattern "elems", assuming we can cycle through the string
distance :: [Char] -> Char -> Char -> Int
distance elems from to = distance' idx1 idx2 (length elems)
                        where 
                            idx1 = List.elemIndex from elems
                            idx2 = List.elemIndex to elems

                            distance' :: Maybe Int -> Maybe Int -> Int -> Int
                            distance' Nothing _ _ = error "Cannot find index of 'from'"
                            distance' _ Nothing _ = error "Cannot find index of 'to'"
                            distance' (Just i1) (Just i2) l     | i1 < i2 = i2 - i1
                                                                | otherwise = i2 - i1 + l

distance1 :: Char -> Char -> Int
distance1 = distance cycle1

day1q1 :: [Char] -> Int
day1q1 instr = foldr (+) 0 $ map (uncurry distance1) $ zip ('r':instr) instr