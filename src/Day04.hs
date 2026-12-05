module Day04 (
    findAnswerDay04q1,
    findAnswerDay04q2,
    findAnswerDay04q1test,
    findAnswerDay04q2test,
) where
import Data.List (find)
import Data.Maybe (catMaybes)
import Util (runOnFile)

type Instructions = [Char]

type Barcode = [Char]

-- Find the shortest set of valid instructions for the given bar code. 
findShortestInstrs :: Barcode -> Instructions
findShortestInstrs code = head justs
                        where
                            results :: [Maybe Instructions]
                            results = map (findInstrs code) [1..]

                            justs = catMaybes results

-- Returns the matching list of instructions of length n for this barcode, if it exists
findInstrs :: Barcode -> Int -> Maybe Instructions
findInstrs code n = findInstrs' code [] (take n $ repeat '?')


-- Helper function containing the core logic of the solution, has 3 arguments:
--  - code :: Barcode = the remaining barcode to match
--  - ni :: Instructions = Buffer of containing the new instructions matched this cycle
--  - oi :: Instructions = Buffer of old instructions still to match this cycle
--
-- Note: this helper function always works on a single length of instructions, it should be given an oi of a specific length
--          and will never append or remove values from the instructions, only replace '?' with another value
--
-- The algorithm constantly cycles through the old instructions while moving over the barcode.
-- If the old instruction character matches the character in the barcode (or is '?'), we continue
-- If it is a '?' and the barcode character isn't, we replace the '?' with the barcode character
-- If the instructions say a different character than the one in the barcode, it means there's a conflict and thus no solution at this length
findInstrs' :: Barcode -> Instructions -> Instructions -> Maybe Instructions
-- Terminal cases for a successful match. Collect the final instructions and return them
findInstrs' [] ni [] = Just (reverse ni) 
findInstrs' [] ni (i:oi) = findInstrs' [] (i:ni) oi

-- Swap new instructions to old instructions and continue
findInstrs' code ni [] = findInstrs' code [] (reverse ni)

-- Main matching loop
findInstrs' (c:cs) ni (i:oi) | c == '?' = findInstrs' cs (i:ni) oi -- barcode character is a '?', so we always match it
                            | i == '?' || i == c = findInstrs' cs (c:ni) oi -- Character can be part of instructions, so it will be
                            | otherwise = Nothing -- We encountered a different character than the one in our candidate instructions, so there is no sequence of this length


day4q1 :: [Barcode] -> Int
day4q1 codes = sum $ map (\code -> length $ findShortestInstrs code) codes

-- ============= Final functions =============
findAnswerDay04q1 :: IO ()
findAnswerDay04q1 = runOnFile day4q1 lines "data/real04.txt"

findAnswerDay04q1test :: IO ()
findAnswerDay04q1test = runOnFile day4q1 lines "data/test04.txt"


findAnswerDay04q2 :: IO ()
findAnswerDay04q2 = runOnFile day4q1 (pure.concat.lines) "data/real04.txt"

findAnswerDay04q2test :: IO ()
findAnswerDay04q2test = runOnFile day4q1 (pure.concat.lines) "data/test04-2.txt"
