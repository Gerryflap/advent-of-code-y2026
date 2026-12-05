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

colours :: String
colours = "roygbv"

-- Whether the instructions match the given bar code
matches :: Barcode -> Instructions -> Bool
matches code instr = matches' (cycle instr) code

-- Helper fn
matches' :: Instructions -> Barcode -> Bool
matches' _ [] = True
matches' [] _ = error "This cannot ever happen but I don't like the warning of non-exhaustive patterns so therefore there is this error message to cover the case."
matches' (i:is) (c:cs) =  (c == '?' || c == i) && (matches' is cs)


-- Find the shortest set of valid instructions for the given bar code. 
findShortestInstrs :: Barcode -> Instructions
findShortestInstrs code = head justs
                        where
                            results :: [Maybe Instructions]
                            results = map (findShortestInstrs' code) [1..]

                            justs = catMaybes results

-- Searches all n-long sets of instructions and returns the matching one (if found)
findShortestInstrs' :: Barcode -> Int -> Maybe Instructions
findShortestInstrs' code n = find (matches code) $ genInstrs n

-- Generates all n-long lists of instructions
genInstrs :: Int -> [Instructions]
genInstrs 0 = [[]]
genInstrs n = concat $  map genlists codes
                        where
                            codes = genInstrs (n-1)

                            genlists :: Instructions -> [Instructions]
                            genlists cs =  map (\c -> (c:cs)) colours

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
findAnswerDay04q2test = runOnFile day4q1 (pure.concat.lines) "data/test04.txt"
