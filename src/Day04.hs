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

matches :: Barcode -> Instructions -> Bool
matches code instr = matches' (cycle instr) code

matches' :: Instructions -> Barcode -> Bool
matches' _ [] = True
matches' [] _ = error "This cannot ever happen but I don't like the warning of non-exhaustive patterns so therefore there is this error message to cover the case."
matches' (i:is) (c:cs) =  (c == '?' || c == i) && (matches' is cs)

findShortestCode :: Barcode -> Instructions
findShortestCode code = head justs
                        where
                            results :: [Maybe Instructions]
                            results = map (findShortestCode' code) [1..]

                            justs = catMaybes results

findShortestCode' :: Barcode -> Int -> Maybe Instructions
findShortestCode' code n = find (matches code) $ genCodes n

genCodes :: Int -> [Instructions]
genCodes 0 = [[]]
genCodes n = concat $  map genlists codes
                        where
                            codes = genCodes (n-1)

                            genlists :: Instructions -> [Instructions]
                            genlists cs =  map (\c -> (c:cs)) colours

day4q1 :: [Barcode] -> Int
day4q1 codes = sum $ map (\code -> length $ findShortestCode code) codes

-- ============= Final functions =============
findAnswerDay04q1 :: IO ()
findAnswerDay04q1 = runOnFile day4q1 lines "data/real04.txt"

findAnswerDay04q1test :: IO ()
findAnswerDay04q1test = runOnFile day4q1 lines "data/test04.txt"


findAnswerDay04q2 :: IO ()
findAnswerDay04q2 = runOnFile day4q1 (pure.concat.lines) "data/real04.txt"

findAnswerDay04q2test :: IO ()
findAnswerDay04q2test = runOnFile day4q1 (pure.concat.lines) "data/test04.txt"
