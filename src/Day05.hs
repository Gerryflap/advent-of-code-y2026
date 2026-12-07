module Day05 (
    findAnswerDay05q1,
    reachableNumbersInf,
    parse,
    findAnswerDay05q2
) where
import Data.Char (digitToInt, intToDigit)
import Data.List (isPrefixOf)
import qualified Data.Set as S
import Util (runOnFile)

-- Operations
data Operation = Append Char            -- [A]     
                | Mult Char             -- [*A]
                | Div Char              -- [/A]
                | Replace Char Char     -- [A->B]
                | Oct                   -- [oct]
                | Bcksp                 -- [bksp]
                deriving (Show);

-- Apply the operation 
apply :: Int -> Operation -> Int
apply d (Append c)      = d * 10 + (digitToInt c)
apply d (Mult c)        = d * (digitToInt c)
apply d (Div c)         = div d (digitToInt c)
apply d (Replace c1 c2) = read $ map (replace c1 c2) $ show d
apply d Oct             = read (toOctStr d) :: Int
apply d Bcksp           | (length s) <= 1 = 0
                        | otherwise = read $ init s
                        where s = show d


replace :: Char -> Char -> Char -> Char
replace from to actual  | from == actual = to
                        | otherwise = actual

toOctStr :: Int -> String
toOctStr n = reverse $ toOctStr' n

toOctStr' :: Int -> String
toOctStr' 0 = "0"
toOctStr' n = (intToDigit m):(toOctStr' d)
            where
                (d, m) = divMod n 8 

parse :: String -> [Operation]
parse [] = []
parse (' ':s) = parse s
parse ('[':c:']':s) = (Append c):(parse s)
parse ('[':'*':c:']':s) = (Mult c):(parse s)
parse ('[':'/':c:']':s) = (Div c):(parse s)
parse ('[':c1:'-':'>':c2:']':s) = (Replace c1 c2):(parse s)
parse s | isPrefixOf "[oct]" s = Oct:(parse (drop (length "[oct]") s))
        | isPrefixOf "[bksp]" s = Bcksp:(parse (drop (length "[bksp]") s))
        | otherwise = error ("Cannot parse string \"" ++ s ++ "\"")

reachableNumbers :: [Operation] -> Int -> S.Set Int -> S.Set Int
reachableNumbers ops 0 s = s
reachableNumbers ops n s = reachableNumbers ops (n-1) $ foldl S.union s $ map (applyToAllAndAdd s) ops

reachableNumbersInf :: [Operation] -> S.Set Int -> S.Set Int
reachableNumbersInf ops s   | (length s) == (length ns) = s
                            | otherwise = reachableNumbersInf ops ns
                            where
                                ns = S.filter ((>) 10000) $ foldl S.union s $ map (applyToAllAndAdd s) ops


applyToAllAndAdd :: S.Set Int -> Operation -> S.Set Int 
applyToAllAndAdd s op = S.union s (S.map (\x -> apply x op) s)

day5q1 :: [Operation] -> Int
day5q1 ops = sum (reachableNumbers ops 3 (S.singleton 0))

day5q2 :: [Operation] -> Int
day5q2 ops = sum (reachableNumbersInf ops (S.singleton 0))

-- ============= Final functions =============
findAnswerDay05q1 :: IO ()
findAnswerDay05q1 = runOnFile day5q1 parse "data/real05.txt"

findAnswerDay05q2 :: IO ()
findAnswerDay05q2 = runOnFile day5q2 parse "data/real05.txt"