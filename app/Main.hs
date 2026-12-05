module Main (main) where

import Util
import Day01 (findAnswerDay01q1, findAnswerDay01q2)
import Day02 (findAnswerDay02q1, findAnswerDay02q2)
import Day03 (findAnswerDay03q1, findAnswerDay03q2)
import Day04 (findAnswerDay04q1, findAnswerDay04q2)

main :: IO ()
main = do 
    putStrLn "\nDay One:"
    findAnswerDay01q1
    findAnswerDay01q2

    putStrLn "\nDay Two:"
    findAnswerDay02q1
    findAnswerDay02q2

    putStrLn "\nDay Three:"
    findAnswerDay03q1
    findAnswerDay03q2

    putStrLn "\nDay Four:"
    findAnswerDay04q1
    findAnswerDay04q2
    
