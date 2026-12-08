module Main (main) where

import Day01 (findAnswerDay01q1, findAnswerDay01q2)
import Day02 (findAnswerDay02q1, findAnswerDay02q2)
import Day03 (findAnswerDay03q1, findAnswerDay03q2)
import Day04 (findAnswerDay04q1, findAnswerDay04q2)
import Day05 (findAnswerDay05q1, findAnswerDay05q2)
import Day06 (findAnswerDay06q1)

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

    putStrLn "\nDay Five:"
    findAnswerDay05q1
    findAnswerDay05q2

    putStrLn "\nDay Six:"
    findAnswerDay06q1
    
