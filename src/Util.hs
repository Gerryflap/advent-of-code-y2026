module Util (
    parseLinesToType,
    parseNumLine,
    runOnFile,
    runOnFileIO
) where
import Data.List.Split

-- Gejat uit 2022

-- Parses lines in the file to the desired type (type may have to be hinted with ::)
parseLinesToType :: Read a => String -> [a]
parseLinesToType text = map read $ lines text

parseNumLine :: String -> [Int]
parseNumLine s = map read $ splitOn "," s

-- Runs the computationFn on an input file and prints the results
-- Arguments:
--  computationFn: gets input type a and returns b
--  parser: Parses the String of the input file to input type a
--  file path
runOnFile :: (Show b) => (a -> b) -> (String -> a) -> String -> IO ()
runOnFile computationFn parser path = do
    contents <- readFile path
    putStrLn $ show $ computationFn $ parser contents

-- Runs the computationFn on an input file and let's the computationFn do the printing
runOnFileIO :: (a -> IO ()) -> (String -> a) -> String -> IO ()
runOnFileIO computationFn parser path = do
    contents <- readFile path
    computationFn $ parser contents