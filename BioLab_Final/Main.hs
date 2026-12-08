module Main where

import Syntax
import Example1
import Example2
import Evaluator

main :: IO ()
main = do
    putStrLn "=== Example 1: BioLab source ==="
    printProgram example1
    runProgram example1
    putStrLn "\n=== Example 2: BioLab source ==="
    printProgram example2
    runProgram example2
