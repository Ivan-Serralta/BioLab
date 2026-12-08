module Tests where

import Syntax
import Evaluator
import Example1
import Example2
import System.Exit (exitFailure)

run :: [Stmt] -> Result Environment
run = evalStmts emptyEnvironment

isError :: Result a -> Bool
isError (Left _) = True
isError _ = False

isSuccess :: Result a -> Bool
isSuccess = not . isError

near :: Double -> Double -> Bool
near a b = abs (a - b) < 0.000001

main :: IO ()
main = do
    let plant = Create Plant "A"
        tests =
            [ ("Example 1 evaluates", all (isSuccess . snd) (evalProgram example1))
            , ("Example 2 evaluates", all (isSuccess . snd) (evalProgram example2))
            , ("Duplicate name rejected", isError (run [plant, plant]))
            , ("Negative wait rejected", isError (run [Wait (Days (-1))]))
            , ("Negative light rejected", isError (run [plant, SetLight "A" (Hours (-1))]))
            , ("Negative repeat rejected", isError (run [Repeat (-1) [plant]]))
            , ("Unknown subject rejected", isError (run [Measure Height "missing" "H"]))
            , ("Unknown variable rejected", isError (run [Record (RecordVar "H")]))
            , ("Invalid humidity rejected", isError (run [plant, SetHumidity "A" (Percent 110)]))
            , ("Negative water rejected", isError (run [plant, GiveWater "A" (Liters (-1))]))
            , ("Negative fertilizer rejected", isError (run [plant, GiveFertilizer "A" (Grams (-1))]))
            , ("Unit conversion", durationHours (Minutes 90) == Right 1.5 && volumeML (Liters 1) == Right 1000 && massG (Kilograms 2) == Right 2000)
            , ("Repeat advances time", case run [Repeat 3 [Wait (Days 2)]] of
                    Right env -> near (elapsedDays env) 6
                    Left _ -> False)
            , ("Conditional selects true branch", case run [If (Condition (NumValue 2) Greater (NumValue 1)) [Record (RecordText "yes")] [Record (RecordText "no")]] of
                    Right env -> records env == ["yes"]
                    Left _ -> False)
            , ("Conditional selects false branch", case run [If (Condition (NumValue 1) Greater (NumValue 2)) [Record (RecordText "yes")] [Record (RecordText "no")]] of
                    Right env -> records env == ["no"]
                    Left _ -> False)
            , ("Observe saves a note", case run [plant, Observe "A" "green"] of
                    Right env -> records env == ["Observation of A: green"]
                    Left _ -> False)
            , ("Measurement stores a value", case run [plant, Measure Height "A" "H"] of
                    Right env -> lookup "H" (variables env) == Just 1
                    Left _ -> False)
            , ("Pretty printer", show plant == "create plant as \"A\";")
            ]
    mapM_ (\(name, ok) -> putStrLn ((if ok then "PASS: " else "FAIL: ") ++ name)) tests
    if all snd tests then putStrLn "All tests passed." else exitFailure
