module Evaluator where

import Syntax
import Data.List (dropWhileEnd)
import Text.Printf (printf)


--CHecking/ defining each organism as its own individual properties
data SubjectState = SubjectState
    { organism :: Organism
    , lightHours :: Double
    , temperature :: Double
    , humidity :: Double
    , water :: Double
    , fertilizer :: Double
    , compost :: Double
    , growth :: Double
    } deriving (Eq, Show)

--Outline of each Environment (contains subject, variables, time, and recording)
data Environment = Environment
    { subjects :: [(Subject, SubjectState)]
    , variables :: [(Var, Double)]
    , elapsedDays :: Double
    , records :: [String]
    } deriving (Eq, Show)

-- initialize experiment
emptyEnvironment :: Environment
emptyEnvironment = Environment [] [] 0 []

newSubject :: Organism -> SubjectState
newSubject o = SubjectState o 0 70 50 0 0 0 0

-- error handling left and right 
type Result a = Either String a

-- subject finder
findSubject :: Subject -> Environment -> Result SubjectState
findSubject s env = case lookup s (subjects env) of
    Nothing -> Left ("Unknown subject: " ++ s)
    Just value -> Right value

-- variable finder
findVar :: Var -> Environment -> Result Double
findVar v env = case lookup v (variables env) of
    Nothing -> Left ("Unknown variable: " ++ v)
    Just value -> Right value

-- key updater
store :: Eq k => k -> v -> [(k, v)] -> [(k, v)]
store key value pairs = (key, value) : filter (\(k, _) -> k /= key) pairs

--update a subject with new properties and updates Environment
changeSubject :: Subject -> (SubjectState -> SubjectState) -> Environment -> Result Environment
changeSubject s change env = do
    old <- findSubject s env
    return (env {subjects = store s (change old) (subjects env)})

--checks to see if numerical values are valid (positive)
nonnegative :: String -> Double -> Result Double
nonnegative label n
    | isNaN n || isInfinite n || n < 0 = Left (label ++ " must be finite and nonnegative")
    | otherwise = Right n

-- time handling
durationHours :: Duration -> Result Double
durationHours d = nonnegative "Duration" (case d of
    Days n -> fromIntegral n * 24
    Hours n -> fromIntegral n
    Minutes n -> fromIntegral n / 60
    Seconds n -> fromIntegral n / 3600)

-- ml to Milliliters
volumeML :: Volume -> Result Double
volumeML (Milliliters n) = nonnegative "Water" n
volumeML (Liters n) = nonnegative "Water" (n * 1000)

-- G to Grams
massG :: Mass -> Result Double
massG (Grams n) = nonnegative "Mass" n
massG (Kilograms n) = nonnegative "Mass" (n * 1000)

-- growth simluation function
-- based on time and Environmental conditions
advance :: Double -> SubjectState -> SubjectState
advance days s =
    -- limmited water consumption
    let used = min (water s) (100 * days)
    -- max light exposure benifit
        lightFactor = min 1 (lightHours s / 12)
    -- water requirement
        waterFactor = if days == 0 then 0 else used / (100 * days)
        -- calculates how close the temp was to ideal 72 F
        tempFactor = max 0 (1 - abs (temperature s - 72) / 40)
        -- humidity becomes a multiplier
        humidityFactor = humidity s / 100
        --nutrient bonus multiplier
        nutrientBonus = 1 + min 1 ((fertilizer s + compost s) / 1000)
        --growth rates
        organismFactor = case organism s of
            Plant -> 1
            Seed -> 0.8
            Fungus -> 0.6
            Bacteria -> 2
            --actual calculation
        gained = days * organismFactor * lightFactor * waterFactor *
                 tempFactor * humidityFactor * nutrientBonus
            -- updates
    in s {growth = growth s + gained, water = water s - used}

-- measures accumulated growth
measureTrait :: Trait -> SubjectState -> Double
measureTrait trait s = case trait of
    Height -> 1 + growth s
    Growth -> growth s
    Germination -> min 100 (growth s * 10)
    Population -> fromIntegral (floor (1 + growth s * 100) :: Integer)
    LeavesGrown -> fromIntegral (floor (growth s * 2) :: Integer)
    Weight -> 1 + growth s * 3

--drops extranious 0's for pretty printer
formatNumber :: Double -> String
formatNumber n =
    dropWhileEnd (== '.') (dropWhileEnd (== '0') (printf "%.4f" n))

--appends
addRecord :: String -> Environment -> Environment
addRecord msg env = env {records = records env ++ [msg]}

--numerical literal
valueOf :: Value -> Environment -> Result Double
valueOf (NumValue n) _ = Right n
valueOf (VarValue v) env = findVar v env

--evaluates operands and applies associated operator
checkCondition :: Condition -> Environment -> Result Bool
checkCondition (Condition a op b) env = do
    x <- valueOf a env
    y <- valueOf b env
    return (case op of
        Greater -> x > y
        Less -> x < y
        Equal -> x == y
        NotEqual -> x /= y
        GreaterEqual -> x >= y
        LessEqual -> x <= y)

--Recieves an existing or default Environment and then updates it.
evalStmt :: Environment -> Stmt -> Result Environment
evalStmt env stmt = case stmt of
-- Checking for duplicate names
    Create o s -> case lookup s (subjects env) of
        Just _ -> Left ("Duplicate subject: " ++ s)
        Nothing -> Right (env {subjects = store s (newSubject o) (subjects env)})
    SetLight s d -> do
        h <- durationHours d
        changeSubject s (\old -> old {lightHours = h}) env
    SetTemperature s (Fahrenheit t)
        | isNaN t || isInfinite t -> Left "Temperature must be finite"
        | otherwise -> changeSubject s (\old -> old {temperature = t}) env
    SetHumidity s (Percent h)
        | isNaN h || h < 0 || h > 100 -> Left "Humidity must be between 0 and 100"
        | otherwise -> changeSubject s (\old -> old {humidity = h}) env
    GiveWater s v -> do
        ml <- volumeML v
        changeSubject s (\old -> old {water = water old + ml}) env
    GiveFertilizer s m -> do
        g <- massG m
        changeSubject s (\old -> old {fertilizer = fertilizer old + g}) env
    GiveCompost s m -> do
        g <- massG m
        changeSubject s (\old -> old {compost = compost old + g}) env
    Measure t s v -> do
        old <- findSubject s env
        return (env {variables = store v (measureTrait t old) (variables env)})
    Observe s msg -> do
        _ <- findSubject s env
        return (addRecord ("Observation of " ++ s ++ ": " ++ msg) env)
    -- using map, simulates time and updates organisms
    Wait d -> do
        h <- durationHours d
        let days = h / 24
        return (env {elapsedDays = elapsedDays env + days,
            subjects = map (\(s, old) -> (s, advance days old)) (subjects env)})
    Record (RecordText msg) -> Right (addRecord msg env)
    Record (RecordVar v) -> do
        n <- findVar v env
        return (addRecord (v ++ " = " ++ formatNumber n) env)
    Compare a b -> do
        x <- findVar a env
        y <- findVar b env
        let symbol = if x > y then " > " else if x < y then " < " else " = "
        return (addRecord (a ++ symbol ++ b ++ " (" ++ formatNumber x ++ ", " ++ formatNumber y ++ ")") env)
    --addresses negative loops
    Repeat n body
        | n < 0 -> Left "Repeat count cannot be negative"
        | otherwise -> evalRepeat n body env
    -- if statement impplementation
    If c yes no -> do
        result <- checkCondition c env
        evalStmts env (if result then yes else no)

--recursively executes statements
evalStmts :: Environment -> [Stmt] -> Result Environment
evalStmts env [] = Right env
evalStmts env (s:ss) = do
    next <- evalStmt env s
    evalStmts next ss

--Loop impplementation
evalRepeat :: Int -> [Stmt] -> Environment -> Result Environment
evalRepeat 0 _ env = Right env
evalRepeat n body env = do
    next <- evalStmts env body
    evalRepeat (n - 1) body next

-- individual experiment Evaluator
evalExperiment :: Experiment -> Result Environment
evalExperiment (Experiment _ stmts) = evalStmts emptyEnvironment stmts
evalProgram :: Program -> [(String, Result Environment)]
evalProgram program = [(name, evalExperiment e) | e@(Experiment name _) <- program]


-- pretty printer
--prints experiment, time, records, and final results
printEnvironment :: Environment -> IO ()
printEnvironment env = do
    putStrLn ("Elapsed time: " ++ formatNumber (elapsedDays env) ++ " days")
    putStrLn "\nRecords:"
    mapM_ putStrLn (records env)
    putStrLn "\nFinal subjects:"
    mapM_ printSubject (reverse (subjects env))
    putStrLn "\nFinal measurement variables:"
    mapM_ (\(v, n) -> putStrLn ("  " ++ v ++ " = " ++ formatNumber n)) (reverse (variables env))
  where
        printSubject (name, s) = do
            putStrLn ("  Subject: " ++ name)
            putStrLn ("    Organism: " ++ show (organism s))
            putStrLn ("    Growth: " ++ formatNumber (growth s))
            putStrLn ("    Light: " ++ formatNumber (lightHours s) ++ " hours")
            putStrLn ("    Temperature: " ++ formatNumber (temperature s) ++ " F")
            putStrLn ("    Humidity: " ++ formatNumber (humidity s) ++ "%")
            putStrLn ("    Remaining water: " ++ formatNumber (water s) ++ " ml")
            putStrLn ("    Fertilizer: " ++ formatNumber (fertilizer s) ++ " g")
            putStrLn ("    Compost: " ++ formatNumber (compost s) ++ " g")
            putStrLn ""

--evaulates the entire program and throws errors if found any
runProgram :: Program -> IO ()
runProgram program = mapM_ report (evalProgram program)
  where
        report (name, result) = do
            putStrLn ("--- Evaluation: " ++ name ++ " ---")
            case result of
                Left message -> putStrLn ("ERROR: " ++ message)
                Right env -> printEnvironment env
