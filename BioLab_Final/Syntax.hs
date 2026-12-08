module Syntax where
    {-
        <program> -> <experiment> <program> | <experiment>
        <experiment> -> experiment <string> { <stmts> }
        <stmts> -> <stmt> <stmts> | <stmt>
        <stmt> -> create <organism> as <subject> ;| 
                set light of <subject> to <lightvalue> ;|
                set temperature of <subject> to <tempvalue> ;|
                set humidity of <subject> to <humvalue> ;|
                give <subject> <volume> water ;|
                give <subject> <mass> fertilizer ;|
                give <subject> <mass> compost ;|
                measure <trait> of <subject> as <var> ;|
                observe <subject> as <string> ;|
                wait <duration> ;|
                record <data> ;|
                compare <var> with <var> ;| 
                repeat <int> times { <stmts> } |
                if <condition> { <stmts> } else { <stmts> }   
        <data> -> <var> | <string>
        <subject> -> <string>
        <organism> -> plant | seed | fungus | bacteria
        <trait> ->  height |
                    growth |
                    germination |
                    population |
                    leaves_grown |
                    weight
        <lightvalue> -> <duration>
        <tempvalue> -> <number> F
        <humvalue> -> <number> percent
        <volume> -> <number> ml | <number> L
        <mass> -> <number> g | <number> kg
        <duration> -> <int> days | <int> hours |
                      <int> minutes | <int> seconds
        <condition> -> <value> <operator> <value>
        <value> -> <var> | <number>
        <operator> -> > | < | == | != | >= | <=
        <var> -> <identifier>
        
        

        Lexical conventions: strings are quoted, identifiers are unquoted,
        int is a whole number, and number is a numeric literal.
        Semantic rules: subject names must be unique within an experiment;
        duration, repeat count, water and mass cannot be negative.
        Humidity must be between 0 and 100 percent.
    -}


type Program = [Experiment]

data Experiment = Experiment String [Stmt]
    deriving (Eq)

data Stmt = Create Organism Subject
          | SetLight Subject Duration
          | SetTemperature Subject TempValue
          | SetHumidity Subject HumValue
          | GiveWater Subject Volume
          | GiveFertilizer Subject Mass
          | GiveCompost Subject Mass
          | Measure Trait Subject Var
          | Observe Subject String
          | Wait Duration
          | Record RecordData
          | Compare Var Var
          | Repeat Int [Stmt]
          | If Condition [Stmt] [Stmt]
          deriving (Eq)

data Organism = Plant | Seed | Fungus | Bacteria
    deriving (Eq)

data Trait = Height | Growth | Germination
           | Population | LeavesGrown | Weight
           deriving (Eq)

data Duration = Days Int | Hours Int
              | Minutes Int | Seconds Int
              deriving (Eq)

data TempValue = Fahrenheit Double
    deriving (Eq)

data HumValue = Percent Double
    deriving (Eq)

data Volume = Milliliters Double | Liters Double
    deriving (Eq)

data Mass = Grams Double | Kilograms Double
    deriving (Eq)

data RecordData = RecordVar Var | RecordText String
    deriving (Eq)

data Condition = Condition Value Operator Value
    deriving (Eq)

data Value = VarValue Var | NumValue Double
    deriving (Eq)

data Operator = Greater | Less | Equal | NotEqual
              | GreaterEqual | LessEqual
              deriving (Eq)

type Subject = String
type Var = String
  


-- Custom Show instances translate AST constructors into BioLab syntax.
instance Show Experiment where
    show (Experiment name stmts) =
        "experiment " ++ show name ++ " {\n" ++ printBlock 1 stmts ++ "}"

instance Show Stmt where
    show = printStmt 0

instance Show Organism where
    show Plant = "plant"
    show Seed = "seed"
    show Fungus = "fungus"
    show Bacteria = "bacteria"

instance Show Trait where
    show Height = "height"
    show Growth = "growth"
    show Germination = "germination"
    show Population = "population"
    show LeavesGrown = "leaves_grown"
    show Weight = "weight"

instance Show Duration where
    show (Days n) = show n ++ " days"
    show (Hours n) = show n ++ " hours"
    show (Minutes n) = show n ++ " minutes"
    show (Seconds n) = show n ++ " seconds"

instance Show TempValue where
    show (Fahrenheit n) = show n ++ " F"

instance Show HumValue where
    show (Percent n) = show n ++ " percent"

instance Show Volume where
    show (Milliliters n) = show n ++ " ml"
    show (Liters n) = show n ++ " L"

instance Show Mass where
    show (Grams n) = show n ++ " g"
    show (Kilograms n) = show n ++ " kg"

instance Show RecordData where
    show (RecordVar v) = v
    show (RecordText t) = show t

instance Show Condition where
    show (Condition a op b) = show a ++ " " ++ show op ++ " " ++ show b

instance Show Value where
    show (VarValue v) = v
    show (NumValue n) = show n

instance Show Operator where
    show Greater = ">"
    show Less = "<"
    show Equal = "=="
    show NotEqual = "!="
    show GreaterEqual = ">="
    show LessEqual = "<="

indent :: Int -> String
indent n = replicate (4 * n) ' '

printBlock :: Int -> [Stmt] -> String
printBlock n stmts = unlines (map (printStmt n) stmts)

printStmt :: Int -> Stmt -> String
printStmt n stmt = indent n ++ case stmt of
    Create o s -> "create " ++ show o ++ " as " ++ show s ++ ";"
    SetLight s v -> "set light of " ++ show s ++ " to " ++ show v ++ ";"
    SetTemperature s v -> "set temperature of " ++ show s ++ " to " ++ show v ++ ";"
    SetHumidity s v -> "set humidity of " ++ show s ++ " to " ++ show v ++ ";"
    GiveWater s v -> "give " ++ show s ++ " " ++ show v ++ " water;"
    GiveFertilizer s v -> "give " ++ show s ++ " " ++ show v ++ " fertilizer;"
    GiveCompost s v -> "give " ++ show s ++ " " ++ show v ++ " compost;"
    Measure t s v -> "measure " ++ show t ++ " of " ++ show s ++ " as " ++ v ++ ";"
    Observe s t -> "observe " ++ show s ++ " as " ++ show t ++ ";"
    Wait d -> "wait " ++ show d ++ ";"
    Record d -> "record " ++ show d ++ ";"
    Compare a b -> "compare " ++ a ++ " with " ++ b ++ ";"
    Repeat k body -> "repeat " ++ show k ++ " times {\n" ++
        printBlock (n + 1) body ++ indent n ++ "}"
    If c yes no -> "if " ++ show c ++ " {\n" ++
        printBlock (n + 1) yes ++ indent n ++ "} else {\n" ++
        printBlock (n + 1) no ++ indent n ++ "}"

printProgram :: Program -> IO ()
printProgram program = mapM_ (\e -> putStrLn (show e ++ "\n")) program
