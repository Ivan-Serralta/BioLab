module Example2 where

import Syntax
{-

experiment "Plant growth comparison" {
    create plant as "Plant A";
    create plant as "Plant B";
    set temperature of "Plant A" to 72 F;
    set temperature of "Plant B" to 74 F;
    set humidity of "Plant A" to 50 percent;
    set humidity of "Plant B" to 55 percent;
    repeat 30 times {
        set light of "Plant A" to 8 hours;
        set light of "Plant B" to 7 hours;
        give "Plant A" 50 ml water;
        give "Plant B" 60 ml water;
        wait 1 days;
    }
    measure height of "Plant A" as HeightA;
    measure leaves_grown of "Plant A" as LeavesA;
    record HeightA;
    record LeavesA;
    measure height of "Plant B" as HeightB;
    measure leaves_grown of "Plant B" as LeavesB;
    record HeightB;
    record LeavesB;
    compare HeightA with HeightB;
    compare LeavesA with LeavesB;

    if HeightA > HeightB {
        record "Plant A grew taller";
        } else {
        record "Plant B grew at least as tall";
        }

    if LeavesA > LeavesB {
        record "Plant A grew more leaves";
    } else {
        record "Plant B grew at least as many leaves";
    }
}
-}


example2 :: Program
example2 =
    [
        Experiment "Plant growth comparison"
        [
            Create Plant "Plant A",
            Create Plant "Plant B",

            SetTemperature "Plant A" (Fahrenheit 72),
            SetTemperature "Plant B" (Fahrenheit 74),

            SetHumidity "Plant A" (Percent 50),
            SetHumidity "Plant B" (Percent 55),

            Repeat 30
            [
                SetLight "Plant A" (Hours 8),
                SetLight "Plant B" (Hours 7),

                GiveWater "Plant A" (Milliliters 50),
                GiveWater "Plant B" (Milliliters 60),

                Wait (Days 1)
            ],

            Measure Height "Plant A" "HeightA",
            Measure LeavesGrown "Plant A" "LeavesA",

            Record (RecordVar "HeightA"),
            Record (RecordVar "LeavesA"),

            Measure Height "Plant B" "HeightB",
            Measure LeavesGrown "Plant B" "LeavesB",

            Record (RecordVar "HeightB"),
            Record (RecordVar "LeavesB"),

            Compare "HeightA" "HeightB",
            Compare "LeavesA" "LeavesB",

            If
                (Condition
                    (VarValue "HeightA")
                    Greater
                    (VarValue "HeightB"))
                [
                    Record (RecordText "Plant A grew taller")
                ]
                [
                    Record (RecordText "Plant B grew at least as tall")
                ],

            If
                (Condition
                    (VarValue "LeavesA")
                    Greater
                    (VarValue "LeavesB"))
                [
                    Record (RecordText "Plant A grew more leaves")
                ]
                [
                    Record (RecordText "Plant B grew at least as many leaves")
                ]
        ]
    ]
