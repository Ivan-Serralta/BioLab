module Example1 where

import Syntax
{-

experiment "Measuring Plant Growth" {
    create plant as "My first child";
    give "My first child" 5 kg fertilizer;
    give "My first child" 2 kg compost;
    repeat 7 times {
     give "My first child" 100 ml water;
     set light of "My first child" to 10 hours;
     set temperature of "My first child" to 70 F;
     set humidity of "My first child" to 5 percent;
     wait 1 days;
     measure height of "My first child" as Height1;
     record Height1;
    }

}
experiment "The middle child" {
    create plant as "Whatever";
    give "Whatever" 1 kg fertilizer;
    set light of "Whatever" to 30 minutes;
    wait 30 days;
    measure height of "Whatever" as Height2;
    record Height2;
}


-}

example1 :: Program
example1 =
    [
        Experiment "Measuring Plant Growth"
        [
            Create Plant "My first child",

            GiveFertilizer "My first child" (Kilograms 5),

            GiveCompost "My first child" (Kilograms 2),

            Repeat 7
            [
                GiveWater "My first child" (Milliliters 100),

                SetLight "My first child" (Hours 10),

                SetTemperature "My first child" (Fahrenheit 70),

                SetHumidity "My first child" (Percent 5),

                Wait (Days 1),

                Measure Height "My first child" "Height1",

                Record (RecordVar "Height1")
            ]
        ],

        Experiment "The middle child"
        [
            Create Plant "Whatever",

            GiveFertilizer "Whatever" (Kilograms 1),

            SetLight "Whatever" (Minutes 30),

            Wait (Days 30),

            Measure Height "Whatever" "Height2",

            Record (RecordVar "Height2")
        ]
    ]
