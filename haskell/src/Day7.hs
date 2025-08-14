{-# LANGUAGE ScopedTypeVariables #-}

module Day7 (runDay7) where

import AddressableList (create)
import Data.List.Split (splitOn)
import Intcode.Computer (AddressableMemory, runProgram)
import Intcode.IO (init, unwrap)

fun :: AddressableMemory -> [Int] -> Int -> Either String Int
fun _ [] inputSignal = Right inputSignal
fun memory (phaseSetting : xs) inputSignal = do
    let stdIn = Intcode.IO.init [phaseSetting, inputSignal]
    outputSignal <- head . unwrap <$> runProgram memory stdIn
    fun memory xs outputSignal

runDay7 :: IO ()
runDay7 = do
    strings <- concatMap (splitOn ",") . lines <$> readFile "resources/day7.txt"
    let ints :: [Int] = map Prelude.read strings
    let memory = create ints
    let possiblePhaseSettings =
            [ [a, b, c, d, e] | a <- [0 :: Int .. 4], b <- [0 .. 4], b /= a, c <- [0 .. 4], c /= b, c /= a, d <- [0 .. 4], d /= c, d /= b, d /= a, e <- [0 .. 4], e /= d, e /= c, e /= b, e /= a
            ]
    let answer = fmap maximum (mapM (\phaseSettings -> fun memory phaseSettings 0) possiblePhaseSettings)
    print answer
    return ()
