{-# LANGUAGE ScopedTypeVariables #-}

module Day7 (runDay7) where

import Data.List.Split (splitOn)

runDay7 :: IO ()
runDay7 = do
    strings <- concatMap (splitOn ",") . lines <$> readFile "resources/day7.txt"
    let ints :: [Int] = map Prelude.read strings
    print ints
    return ()
