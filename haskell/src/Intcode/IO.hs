module Intcode.IO (StdIn, StdOut, read, write, empty, init) where

import Prelude hiding (init, read)

newtype StdIn = MkStdIn [Int] deriving (Show)
newtype StdOut = MkStdOut [Int] deriving (Show)

empty :: StdOut
empty = MkStdOut []

init :: [Int] -> StdIn
init = MkStdIn

read :: StdIn -> (Maybe Int, StdIn)
read (MkStdIn []) = (Nothing, MkStdIn [])
read (MkStdIn (x : xs)) = (Just x, MkStdIn xs)

write :: Int -> StdOut -> StdOut
write x (MkStdOut xs) = MkStdOut (xs <> [x])
