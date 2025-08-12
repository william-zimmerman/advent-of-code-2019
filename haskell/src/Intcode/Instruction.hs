{-# LANGUAGE GADTs #-}
{-# LANGUAGE StandaloneDeriving #-}

module Intcode.Instruction (
    Instruction (..),
    InstructionAndSpec,
    instructionTable,
    InstructionSpec,
    parameterCount,
    builder,
    AnyParam (..),
    Param (..),
    Immediate,
    Position,
) where

import qualified Data.Map as M
import Text.Printf (printf)

type ErrorMessage = String

data Immediate
data Position

data Param mode where
    Imm :: Int -> Param Immediate
    Pos :: Int -> Param Position

deriving instance Show (Param mode)

data AnyParam where
    AnyParam :: Param mode -> AnyParam

deriving instance Show AnyParam

data Instruction where
    Add :: AnyParam -> AnyParam -> Param Position -> Instruction
    Multiply :: AnyParam -> AnyParam -> Param Position -> Instruction
    Halt :: Instruction
    Read :: Param Position -> Instruction
    Write :: AnyParam -> Instruction
    JumpIfTrue :: AnyParam -> AnyParam -> Instruction
    JumpIfFalse :: AnyParam -> AnyParam -> Instruction
    LessThan :: AnyParam -> AnyParam -> Param Position -> Instruction
    Equals :: AnyParam -> AnyParam -> Param Position -> Instruction

deriving instance Show Instruction

data InstructionSpec = InstructionSpec
    { instructionName :: String
    , parameterCount :: Int
    , builder :: InstructionSpec -> [AnyParam] -> Either ErrorMessage Instruction
    }

type InstructionAndSpec = (Instruction, InstructionSpec)

instructionTable :: M.Map Int InstructionSpec
instructionTable =
    M.fromList
        [ (1, InstructionSpec "Add" 3 (buildAnyAnyPos Add))
        , (2, InstructionSpec "Multiply" 3 (buildAnyAnyPos Multiply))
        , (3, InstructionSpec "Read" 1 (buildPos Read))
        , (4, InstructionSpec "Write" 1 (buildAny Write))
        , (5, InstructionSpec "Jump-If-True" 2 (buildAnyAny JumpIfTrue))
        , (6, InstructionSpec "Jump-If-False" 2 (buildAnyAny JumpIfFalse))
        , (7, InstructionSpec "LessThan" 3 (buildAnyAnyPos LessThan))
        , (8, InstructionSpec "Equals" 3 (buildAnyAnyPos Equals))
        , (99, InstructionSpec "Halt" 0 (buildEmpty Halt))
        ]

buildEmpty :: Instruction -> InstructionSpec -> [AnyParam] -> Either ErrorMessage Instruction
buildEmpty f _ [] = Right f
buildEmpty _ spec params = Left (buildError spec params)

buildAnyAnyPos :: (AnyParam -> AnyParam -> Param Position -> Instruction) -> InstructionSpec -> [AnyParam] -> Either ErrorMessage Instruction
buildAnyAnyPos f _ [anyParam1, anyParam2, AnyParam position@(Pos _)] = Right (f anyParam1 anyParam2 position)
buildAnyAnyPos _ spec params = Left (buildError spec params)

buildPos :: (Param Position -> Instruction) -> InstructionSpec -> [AnyParam] -> Either ErrorMessage Instruction
buildPos f _ [AnyParam position@(Pos _)] = Right (f position)
buildPos _ spec params = Left (buildError spec params)

buildAny :: (AnyParam -> Instruction) -> InstructionSpec -> [AnyParam] -> Either ErrorMessage Instruction
buildAny f _ [anyParam] = Right (f anyParam)
buildAny _ spec params = Left (buildError spec params)

buildAnyAny :: (AnyParam -> AnyParam -> Instruction) -> InstructionSpec -> [AnyParam] -> Either ErrorMessage Instruction
buildAnyAny f _ [anyParam1, anyParam2] = Right (f anyParam1 anyParam2)
buildAnyAny _ spec params = Left (buildError spec params)

buildError :: InstructionSpec -> [AnyParam] -> String
buildError instructionSpec params = printf "Unable to create %s instruction from parameters %s" (instructionName instructionSpec) (show params)
