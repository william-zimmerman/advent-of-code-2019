{-# LANGUAGE GADTs #-}

module Intcode.Computer (runProgram, AddressableMemory) where

import qualified AddressableList as AL (Address, AddressableList, eitherLookup, replace)
import Control.Monad.Error.Class (liftEither)
import Control.Monad.State (MonadState (get), StateT, put, runStateT)
import Data.List (uncons)
import qualified Data.Map as M
import Debug.Trace
import qualified Intcode.IO as IO
import qualified Intcode.Instruction as I
import qualified Intcode.Opcode as O (
    Opcode,
    ParameterMode (Immediate, Position),
    defaultMode,
    instructionCode,
    orderedParameterModes,
    parseOpcodeValue,
 )
import Text.Printf (printf)

type ErrorMessage = String
type AddressableMemory = AL.AddressableList Int

newtype InstructionPointer = MkInstructionPointer Int deriving (Show)

data ApplicationState = MkState InstructionPointer AddressableMemory IO.StdIn IO.StdOut deriving (Show)

type AppM = StateT ApplicationState (Either ErrorMessage) IO.StdOut

runProgram :: AddressableMemory -> IO.StdIn -> Either String IO.StdOut
runProgram memory stdIn =
    let
        initialState = MkState start memory stdIn IO.empty
        result = runStateT runProgram' initialState
     in
        fmap fst result

runProgram' :: AppM
runProgram' = do
    (MkState instructionPointer memory _ stdOut) <- get
    opcode <- trace (show instructionPointer) liftEither (getOpcode instructionPointer memory)
    instructionAndSpec <- liftEither (getInstructionAndSpec opcode instructionPointer memory)
    case instructionAndSpec of
        (I.Halt, _) -> return stdOut
        actionableInstruction -> applyInstruction actionableInstruction >> runProgram'

start :: InstructionPointer
start = MkInstructionPointer 0

getOpcode :: InstructionPointer -> AddressableMemory -> Either ErrorMessage O.Opcode
getOpcode (MkInstructionPointer address) memory = AL.eitherLookup address memory >>= O.parseOpcodeValue

getInstructionAndSpec :: O.Opcode -> InstructionPointer -> AddressableMemory -> Either ErrorMessage I.InstructionAndSpec
getInstructionAndSpec opcode instructionPointer memory = do
    instructionSpec <-
        maybe
            (Left $ printf "Encountered invalid instruction code %i" (O.instructionCode opcode))
            Right
            (M.lookup (O.instructionCode opcode) I.instructionTable)
    parameters <- getInstructionParams instructionSpec (O.orderedParameterModes opcode) instructionPointer memory
    instruction <- I.builder instructionSpec instructionSpec parameters
    Right (instruction, instructionSpec)

getInstructionParams :: I.InstructionSpec -> [O.ParameterMode] -> InstructionPointer -> AddressableMemory -> Either ErrorMessage [I.AnyParam]
getInstructionParams instructionSpec parameterModes (MkInstructionPointer address) memory =
    let
        translate :: O.ParameterMode -> Int -> I.AnyParam
        translate O.Immediate = I.AnyParam . I.Imm
        translate O.Position = I.AnyParam . I.Pos

        getInstructionParams' :: Int -> [O.ParameterMode] -> AL.Address -> AddressableMemory -> [Either ErrorMessage I.AnyParam]
        getInstructionParams' 0 _ _ _ = []
        getInstructionParams' count modes currentAddress memory' =
            let maybeHeadAndTail = uncons modes
                currentMode = maybe O.defaultMode fst maybeHeadAndTail
                nextModes = maybe [] snd maybeHeadAndTail
             in fmap (translate currentMode) (AL.eitherLookup currentAddress memory') : getInstructionParams' (count - 1) nextModes (currentAddress + 1) memory'
     in
        sequence $ getInstructionParams' (I.parameterCount instructionSpec) parameterModes (address + 1) memory

nextInstructionPointer :: I.InstructionSpec -> InstructionPointer -> InstructionPointer
nextInstructionPointer instructionSpec (MkInstructionPointer address) =
    MkInstructionPointer (address + I.parameterCount instructionSpec + 1)

applyMathInstruction :: I.AnyParam -> I.AnyParam -> I.Param I.Position -> I.InstructionSpec -> (Int -> Int -> Int) -> AppM
applyMathInstruction (I.AnyParam param1) (I.AnyParam param2) (I.Pos outputAddress) instructionSpec f = do
    (MkState instructionPointer memory stdIn stdOut) <- get
    value1 <- liftEither $ resolveParameter memory param1
    value2 <- liftEither $ resolveParameter memory param2
    put (MkState (nextInstructionPointer instructionSpec instructionPointer) (AL.replace outputAddress (f value1 value2) memory) stdIn stdOut)
    return stdOut

applyCheckThenJumpInstruction :: I.AnyParam -> I.AnyParam -> I.InstructionSpec -> (Int -> Bool) -> AppM
applyCheckThenJumpInstruction (I.AnyParam param1) (I.AnyParam param2) instructionSpec p = do
    (MkState instructionPointer memory stdIn stdOut) <- get
    valueToTest <- liftEither (resolveParameter memory param1)
    conditionalNextInstructionPointer <- liftEither (resolveParameter memory param2)
    let nextInstructionPointer' =
            if p valueToTest
                then MkInstructionPointer conditionalNextInstructionPointer
                else nextInstructionPointer instructionSpec instructionPointer
    put (MkState nextInstructionPointer' memory stdIn stdOut)
    return stdOut

applyCompareThenWriteInstruction :: I.AnyParam -> I.AnyParam -> I.Param I.Position -> I.InstructionSpec -> (Int -> Int -> Bool) -> AppM
applyCompareThenWriteInstruction (I.AnyParam param1) (I.AnyParam param2) (I.Pos outputAddress) instructionSpec f = do
    (MkState instructionPointer memory stdIn stdOut) <- get
    value1 <- liftEither (resolveParameter memory param1)
    value2 <- liftEither (resolveParameter memory param2)
    let valueToWrite = if f value1 value2 then 1 :: Int else 0
    put (MkState (nextInstructionPointer instructionSpec instructionPointer) (AL.replace outputAddress valueToWrite memory) stdIn stdOut)
    return stdOut

applyInstruction :: I.InstructionAndSpec -> AppM
applyInstruction (I.Add param1 param2 outputAddress, instructionSpec) = applyMathInstruction param1 param2 outputAddress instructionSpec (+)
applyInstruction (I.Multiply param1 param2 outputAddress, instructionSpec) = applyMathInstruction param1 param2 outputAddress instructionSpec (*)
applyInstruction (I.Halt, _) = do
    liftEither (Left "Attempting to apply Halt instruction")
applyInstruction (I.Read (I.Pos outputAddress), instructionSpec) = do
    (MkState instructionPointer memory stdIn stdOut) <- get
    let (maybeReadValue, resultingStdIn) = IO.read stdIn
    let updatedMemory = maybe memory (\readValue -> AL.replace outputAddress readValue memory) maybeReadValue
    put (MkState (nextInstructionPointer instructionSpec instructionPointer) updatedMemory resultingStdIn stdOut)
    return stdOut
applyInstruction (I.Write (I.AnyParam parameter), instructionSpec) = do
    (MkState instructionPointer memory stdIn stdOut) <- get
    valueToWrite <- liftEither (resolveParameter memory parameter)
    let resultingStdOut = IO.write valueToWrite stdOut
    put (MkState (nextInstructionPointer instructionSpec instructionPointer) memory stdIn resultingStdOut)
    return resultingStdOut
applyInstruction (I.JumpIfTrue param1 param2, instructionSpec) = applyCheckThenJumpInstruction param1 param2 instructionSpec (/= 0)
applyInstruction (I.JumpIfFalse param1 param2, instructionSpec) = applyCheckThenJumpInstruction param1 param2 instructionSpec (== 0)
applyInstruction (I.LessThan param1 param2 outputPosition, instructionSpec) = applyCompareThenWriteInstruction param1 param2 outputPosition instructionSpec (<)
applyInstruction (I.Equals param1 param2 outputPosition, instructionSpec) = applyCompareThenWriteInstruction param1 param2 outputPosition instructionSpec (==)

resolveParameter :: AddressableMemory -> I.Param mode -> Either ErrorMessage Int
resolveParameter _ (I.Imm value) = Right value
resolveParameter memory (I.Pos address) = AL.eitherLookup address memory
