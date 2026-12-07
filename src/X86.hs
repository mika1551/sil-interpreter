module X86 (machineToX86) where

import AST (BinOp (..))
import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import Machine (Instruction (..), Location (..), MachineProgram (..))

data EmitState = EmitState
  { variables :: Map.Map String Int
  , stackDepth :: Int
  , ended :: Bool
  , body :: [String]
  }

machineToX86 :: MachineProgram -> Either String String
machineToX86 (MachineProgram instructions) = do
  state <- foldM emit (EmitState Map.empty 0 False []) instructions
  if stackDepth state /= 0
    then Left "x86-64: the machine stack must be empty at the end of the program"
    else pure (unlines (prologue (Map.size (variables state)) ++ body state ++ epilogue))

prologue :: Int -> [String]
prologue count =
  [ ".text"
  , ".globl _main"
  , ".p2align 4, 0x90"
  , "_main:"
  , "    pushq %rbp"
  , "    movq %rsp, %rbp"
  ] ++ ["    subq $" ++ show frameSize ++ ", %rsp" | frameSize > 0]
  where
    frameSize = ((count * 8 + 15) `div` 16) * 16

epilogue :: [String]
epilogue = ["    xorl %eax, %eax", "    leave", "    ret"]

emit :: EmitState -> Instruction -> Either String EmitState
emit state instruction
  | ended state = Left "x86-64: instructions after END are not supported"
  | otherwise = case instruction of
      PushConst value -> pure (append state
        ["    movabsq $" ++ show value ++ ", %rax", "    pushq %rax"] 1)
      LoadVar (Glob name) -> case Map.lookup name (variables state) of
        Nothing -> Left ("x86-64: variable " ++ show name ++ " is undefined")
        Just slot -> pure (append state
          ["    movq " ++ address slot ++ ", %rax", "    pushq %rax"] 1)
      StoreVar (Glob name) -> do
        requireStack 1 state
        let (slot, names) = case Map.lookup name (variables state) of
              Just existing -> (existing, variables state)
              Nothing -> let next = Map.size (variables state)
                         in (next, Map.insert name next (variables state))
        pure (append (state { variables = names })
          ["    popq %rax", "    movq %rax, " ++ address slot] (-1))
      ApplyBinOp operation -> do
        requireStack 2 state
        operator <- case operation of
          Add -> Right "    addq %rcx, %rax"
          Mul -> Right "    imulq %rcx, %rax"
          _ -> unsupported instruction
        pure (append state
          ["    popq %rcx", "    popq %rax", operator, "    pushq %rax"] (-1))
      End -> pure (state { ended = True })
      _ -> unsupported instruction

append :: EmitState -> [String] -> Int -> EmitState
append state linesToAdd change = state
  { body = body state ++ linesToAdd
  , stackDepth = stackDepth state + change
  }

requireStack :: Int -> EmitState -> Either String ()
requireStack needed state
  | stackDepth state < needed = Left "x86-64: machine stack underflow"
  | otherwise = Right ()

address :: Int -> String
address slot = show (-8 * (slot + 1)) ++ "(%rbp)"

unsupported :: Instruction -> Either String a
unsupported instruction = Left ("x86-64: unsupported machine instruction " ++ show instruction)
