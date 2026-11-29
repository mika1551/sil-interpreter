module Machine
  ( MachineProgram (..)
  , Instruction (..)
  , Location (..)
  , PatternTest (..)
  ) where

import AST (BinOp, PatternType)

newtype MachineProgram = MachineProgram [Instruction]
  deriving (Eq, Show)

data Location = Loc Int | Arg Int | Glob String
  deriving (Eq, Show)

data Instruction
  = ReadInput
  | WriteOutput
  | LoadVar Location
  | StoreVar Location
  | Call String
  | Begin Int Int
  | End
  | PrepareScope
  | EnterScope
  | LeaveScope
  | PushConst Int
  | PushString String
  | MakeArray Int
  | MakeSExpression String Int
  | LoadIndex
  | StoreIndex
  | MatchPattern PatternTest
  | DupTop
  | DropTop
  | MatchFail
  | ObjectLength
  | ApplyBinOp BinOp
  | DefineLabel String
  | Jump String
  | JumpIfZero String
  | JumpIfNonZero String
  deriving (Eq, Show)

data PatternTest
  = TypeTest PatternType
  | TagTest String Int
  deriving (Eq, Show)
