module X86.Instruction where

import Data.Char (toLower)
import Data.List (intercalate)

data Reg = RAX | RCX | RDX | RSI | RDI | R8 | R9 | RBP | RSP | RBX | R12 | R13 | R14 | R15
         | EAX | EDI | ESI | AL | CL
  deriving (Eq, Show)

data Operand = R Reg | Imm Int | Mem Int Reg | Relative String
  deriving (Eq, Show)

data Condition = E | NE | L | LE | G | GE | O | NS
  deriving Show

data Opcode = MovQ | MovAbsQ | MovL | MovZBQ | LeaQ | PushQ
            | XorL | XorQ | AddQ | SubQ | IMulQ | IDivQ | CQTO
            | IncQ | DecQ | SarQ | CmpQ | TestQ | TestL | AndB | OrB
            | Set Condition | Leave | Ret | UD2
  deriving Show

data Asm = Label String | Op Opcode [Operand] | CallTo String
         | JumpTo String | Branch Condition String

render :: Asm -> String
render (Label name) = name ++ ":"
render instruction = "    " ++ case instruction of
  CallTo name -> "call " ++ name
  JumpTo name -> "jmp " ++ name
  Branch cc name -> "j" ++ lower cc ++ " " ++ name
  Op opcode args -> mnemonic opcode ++ concat [" " ++ intercalate ", " (map operand args) | not (null args)]
  where
    lower :: Show a => a -> String
    lower = map toLower . show
    mnemonic (Set cc) = "set" ++ lower cc
    mnemonic op = lower op
    operand (R r) = "%" ++ lower r
    operand (Imm i) = "$" ++ show i
    operand (Mem offset base) = show offset ++ "(%" ++ lower base ++ ")"
    operand (Relative symbol) = symbol ++ "(%rip)"

mov :: Operand -> Operand -> Asm
mov a b = Op MovQ [a,b]

runtime :: String -> Asm
runtime name = CallTo ("sil_" ++ name)
