module X86.Frame (Frame, layout, restore, prologue, assignHomes, home, variable, argumentRegs, Home(..)) where

import qualified Chaitin
import qualified Data.Map.Strict as Map
import Interference (Analysis)
import Machine
import RegisterIR
import X86.Instruction

data Home = Physical Reg | StackSlot Int

palette :: [Reg]
palette = [RBX,R12,R13,R14,R15]

assignHomes :: Analysis -> Map.Map Register Home
assignHomes = Map.map resolve . Chaitin.allocate (length palette)
  where
    resolve (Chaitin.Color i) = Physical (palette !! i)
    resolve (Chaitin.Spill i) = StackSlot i

data Frame = Frame
  { arity :: Int
  , locals :: Int
  , frameBytes :: Int
  , saved :: [(Reg,Operand)]
  , allocation :: Map.Map Register Home
  }

argumentRegs :: [Reg]
argumentRegs = [RDI, RSI, RDX, RCX, R8, R9]

layout :: Analysis -> [IR] -> Either String Frame
layout analysis body
  | bytes > 2147483647 = Left "x86-64: frame too large"
  | otherwise = Right (Frame argc count (fromInteger bytes) saves homes)
  where
    homes = assignHomes analysis
    used = [r | Physical r <- Map.elems homes]
    saves = zip (filter (`elem` used) palette) (map slot [argc+count+slots..])
    (argc,count) = case body of
      Effect (Begin a n) _ : _ -> (a,n)
      _ -> (0,0)
    slots = length [() | StackSlot _ <- Map.elems homes]
    outgoing = maximum (0 : map space body)
    space (Compute _ (Call _) args) = length args - length argumentRegs
    space (Compute _ (MakeArray n) _) = n
    space (Compute _ (MakeSExpression _ n) _) = n
    space _ = 0
    bytes = 16 * ((sum (map toInteger [argc,count,slots,length saves,outgoing]) + 1) `div` 2)

slot :: Int -> Operand
slot i = Mem (-8 * (i+1)) RBP

home :: Frame -> Register -> Operand
home frame reg = case allocation frame Map.! reg of
  Physical r -> R r
  StackSlot i -> slot (arity frame + locals frame + i)

variable :: Frame -> (String -> String) -> Location -> Either String Operand
variable frame symbol loc = case loc of
  Glob name -> Right (Relative (symbol name))
  Arg i | i >= 0 && i < arity frame -> Right (slot i)
  Loc i | i >= 0 && i < locals frame -> Right (slot (arity frame + i))
  _ -> Left ("x86-64: variable outside frame " ++ show loc)

prologue :: Frame -> [Asm]
prologue frame =
  [Op PushQ [R RBP], mov (R RSP) (R RBP)] ++
  [Op SubQ [Imm bytes,R RSP] | bytes /= 0] ++
  [mov (R r) dst | (r,dst) <- saved frame] ++
  concatMap copy [0..arity frame-1] ++
  [mov (Imm 0) (slot (arity frame+i)) | i <- [0..locals frame-1]]
  where
    bytes = frameBytes frame
    copy i = case drop i argumentRegs of
      r:_ -> [mov (R r) (slot i)]
      [] -> [mov (Mem (16+8*(i-length argumentRegs)) RBP) (R RAX), mov (R RAX) (slot i)]


restore :: Frame -> [Asm]
restore frame = [mov src (R r) | (r,src) <- saved frame] ++ [Op Leave [], Op Ret []]
