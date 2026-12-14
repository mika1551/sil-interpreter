module X86.Value (constant, binary) where

import AST (BinOp(..))
import X86.Instruction

constant :: Int -> [Asm]
constant n
  | n >= minBound `div` 2 && n <= maxBound `div` 2 =
      [Op MovAbsQ [Imm (2*n+1), R RAX]]
  | otherwise = [Op MovAbsQ [Imm n,R RDI], runtime "wide"]

binary :: BinOp -> Operand -> Operand -> [Asm]
binary op a b =
  [mov a ax, mov b cx, Op TestQ [Imm 1,ax], Branch E slow,
   Op TestQ [Imm 1,cx], Branch E slow] ++ fast ++
  [JumpTo "9f", Label "8", mov a (R RSI), mov b dx,
   Op MovL [Imm (opCode op),R EDI], runtime "binop", Label "9"]
  where
    ax = R RAX
    cx = R RCX
    dx = R RDX
    slow = "8f"
    overflow = Branch O slow
    untag = [Op SarQ [Imm 1,ax], Op SarQ [Imm 1,cx]]
    tag = [Op AddQ [ax,ax], overflow, Op IncQ [ax]]
    fast = case op of
      Add -> [Op DecQ [ax], Op AddQ [cx,ax], overflow]
      Sub -> [Op DecQ [cx], Op SubQ [cx,ax], overflow]
      Mul -> untag ++ [Op IMulQ [cx,ax], overflow] ++ tag
      Div -> divide [Op DecQ [ax]] ++ tag
      Mod -> divide [Op AddQ [cx,dx]] ++ [mov dx ax] ++ tag
      Eq -> comparison E
      Neq -> comparison NE
      Lt -> comparison L
      Le -> comparison LE
      Gt -> comparison G
      Ge -> comparison GE
      And -> boolean AndB
      Or -> boolean OrB
    comparison cc = [Op CmpQ [cx,ax], Op (Set cc) [R AL]] ++ truth
    truth = [Op MovZBQ [R AL,ax], Op AddQ [ax,ax], Op IncQ [ax]]
    boolean instr =
      [Op CmpQ [Imm 1,ax], Op (Set NE) [R AL], Op CmpQ [Imm 1,cx],
       Op (Set NE) [R CL], Op instr [R CL,R AL]] ++ truth
    divide adjust = untag ++
      [Op TestQ [cx,cx], Branch E slow, Op CQTO [], Op IDivQ [cx],
       Op TestQ [dx,dx], Branch E "7f", mov dx (R RDI),
       Op XorQ [cx,R RDI], Branch NS "7f"] ++ adjust ++ [Label "7"]

opCode :: BinOp -> Int
opCode op = case op of
  Add -> 0; Sub -> 1; Mul -> 2; Div -> 3; Mod -> 4
  Eq -> 5; Neq -> 6; Lt -> 7; Le -> 8; Gt -> 9; Ge -> 10
  And -> 11; Or -> 12

