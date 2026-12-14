module RegisterIR (Register(..), IR(..), machineToIR, renderIR) where

import AST (BinOp(..))
import Data.List (intercalate)
import Machine
import StackDepth (analyzeStackDepth, instructionDepths, renderInstruction)

newtype Register = V Int deriving (Eq, Show)

-- Sources are read before writing the destination. Registers are frame-local.
data IR = Compute Register Instruction [Register]
        | Effect Instruction [Register]
        | Move Register Register
        deriving (Eq, Show)

-- Pending trees have no side effects. Keep the pressure and possible failure
-- cached so building a skewed tree takes linear time.
data Tree = Tree { pressure :: Int, mayFail :: Bool, generate :: Int -> [IR] -> [IR] }

leaf :: Instruction -> Tree
leaf op = Tree 1 (case op of LoadVar _ -> True; _ -> False)
  (\base -> (Compute (V base) op [] :))

binary :: BinOp -> Tree -> Tree -> Tree
binary op left right = Tree needed unsafe generateBinary
  where
    swapOrder = pressure right > pressure left && not (mayFail left && mayFail right)
    (first, second) = if swapOrder then (right, left) else (left, right)
    needed = max (pressure first) (1 + pressure second)
    unsafe = mayFail left || mayFail right || op `elem` [Div, Mod]
    generateBinary base rest =
      let a = V base
          b = V (base + 1)
          args = if swapOrder then [b,a] else [a,b]
      in generate first base (generate second (base + 1)
           (Compute a (ApplyBinOp op) args : rest))

machineToIR :: MachineProgram -> Either String [IR]
machineToIR program@(MachineProgram ops) = do
  info <- either (Left . show) Right (analyzeStackDepth program)
  pure (lower 0 [] (zip ops (instructionDepths info)))
  where
    -- The bottom portion of the symbolic stack already lives in v0..v(base-1).
    -- Flush pending expressions at barriers, including both sides of a label.
    flush base trees rest = foldr (uncurry (flip generate)) rest
      (zip [base..] (reverse trees))
    lower base trees [] = flush base trees []
    lower base trees ((op, depth):rest) = case depth of
      Nothing -> lower base trees rest
      Just after -> case op of
        DefineLabel _ -> flush base trees (Effect op [] : lower after [] rest)
        PushConst _ -> push
        LoadVar _ -> push
        ApplyBinOp bin | right:left:others <- trees ->
          lower base (binary bin left right : others) rest
        _ -> flush base trees (emit op (base + length trees) after (lower after [] rest))
      where
        push = lower base (leaf op : trees) rest

-- The verified depth change determines the arity, including for calls and END.
emit :: Instruction -> Int -> Int -> [IR] -> [IR]
emit op before after rest = case op of
  DupTop -> Move (V before) (V (before - 1)) : rest
  DropTop -> rest
  ReadInput -> result
  PushString _ -> result
  MakeArray _ -> result
  MakeSExpression _ _ -> result
  LoadIndex -> result
  ObjectLength -> result
  MatchPattern _ -> result
  ApplyBinOp _ -> result
  Call _ -> Compute dest op (reverse args) : rest -- Arg 0 is on top
  _ -> Effect op (sources after) : rest
  where
    sources start = map V [start .. before - 1]
    dest = V (after - 1)
    args = sources (after - 1)
    result = Compute dest op args : rest

renderIR :: [IR] -> String
renderIR = unlines . map render
  where
    reg (V n) = "v" ++ show n
    operands [] = ""
    operands args = " " ++ intercalate ", " (map reg args)
    assign dst = "    " ++ reg dst ++ " = "
    render instruction = case instruction of
      Compute dst op args -> assign dst ++ renderInstruction op ++ operands args
      Move dst src -> assign dst ++ "MOV " ++ reg src
      Effect op@(DefineLabel _) _ -> renderInstruction op
      Effect op args -> "    " ++ renderInstruction op ++ operands args
