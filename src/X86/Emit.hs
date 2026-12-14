module X86.Emit (function) where

import AST (PatternType(..))
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Interference (Analysis(..))
import Machine
import RegisterIR
import X86.Frame
import X86.Instruction
import X86.Value

type Symbol = String -> String

function :: Symbol -> Symbol -> Symbol -> Analysis -> Either String [String]
function global label literal analysis = do
  let name = functionName analysis
      body = map fst (listing analysis)
  let (entry,code) = case name of
        Nothing -> ("main",body)
        Just f -> (label f,drop 1 body)
      check = [runtime "check_scope" | Effect PrepareScope [] `elem` code]
  frame <- layout analysis code
  let finish = case reverse code of
        Effect End _ : _ -> []
        _ | name == Nothing -> check ++ mainReturn frame
          | otherwise -> [Op UD2 []]
  instructions <- concat <$> traverse (emit frame global label literal check) code
  pure (".p2align 4, 0x90" : map render (Label entry : prologue frame ++ instructions ++ finish))

mainReturn :: Frame -> [Asm]
mainReturn frame = Op XorL [R EAX,R EAX] : restore frame

emit :: Frame -> Symbol -> Symbol -> Symbol -> [Asm] -> IR -> Either String [Asm]
emit frame global label literal check ir = case ir of
  Move dst src -> pure [load src RAX, save dst]
  Compute dst op args -> (++ [save dst]) <$> compute op args
  Effect op args -> effect op args
  where
    place = home frame
    load r dest = mov (place r) (R dest)
    save dst = mov (R RAX) (place dst)
    location = variable frame global
    string s = Op LeaQ [Relative (literal s),R RDI]
    second n = Op MovL [Imm n,R ESI]
    stackArgs args = concat
      [[load r RAX,mov (R RAX) (Mem offset RSP)] | (r,offset) <- zip args [0,8..]]
    items tag args = stackArgs args ++
      [tag,second (length args),mov (R RSP) (R RDX),runtime "items"]
    invalid = Left ("x86-64: malformed IR " ++ show ir)
    compute op args = case (op,args) of
      (ReadInput,[]) -> pure [runtime "read"]
      (LoadVar loc,[]) -> do
        src <- location loc
        pure [mov src (R RAX), Op TestQ [R RAX,R RAX], Branch NE "1f",
              runtime "undefined", Label "1"]
      (PushConst n,[]) -> pure (constant n)
      (PushString s,[]) -> pure [string s,second (Bytes.length (Encoding.encodeUtf8 (Text.pack s))),runtime "string"]
      (MakeArray _,_) -> pure (items (Op MovL [Imm 0,R EDI]) args)
      (MakeSExpression tag _,_) -> pure (items (string tag) args)
      (LoadIndex,[obj,index]) -> pure [load obj RDI,load index RSI,runtime "elem"]
      (ObjectLength,[obj]) -> pure [load obj RDI,runtime "length"]
      (ApplyBinOp bin,[a,b]) -> pure (binary bin (place a) (place b))
      (MatchPattern (TypeTest kind),[r]) -> pure
        [Op MovL [Imm (typeCode kind),R EDI],load r RSI,runtime "match_type"]
      (MatchPattern (TagTest tag n),[r]) -> pure
        [string tag,second n,load r RDX,runtime "match_tag"]
      (Call f,_) -> pure (check ++ stackArgs (drop (length argumentRegs) args)
        ++ zipWith load args argumentRegs ++ [CallTo (label f)])
      _ -> invalid
    branch cc target r =
      [load r RDI, Op TestQ [Imm 1,R RDI], Branch E "2f",
       Op CmpQ [Imm 1,R RDI], JumpTo "3f", Label "2", runtime "true",
       Op TestL [R EAX,R EAX], Label "3", Branch cc (label target)]
    effect op args = case (op,args) of
      (WriteOutput,[r]) -> pure [load r RDI,runtime "write"]
      (StoreVar loc,[r]) -> do
        dst <- location loc
        pure [load r RAX,mov (R RAX) dst]
      (StoreIndex,[obj,index,value]) -> pure
        [load obj RDI,load index RSI,load value RDX,runtime "set"]
      (MatchFail,[]) -> pure [runtime "match_fail"]
      (PrepareScope,[]) -> pure [runtime "scope"]
      (EnterScope,[]) -> pure [runtime "enter"]
      (LeaveScope,[]) -> pure [runtime "leave_scope"]
      (DefineLabel target,[]) -> pure [Label (label target)]
      (Jump target,[]) -> pure [JumpTo (label target)]
      (JumpIfZero target,[r]) -> pure (branch E target r)
      (JumpIfNonZero target,[r]) -> pure (branch NE target r)
      (Begin _ _,[]) -> pure []
      (End,[]) -> pure (check ++ mainReturn frame)
      (End,[r]) -> pure (check ++ [load r RAX] ++ restore frame)
      _ -> invalid

typeCode :: PatternType -> Int
typeCode kind = case kind of
  IntType -> 0; StringType -> 1; ArrayType -> 2; SExpressionType -> 3
