module X86 (machineToX86) where

import AST (BinOp (..), PatternType (..))
import qualified Data.ByteString as Bytes
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Machine (Instruction (..), Location (..), MachineProgram (..), PatternTest (..))
import MachineInterpreter (validateMachine)

machineToX86 :: MachineProgram -> Either String String
machineToX86 program@(MachineProgram instructions) = do
  either (Left . show) Right (validateMachine program)
  let names = nub [name | instruction <- instructions, name <- locationName instruction]
      strings = nub [value | instruction <- instructions, value <- stringValue instruction]
      labels = Map.fromList (zip [name | DefineLabel name <- instructions] [0 :: Int ..])
      variables = Map.fromList (zip names [0 :: Int ..])
      literals = Map.fromList (zip strings [0 :: Int ..])
  code <- concat <$> traverse (emit variables labels literals) (zip [0 :: Int ..] instructions)
  let endCode = if null instructions || last instructions /= End then finish else []
      dataCode = if null strings then [] else
        [".section __TEXT,__cstring,cstring_literals"]
          ++ concatMap (renderString literals) strings
  pure (unlines (header (length names) ++ code ++ endCode ++ dataCode))
  where
    header count =
      [ ".text", ".globl _main", ".p2align 4, 0x90", "_main:"
      , "    pushq %rbp", "    movq %rsp, %rbp"
      , "    movl $" ++ show count ++ ", %edi", "    call _sil_init"
      ]
    finish = ["    call _sil_end", "    xorl %eax, %eax", "    leave", "    ret"]

locationName :: Instruction -> [String]
locationName instruction = case instruction of
  LoadVar (Glob name) -> [name]
  StoreVar (Glob name) -> [name]
  _ -> []

stringValue :: Instruction -> [String]
stringValue instruction = case instruction of
  PushString value -> [value]
  MakeSExpression name _ -> [name]
  MatchPattern (TagTest name _) -> [name]
  _ -> []

renderString :: Map.Map String Int -> String -> [String]
renderString literals value =
  [stringLabel (literals Map.! value) ++ ":"
  , "    .byte " ++ commaList (map show (Bytes.unpack (Encoding.encodeUtf8 (Text.pack value))) ++ ["0"])
  ]

commaList :: [String] -> String
commaList = foldr1 (\left right -> left ++ ", " ++ right)

stringLabel :: Int -> String
stringLabel n = ".L_sil_string_" ++ show n

jumpLabel :: Map.Map String Int -> String -> String
jumpLabel labels name = ".L_sil_label_" ++ show (labels Map.! name)

emit :: Map.Map String Int -> Map.Map String Int -> Map.Map String Int
  -> (Int, Instruction) -> Either String [String]
emit variables labels strings (position, instruction) = case instruction of
  ReadInput -> pure (call "read")
  WriteOutput -> pure (call "write")
  LoadVar location -> variableCall "load" location
  StoreVar location -> variableCall "store" location
  PushConst value -> pure ["    movabsq $" ++ show value ++ ", %rdi", "    call _sil_const"]
  PushString value -> pure (stringArgument value
    ++ ["    movl $" ++ show (Bytes.length (Encoding.encodeUtf8 (Text.pack value))) ++ ", %esi"]
    ++ call "string")
  MakeArray count -> pure (integerArgument count ++ call "array")
  MakeSExpression name count -> pure (stringArgument name
    ++ ["    movl $" ++ show count ++ ", %esi"] ++ call "sexp")
  LoadIndex -> pure (call "elem")
  StoreIndex -> pure (call "set")
  ObjectLength -> pure (call "length")
  ApplyBinOp operation -> pure (integerArgument (opCode operation) ++ call "binop")
  MatchPattern test -> pure (case test of
    TypeTest kind -> integerArgument (typeCode kind) ++ call "match_type"
    TagTest name count -> stringArgument name
      ++ ["    movl $" ++ show count ++ ", %esi"] ++ call "match_tag")
  DupTop -> pure (call "dup")
  DropTop -> pure (call "drop")
  MatchFail -> pure (call "match_fail")
  PrepareScope -> pure (call "scope")
  EnterScope -> pure (call "enter")
  LeaveScope -> pure (call "leave_scope")
  DefineLabel name -> pure [jumpLabel labels name ++ ":"]
  Jump name -> pure ["    jmp " ++ jumpLabel labels name]
  JumpIfZero name -> pure (call "pop_true" ++ ["    testl %eax, %eax", "    je " ++ jumpLabel labels name])
  JumpIfNonZero name -> pure (call "pop_true" ++ ["    testl %eax, %eax", "    jne " ++ jumpLabel labels name])
  Call name -> pure ["    call " ++ jumpLabel labels name]
  Begin arguments locals -> pure
    ((if position == 0 then [] else ["    pushq %rbp", "    movq %rsp, %rbp"])
      ++ ["    movl $" ++ show arguments ++ ", %edi"
         , "    movl $" ++ show locals ++ ", %esi"
         , "    movl $" ++ show (if position == 0 then 1 :: Int else 0) ++ ", %edx"]
      ++ call "begin")
  End -> pure (call "end" ++ ["    xorl %eax, %eax", "    leave", "    ret"])
  where
    call name = ["    call _sil_" ++ name]
    integerArgument n = ["    movl $" ++ show n ++ ", %edi"]
    stringArgument value = ["    leaq " ++ stringLabel (strings Map.! value) ++ "(%rip), %rdi"]
    variableCall name location = do
      (kind, slot) <- case location of
        Glob variable -> Right (0 :: Int, variables Map.! variable)
        Loc n | n >= 0 -> Right (1, n)
        Arg n | n >= 0 -> Right (2, n)
        _ -> Left ("x86-64: invalid location " ++ show location)
      pure (["    movl $" ++ show kind ++ ", %edi"
            , "    movl $" ++ show slot ++ ", %esi"] ++ call name)

opCode :: BinOp -> Int
opCode op = case op of
  Add -> 0; Sub -> 1; Mul -> 2; Div -> 3; Mod -> 4
  Eq -> 5; Neq -> 6; Lt -> 7; Le -> 8; Gt -> 9; Ge -> 10
  And -> 11; Or -> 12

typeCode :: PatternType -> Int
typeCode kind = case kind of
  IntType -> 0; StringType -> 1; ArrayType -> 2; SExpressionType -> 3
