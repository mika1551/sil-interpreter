module Main (main) where

import AST
import CLI
import qualified Chaitin as C
import Compiler (compileProgram, compileProgramChecked)
import Data.Char (isSpace)
import Data.Either (isLeft)
import Data.List (isInfixOf, subsequences, sort)
import Interpreter
import qualified Environment as Env
import Input (InputValue (..), parseInputValues)
import Json
import JsonParser (parseJsonProgram)
import qualified Machine as M
import qualified MachineInterpreter as MI
import MachineParser (parseMachine)
import Parser
import System.Exit (exitFailure)
import TaggedExpr (evalCompiled, runTagged)
import RegisterIR
import qualified Interference as I
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import StackDepth
import Test.HUnit
import X86 (machineToX86)

main :: IO ()
main = do
  result <- runTestTT tests
  if errors result + failures result == 0 then pure () else exitFailure

parseOK :: String -> Program
parseOK source =
  case parseProgram source of
    Right (Program [ScopedBlock (Scope [] statements)]) -> Program (map unscoped statements)
    Right program -> error ("expected a declaration-free fixture: " ++ show program)
    Left err -> error ("parse failed: " ++ err)
  where
    unscoped statement = case statement of
      ScopedBlock (Scope [] body) -> Block (map unscoped body)
      Block body -> Block (map unscoped body)
      If condition yes no -> If condition (unscoped yes) (unscoped <$> no)
      While condition body -> While condition (unscoped body)
      DoWhile body condition -> DoWhile (unscoped body) condition
      For initial condition step body -> For initial condition step (unscoped body)
      Switch value branches -> Switch value [(pat, unscoped body) | (pat, body) <- branches]
      _ -> statement

parseJsonOK :: String -> Program
parseJsonOK source = case parseJsonProgram source of
  Right program -> program
  Left err -> error ("JSON parse failed: " ++ err)

mkEq :: (Eq a, Show a) => String -> a -> a -> Test
mkEq label expected actual = TestCase (assertEqual label expected actual)

mkBool :: String -> Bool -> Test
mkBool label condition = TestCase (assertBool label condition)

trim :: String -> String
trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace

checks :: Test
checks = TestList
  [ mkEq "parse program block as a lexical scope"
      (Right (Program [ScopedBlock (Scope [] [Assign "x" (Const 5)])]))
      (parseProgram "{ x = 5; }")
  , mkEq "parse function-style read/write"
      (Program [ReadVar "n", Write (Var "n")])
      (parseOK "{ read(n); write(n); }")
  , mkEq "parse arithmetic precedence"
      (Program [Assign "x" (Bin Add (Const 1) (Bin Mul (Const 2) (Const 3)))])
      (parseOK "{ x = 1 + 2 * 3; }")
  , mkEq "parse comparison and logic"
      (Program [Assign "flag" (Bin Or (Bin And (Bin Ge (Var "a") (Const 0)) (Bin Le (Var "b") (Const 10))) (Bin Eq (Var "c") (Const 1)))])
      (parseOK "{ flag = ((a >= 0) && (b <= 10)) !! (c == 1); }")
  , mkEq "parse while block"
      (Program [While (Bin Gt (Var "n") (Const 0)) (Block [AssignOp "n" Sub (Const 1)])])
      (parseOK "{ while (n > 0) { n -= 1; } }")
  , mkEq "parse if else"
      (Program [If (Bin Eq (Var "x") (Const 0)) (Write (Var "x")) (Just (Write (Const 1)))])
      (parseOK "{ if (x == 0) write(x); else write(1); }")
  , mkEq "parse elif"
      (Program [If (Bin Gt (Var "x") (Const 0)) (Assign "y" (Const 1)) (Just (If (Bin Lt (Var "x") (Const 0)) (Assign "y" (Const 2)) Nothing))])
      (parseOK "{ if (x > 0) y = 1; elif (x < 0) y = 2; }")
  , mkEq "parse do while"
      (Program [DoWhile (Assign "x" (Const 1)) (Bin Gt (Var "x") (Const 0))])
      (parseOK "{ do x = 1; while (x > 0); }")
  , mkEq "parse for loop"
      (Program [For (Assign "i" (Const 0)) (Bin Lt (Var "i") (Const 3)) (AssignOp "i" Add (Const 1)) (Write (Var "i"))])
      (parseOK "{ for (i = 0; i < 3; i += 1) write(i); }")
  , mkEq "parse block and skip"
      (Program [Block [Assign "a" (Const 1), Skip, Write (Var "a")]])
      (parseOK "{ { a = 1; skip; write(a); } }")
  , mkEq "parse comments"
      (Program [Assign "x" (Const 5)])
      (parseOK "{ -- comment\n x = 5; (* block comment *) }")
  , mkEq "keyword prefix and apostrophe in identifier"
      (Program [Assign "read'value" (Const 2), Write (Var "read'value")])
      (parseOK "{ read'value = 2; write(read'value); }")
  , mkEq "or has lower precedence than and"
      (Program [Write (Bin Or (Const 1) (Bin And (Const 0) (Const 1)))])
      (parseOK "{ write(1 !! 0 && 1); }")
  , mkBool "reject legacy or spelling" (isLeft (parseProgram "{ write(1 || 0); }"))
  , mkBool "reject reserved word as identifier" (isLeft (parseProgram "{ if = 1; }"))
  , mkBool "reject unclosed comment" (isLeft (parseProgram "{ skip; (* unfinished }"))
  , mkBool "parse error includes source position"
      (case parseProgram "{\nwrite(1 + );\n}" of
        Left message -> "2:" `isInfixOf` message
        Right _ -> False)
  ]

runtimeChecks :: Test
runtimeChecks = TestList
  [ mkEq "run simple expression" (Right [3]) (runProgram [] (Program [Assign "x" (Const 3), Write (Var "x")]))
  , mkEq "run read then arithmetic"
      (Right [17])
      (runProgram [10, 7] (Program [ReadVar "x", ReadVar "y", Assign "z" (Bin Add (Var "x") (Var "y")), Write (Var "z")]))
  , mkEq "run all operators"
      (Right [5, 5, 12, 5, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1])
      (runProgram [] (Program
        [ Write (Bin Add (Const 2) (Const 3))
        , Write (Bin Sub (Const 9) (Const 4))
        , Write (Bin Mul (Const 3) (Const 4))
        , Write (Bin Div (Const 10) (Const 2))
        , Write (Bin Mod (Const 10) (Const 3))
        , Write (Bin Eq (Const 5) (Const 5))
        , Write (Bin Neq (Const 1) (Const 2))
        , Write (Bin Lt (Const 2) (Const 5))
        , Write (Bin Le (Const 5) (Const 5))
        , Write (Bin Gt (Const 6) (Const 2))
        , Write (Bin Ge (Const 7) (Const 7))
        , Write (Bin And (Const 1) (Const 1))
        , Write (Bin Or (Const 0) (Const 1))
        , Write (Bin Or (Const 1) (Const 0))
        ]))
  , mkEq "run assignment operators"
      (Right [7])
      (runProgram [] (Program [Assign "x" (Const 3), AssignOp "x" Add (Const 4), Write (Var "x")]))
  , mkEq "run while loop"
      (Right [3, 2, 1])
      (runProgram [] (Program [Assign "x" (Const 3), While (Bin Gt (Var "x") (Const 0)) (Block [Write (Var "x"), AssignOp "x" Sub (Const 1)])]))
  , mkEq "run if true else false"
      (Right [9])
      (runProgram [] (Program [Assign "x" (Const 9), If (Bin Gt (Var "x") (Const 0)) (Write (Var "x")) (Just (Write (Const 0)))]))
  , mkEq "run do while"
      (Right [3, 2, 1])
      (runProgram [] (Program [Assign "x" (Const 3), DoWhile (Block [Write (Var "x"), AssignOp "x" Sub (Const 1)]) (Bin Gt (Var "x") (Const 0))]))
  , mkEq "run for loop"
      (Right [0, 1, 2])
      (runProgram [] (Program [For (Assign "i" (Const 0)) (Bin Lt (Var "i") (Const 3)) (AssignOp "i" Add (Const 1)) (Write (Var "i"))]))
  , mkEq "undefined variable" (Left (UndefinedVariable "x")) (runProgram [] (Program [Write (Var "x")]))
  , mkEq "input exhausted" (Left InputExhausted) (runProgram [] (Program [ReadVar "x"]))
  , mkEq "division by zero" (Left DivisionByZero) (runProgram [] (Program [Assign "x" (Const 1), Write (Bin Div (Var "x") (Const 0))]))
  , mkEq "boolean operator semantics" (Right [0, 1]) (runProgram [] (Program [Write (Bin And (Const 1) (Const 0)), Write (Bin Or (Const 0) (Const 1))]))
  ]

cliChecks :: Test
cliChecks = TestList
  [ mkEq "parse run command" (Right (Run "program.sil" [1, 2, 3])) (parseCommand ["run", "program.sil", "--input", "1", "2", "3"])
  , mkEq "parse machine mode before input" (Right (RunMachine "program.sil" [1, 2, 3])) (parseCommand ["run", "program.sil", "--machine", "--input", "1", "2", "3"])
  , mkEq "parse machine mode after input" (Right (RunMachine "program.json" [1, 2, 3])) (parseCommand ["run", "program.json", "--input", "1", "2", "3", "--machine"])
  , mkEq "parse machine mode without input" (Right (RunMachine "program.sil" [])) (parseCommand ["run", "program.sil", "--machine"])
  , mkEq "parse machine run command" (Right (Run "program.sam" [1, 2, 3])) (parseCommand ["run", "program.sam", "--input", "1", "2", "3"])
  , mkEq "parse comma separated input" (Right (Run "program.sil" [3, 5, 4, 3])) (parseCommand ["run", "program.sil", "-i", "3,5,4,3"])
  , mkEq "parse ast compact" (Right (Ast "program.sil" Compact)) (parseCommand ["ast", "program.sil"])
  , mkEq "parse ast pretty" (Right (Ast "program.sil" Pretty)) (parseCommand ["ast", "program.sil", "--pretty"])
  , mkEq "parse check" (Right (Check "program.sil")) (parseCommand ["check", "program.sil"])
  , mkEq "parse machine check" (Right (Check "program.sam")) (parseCommand ["check", "program.sam"])
  , mkEq "parse compile to stdout" (Right (Compile "program.sil" Nothing)) (parseCommand ["compile", "program.sil"])
  , mkEq "parse compile to file" (Right (Compile "program.sil" (Just "program.sam"))) (parseCommand ["compile", "program.sil", "-o", "program.sam"])
  , mkEq "parse x86-64 compilation" (Right (CompileAsm "program.sil" (Just "program.s")))
      (parseCommand ["compile-asm", "program.sil", "-o", "program.s"])
  , mkEq "parse x86-64 compilation from machine code" (Right (CompileAsm "program.sam" Nothing))
      (parseCommand ["compile-asm", "program.sam"])
  , mkEq "parse help" (Right Help) (parseCommand ["--help"])
  , mkBool "parse invalid run option" (isLeft (parseCommand ["run", "program.sil", "--bogus"]))
  , mkBool "reject repeated machine flag" (isLeft (parseCommand ["run", "program.sil", "--machine", "--machine"]))
  , mkBool "parse input requires value" (isLeft (parseCommand ["run", "program.sil", "--input"]))
  , mkBool "help text contains commands" (any (\line -> "run" `isInfixOf` trim line && "Execute" `isInfixOf` trim line) (map trim (lines helpText)))
  , mkBool "help text mentions machine programs" (".sam" `isInfixOf` helpText)
  ]

jsonChecks :: Test
jsonChecks = TestList
  [ mkEq "skip is a string" "\"skip\"" (programToJson (Program [Skip]))
  , mkEq "assignment shape" "{\"assn\":{\"dst\":\"x\",\"src\":{\"const\":5}}}" (programToJson (Program [Assign "x" (Const 5)]))
  , mkEq "right nested sequence and block" "{\"seq\":{\"left\":{\"read\":\"x\"},\"right\":{\"seq\":{\"left\":{\"write\":{\"var\":\"x\"}},\"right\":\"skip\"}}}}" (programToJson (Program [ReadVar "x", Block [Write (Var "x"), Skip]]))
  , mkEq "compound assignment is expanded" "{\"assn\":{\"dst\":\"x\",\"src\":{\"binop\":\"+\",\"left\":{\"var\":\"x\"},\"right\":{\"const\":2}}}}" (programToJson (Program [AssignOp "x" Add (Const 2)]))
  , mkEq "if always has else" "{\"if\":{\"cond\":{\"const\":1},\"then\":\"skip\",\"else\":\"skip\"}}" (programToJson (Program [If (Const 1) Skip Nothing]))
  , mkBool "pretty json uses target fields" ("\"assn\"" `isInfixOf` programToPrettyJson (Program [Assign "x" (Const 5)]))
  , mkEq "parse JSON sequence and execute it" (Right [5])
      (runProgram [] (parseJsonOK "{\"seq\":{\"left\":{\"assn\":{\"dst\":\"x\",\"src\":{\"const\":5}}},\"right\":{\"write\":{\"var\":\"x\"}}}}"))
  , mkEq "parse JSON control flow and nested sequence" (Right [2, 1])
      (runProgram [] (parseJsonOK (programToJson (parseOK "{ x = 2; while (x > 0) { write(x); x -= 1; } }"))))
  , mkEq "parse JSON do and if" (Right [1, 2])
      (runProgram [] (parseJsonOK (programToJson (parseOK "{ x = 0; do { x += 1; write(x); } while (x < 2); if (x == 2) skip; else write(9); }"))))
  , mkEq "parse JSON all binary operators" (programToJson (parseOK "{ write(1 + 2 - 3 * 4 / 5 % 6 == 7 != 8 < 9 <= 10 > 11 >= 12 && 13 !! 14); }"))
      (programToJson (parseJsonOK (programToJson (parseOK "{ write(1 + 2 - 3 * 4 / 5 % 6 == 7 != 8 < 9 <= 10 > 11 >= 12 && 13 !! 14); }"))))
  , mkEq "JSON string escapes" (Program [ReadVar "x\n\x1f600"])
      (parseJsonOK "{\"read\":\"x\\n\\uD83D\\uDE00\"}")
  , mkBool "reject malformed JSON" (isLeft (parseJsonProgram "{\"write\":{\"const\":1,}}"))
  , mkBool "reject unknown statement" (isLeft (parseJsonProgram "{\"unknown\":1}"))
  , mkBool "reject missing expression field" (isLeft (parseJsonProgram "{\"write\":{\"binop\":\"+\",\"left\":{\"const\":1}}"))
  , mkBool "reject duplicate fields" (isLeft (parseJsonProgram "{\"assn\":{\"dst\":\"x\",\"dst\":\"y\",\"src\":{\"const\":1}}}"))
  , mkBool "reject escaped duplicate fields" (isLeft (parseJsonProgram "{\"assn\":{\"dst\":\"x\",\"d\\u0073t\":\"y\",\"src\":{\"const\":1}}}"))
  , mkBool "reject unknown operator" (isLeft (parseJsonProgram "{\"write\":{\"binop\":\"^\",\"left\":{\"const\":1},\"right\":{\"const\":2}}}"))
  , mkBool "reject integer overflow" (isLeft (parseJsonProgram "{\"write\":{\"const\":999999999999999999999999999999999999}}"))
  , mkBool "reject fractional constants" (isLeft (parseJsonProgram "{\"write\":{\"const\":1.5}}"))
  , mkBool "reject decimal integer constants" (isLeft (parseJsonProgram "{\"write\":{\"const\":1.0}}"))
  , mkBool "reject exponent constants" (isLeft (parseJsonProgram "{\"write\":{\"const\":1e0}}"))
  , mkBool "reject invalid Unicode surrogate" (isLeft (parseJsonProgram "{\"read\":\"\\uD800\"}"))
  ]

arrayInputChecks :: Test
arrayInputChecks = TestList
  [ mkEq "parse nested array and mixed scalar inputs"
      (Right [InputArray [InputNumber 1, InputArray [InputNumber (-2)], InputArray []], InputNumber 3])
      (parseInputValues ["[1, [-2], []]", "3"])
  , mkEq "parse empty array with surrounding whitespace"
      (Right [InputArray []]) (parseInputValues ["  [ ]  "])
  , mkEq "parse array split across arguments"
      (Right [InputArray [InputNumber 1, InputNumber 2]]) (parseInputValues ["[1,", "2]"])
  , mkEq "array input CLI command"
      (Right (RunValues "list_example.json" [InputArray [InputNumber 0]]))
      (parseCommand ["run", "list_example.json", "--input=[0]"])
  , mkEq "machine accepts array input"
      (Right (RunMachineValues "program.json" [InputArray [InputNumber 1]]))
      (parseCommand ["run", "program.json", "--machine", "-i", "[1]"])
  , TestList [mkBool ("reject invalid array input: " ++ source) (isLeft (parseInputValues [source]))
      | source <- ["", "[", "[1,]", "[1 2]", "[1;2]", "[1,,2]", "[1.5]", "[1e0]", "[true]", "[1]junk", "1,", "1,,2", "999999999999999999999999999999999999"]]
  , mkEq "JSON indexing expression"
      (Right (Program [Write (Index (Var "a") (Const 0))]))
      (parseJsonProgram "{\"write\":{\"elem\":{\"var\":\"a\"},\"index\":{\"const\":0}}}")
  , mkBool "JSON index error includes path"
      (case parseJsonProgram "{\"write\":{\"elem\":{\"var\":\"a\"},\"index\":false}}" of
        Left err -> "$.write.index" `isInfixOf` err
        Right _ -> False)
  , TestList [mkEq ("JSON length executes for " ++ show inputValue)
      (Right [OutputNumber size])
      (runProgramInput [inputValue]
        (parseJsonOK "{\"seq\":{\"left\":{\"read\":\"a\"},\"right\":{\"write\":{\"length\":{\"var\":\"a\"}}}}}"))
      | (inputValue, size) <- [(InputArray [InputNumber 1, InputArray []], 2),
                          (InputArray [], 0), (InputString "Привет 😀", 8), (InputString "", 0)]]
  , mkEq "JSON length of indexed value in arithmetic"
      (Right [OutputNumber 4])
      (runProgramInput [InputArray [InputString "abc"]]
        (parseJsonOK ("{\"seq\":{\"left\":{\"read\":\"a\"},\"right\":{\"write\":{\"binop\":\"+\","
          ++ "\"left\":{\"length\":{\"elem\":{\"var\":\"a\"},\"index\":{\"const\":0}}},\"right\":{\"const\":1}}}}}")))
  , mkBool "JSON length error includes operand path"
      (case parseJsonProgram "{\"write\":{\"length\":false}}" of
        Left err -> "$.write.length" `isInfixOf` err
        Right _ -> False)
  , mkBool "JSON length rejects extra fields"
      (isLeft (parseJsonProgram "{\"write\":{\"length\":{\"var\":\"a\"},\"extra\":0}}"))
  , mkEq "JSON nested array literals evaluate expressions in order"
      (Right [OutputArray [OutputNumber 7, OutputArray [OutputNumber 3], OutputArray []]])
      (runProgramInput [InputNumber 7]
        (parseJsonOK ("{\"seq\":{\"left\":{\"read\":\"a\"},\"right\":{\"write\":{\"array\":["
          ++ "{\"var\":\"a\"},{\"array\":[{\"binop\":\"+\",\"left\":{\"const\":1},\"right\":{\"const\":2}}]},"
          ++ "{\"array\":[]}]}}}}")))
  , mkEq "JSON length of an array literal"
      (Right [OutputNumber 2])
      (runProgramInput []
        (parseJsonOK "{\"write\":{\"length\":{\"array\":[{\"const\":1},{\"array\":[]}]}}}"))
  , mkEq "JSON indexing an array literal"
      (Right [OutputNumber 9])
      (runProgramInput []
        (parseJsonOK "{\"write\":{\"elem\":{\"array\":[{\"const\":9}]},\"index\":{\"const\":0}}}"))
  , mkBool "JSON array rejects non-array payload with path"
      (case parseJsonProgram "{\"write\":{\"array\":false}}" of
        Left err -> "$.write.array: expected an array" `isInfixOf` err
        Right _ -> False)
  , mkBool "JSON nested array error includes element path"
      (case parseJsonProgram "{\"write\":{\"array\":[{\"const\":1},{\"array\":[false]}]}}" of
        Left err -> "$.write.array[1].array[0]" `isInfixOf` err
        Right _ -> False)
  , mkBool "JSON array rejects extra fields"
      (isLeft (parseJsonProgram "{\"write\":{\"array\":[],\"extra\":0}}"))
  , mkBool "JSON indexing rejects extra fields"
      (isLeft (parseJsonProgram "{\"write\":{\"elem\":{\"var\":\"a\"},\"index\":{\"const\":0},\"extra\":0}}"))
  , mkEq "read nested array followed by integer"
      (Right [OutputNumber 7, OutputArray [OutputNumber 2], OutputNumber 9])
      (runProgramInput [InputArray [InputNumber 7, InputArray [InputNumber 2]], InputNumber 9]
        (Program [ReadVar "a", ReadVar "b", Write (Index (Var "a") (Const 0)),
                  Write (Index (Var "a") (Const 1)), Write (Var "b")]))
  , mkEq "read arrays preserve aliasing and independent allocations"
      (Right [OutputArray [OutputNumber 8], OutputArray [OutputNumber 1]])
      (runProgramInput [InputArray [InputNumber 1], InputArray [InputNumber 1]]
        (Program [ReadVar "a", ReadVar "b", Assign "alias" (Var "a"),
                  SetIndex (Var "alias") (Const 0) (Const 8), Write (Var "a"), Write (Var "b")]))
  , mkEq "empty array is one input value"
      (Left InputExhausted)
      (runProgramInput [InputArray []] (Program [ReadVar "a", ReadVar "b"]))
  , mkEq "array input bounds check"
      (Left (IndexOutOfBounds 0 0))
      (runProgramInput [InputArray []] (Program [ReadVar "a", Write (Index (Var "a") (Const 0))]))
  , mkEq "traverse nested list input"
      (Right [OutputNumber 10, OutputNumber 20])
      (runProgramInput [InputArray [InputNumber 1, InputNumber 10,
        InputArray [InputNumber 1, InputNumber 20, InputArray [InputNumber 0]]]]
        (parseJsonOK listProgram))
  ]
  where
    listProgram = "{\"seq\":{\"left\":{\"read\":\"head\"},\"right\":{\"while\":{"
      ++ "\"cond\":{\"binop\":\"!=\",\"left\":{\"elem\":{\"var\":\"head\"},\"index\":{\"const\":0}},\"right\":{\"const\":0}},"
      ++ "\"body\":{\"seq\":{\"left\":{\"write\":{\"elem\":{\"var\":\"head\"},\"index\":{\"const\":1}}},"
      ++ "\"right\":{\"assn\":{\"dst\":\"head\",\"src\":{\"elem\":{\"var\":\"head\"},\"index\":{\"const\":2}}}}}}}}}}"

stringInputChecks :: Test
stringInputChecks = TestList
  [ mkEq "parse string with whitespace and input delimiters"
      (Right [InputString " hello, [world] ", InputNumber 7])
      (parseInputValues ["\" hello, [world] \"", "7"])
  , mkEq "parse empty string and comma separated strings"
      (Right [InputString "", InputString "next"])
      (parseInputValues ["\"\",\"next\""])
  , mkEq "parse JSON string escapes"
      (Right [InputString "\"\\/\b\f\n\r\tA"])
      (parseInputValues ["\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0041\""])
  , mkEq "parse Unicode and surrogate pair escapes"
      (Right [InputString "Привет 😀", InputString "😀"])
      (parseInputValues ["\"Привет 😀\"", "\"\\uD83D\\uDE00\""])
  , mkEq "parse strings nested in mixed arrays"
      (Right [InputArray [InputString "hello", InputArray [InputString "", InputNumber 42]]])
      (parseInputValues ["[\"hello\", [\"\", 42]]"])
  , TestList [mkEq ("string input CLI option " ++ option)
      (Right (RunValues "echo.sil" [InputString "hello world"]))
      (parseCommand (["run", "echo.sil", option] ++ values))
      | (option, values) <- [("--input", ["\"hello world\""]), ("-i", ["\"hello world\""]),
                             ("--input=\"hello world\"", [])]]
  , mkEq "quoted flag remains string input"
      (Right (RunValues "echo.sil" [InputString "--machine"]))
      (parseCommand ["run", "echo.sil", "-i", "\"--machine\""])
  , TestList [mkEq "machine accepts string inputs"
      (Right (RunMachineValues "echo.sil" values))
      (parseCommand ["run", "echo.sil", "--machine", "-i", source])
      | (source, values) <- [("\"hello\"", [InputString "hello"]), ("[\"hello\"]", [InputArray [InputString "hello"]])]]
  , TestList [mkBool ("reject invalid string input: " ++ show source)
      (isLeft (parseInputValues [source]))
      | source <- ["hello", "\"unterminated", "\"trailing\\", "\"\\q\"", "\"\\uZZZZ\"",
                   "\"\\uD800\"", "\"\\uDE00\"", "\"line\nbreak\"", "\"tab\there\"",
                   "\"x\"junk", "\"a\"\"b\"", "[\"a\" \"b\"]"]]
  , mkEq "read and write string input through SIL"
      (Right [OutputString "hello world", OutputNumber 7])
      (runProgramInput [InputString "hello world", InputNumber 7]
        (parseOK "{ read(text); write(text); read(n); write(n); }"))
  , mkEq "read string and index through JSON"
      (Right [OutputNumber 65])
      (runProgramInput [InputString "ABC"]
        (parseJsonOK "{\"seq\":{\"left\":{\"read\":\"s\"},\"right\":{\"write\":{\"elem\":{\"var\":\"s\"},\"index\":{\"const\":0}}}}}"))
  , mkEq "input strings support length, indexing, mutation, and aliasing"
      (Right [OutputNumber 2, OutputNumber 65, OutputString "ZB", OutputString "AB"])
      (runProgramInput [InputString "AB", InputString "AB"]
        (Program [ReadVar "a", ReadVar "b", Assign "alias" (Var "a"),
                  Write (Length (Var "a")), Write (Index (Var "a") (Const 0)),
                  SetIndex (Var "alias") (Const 0) (Const 90), Write (Var "a"), Write (Var "b")]))
  , mkEq "nested string inputs are allocated independently"
      (Right [OutputArray [OutputString "Z", OutputArray [OutputString "A"]]])
      (runProgramInput [InputArray [InputString "A", InputArray [InputString "A"]]]
        (Program [ReadVar "a", SetIndex (Index (Var "a") (Const 0)) (Const 0) (Const 90),
                  Write (Var "a")]))
  , mkEq "empty string is one input value"
      (Right [OutputString "", OutputNumber 1])
      (runProgramInput [InputString "", InputNumber 1]
        (parseOK "{ read(s); write(s); read(n); write(n); }"))
  , mkEq "string input bounds check"
      (Left (IndexOutOfBounds 0 0))
      (runProgramInput [InputString ""]
        (Program [ReadVar "s", Write (Index (Var "s") (Const 0))]))
  ]

machineChecks :: Test
machineChecks = TestList
  [ mkEq "empty machine program" (Right []) (MI.runMachine [] (M.MachineProgram []))
  , mkEq "machine read, store, load, and write" (Right [12])
      (MI.runMachine [12] (M.MachineProgram
        [M.ReadInput, M.StoreVar (M.Glob "x"), M.LoadVar (M.Glob "x"), M.WriteOutput]))
  , mkEq "machine preserves binary operand order" (Right [6])
      (MI.runMachine [] (M.MachineProgram
        [M.PushConst 8, M.PushConst 2, M.ApplyBinOp Sub, M.WriteOutput]))
  , mkEq "zero branch consumes condition" (Right [7])
      (MI.runMachine [] (M.MachineProgram
        [M.PushConst 7, M.PushConst 0, M.JumpIfZero "done", M.DefineLabel "done", M.WriteOutput]))
  , mkEq "untaken zero branch and forward jump" (Right [10])
      (MI.runMachine [] (M.MachineProgram
        [ M.PushConst 1, M.JumpIfZero "otherwise", M.PushConst 10
        , M.Jump "done", M.DefineLabel "otherwise", M.PushConst 20
        , M.DefineLabel "done", M.WriteOutput
        ]))
  , mkEq "nonzero branch runs loop" (Right [3, 2, 1])
      (MI.runMachine [] (M.MachineProgram
        [ M.PushConst 3, M.StoreVar (M.Glob "x"), M.DefineLabel "loop"
        , M.LoadVar (M.Glob "x"), M.WriteOutput, M.LoadVar (M.Glob "x"), M.PushConst 1
        , M.ApplyBinOp Sub, M.StoreVar (M.Glob "x"), M.LoadVar (M.Glob "x")
        , M.JumpIfNonZero "loop"
        ]))
  , mkEq "machine stack underflow" (Left (MI.StackUnderflow 0))
      (MI.runMachine [] (M.MachineProgram [M.WriteOutput]))
  , mkEq "machine undefined variable" (Left (MI.UndefinedVariable "x"))
      (MI.runMachine [] (M.MachineProgram [M.LoadVar (M.Glob "x")]))
  , mkEq "machine input exhausted" (Left MI.InputExhausted)
      (MI.runMachine [] (M.MachineProgram [M.ReadInput]))
  , mkEq "machine division by zero" (Left MI.DivisionByZero)
      (MI.runMachine [] (M.MachineProgram [M.PushConst 1, M.PushConst 0, M.ApplyBinOp Div]))
  , mkEq "machine duplicate label" (Left (MI.DuplicateLabel "here"))
      (MI.runMachine [] (M.MachineProgram [M.DefineLabel "here", M.DefineLabel "here"]))
  , mkEq "machine unknown label" (Left (MI.UnknownLabel "missing"))
      (MI.runMachine [] (M.MachineProgram [M.Jump "missing"]))
  , mkEq "validate machine labels" (Left (MI.UnknownLabel "missing"))
      (MI.validateMachine (M.MachineProgram [M.Jump "missing"]))
  , TestList (map matchingOperator operators)
  ]
  where
    operators = [Add, Sub, Mul, Div, Mod, Eq, Neq, Lt, Le, Gt, Ge, And, Or]
    matchingOperator op = mkEq ("machine matches direct operator " ++ show op)
      (runProgram [] (Program [Write (Bin op (Const 8) (Const 2))]))
      (case MI.runMachine [] (M.MachineProgram
        [M.PushConst 8, M.PushConst 2, M.ApplyBinOp op, M.WriteOutput]) of
        Right result -> Right result
        Left err -> error (show err))

machineParserChecks :: Test
machineParserChecks = TestList
  [ mkEq "parse empty machine program" (Right (M.MachineProgram [])) (parseMachine "[]")
  , mkEq "parse every machine instruction"
      (Right (M.MachineProgram
        [ M.ReadInput, M.WriteOutput, M.LoadVar (M.Glob "x"), M.StoreVar (M.Glob "x")
        , M.PushConst (-2), M.ApplyBinOp Add, M.DefineLabel "end"
        , M.Jump "end", M.JumpIfZero "end", M.JumpIfNonZero "end"
        ]))
      (parseMachine "[\"READ\",\"WRITE\",{\"LD\":[\"Glob\",\"x\"]},{\"ST\":[\"Glob\",\"x\"]},{\"CONST\":-2},{\"BINOP\":\"+\"},{\"LABEL\":\"end\"},{\"JMP\":\"end\"},{\"JZ\":\"end\"},{\"JNZ\":\"end\"}]")
  , mkEq "parsed machine program executes" (Right [9])
      (case parseMachine "[\"READ\",{\"ST\":[\"Glob\",\"x\"]},{\"LD\":[\"Glob\",\"x\"]},\"WRITE\"]" of
        Left err -> error err
        Right program -> MI.runMachine [9] program)
  , mkBool "reject non-array machine root" (isLeft (parseMachine "{\"CONST\":1}"))
  , mkBool "reject unknown machine instruction" (isLeft (parseMachine "[\"PUSH\"]"))
  , mkBool "reject string operands for LD and ST"
      (all (isLeft . parseMachine) ["[{\"LD\":\"x\"}]", "[{\"ST\":\"x\"}]"])
  , mkBool "reject missing machine operand" (isLeft (parseMachine "[\"LD\"]"))
  , mkBool "reject extra instruction fields" (isLeft (parseMachine "[{\"LD\":[\"Glob\",\"x\"],\"ST\":[\"Glob\",\"y\"]}]"))
  , mkBool "reject duplicate instruction fields" (isLeft (parseMachine "[{\"LD\":[\"Glob\",\"x\"],\"LD\":[\"Glob\",\"y\"]}]"))
  , mkBool "reject unknown machine operator" (isLeft (parseMachine "[{\"BINOP\":\"^\"}]"))
  , mkBool "reject incorrect machine operand type" (isLeft (parseMachine "[{\"JMP\":3}]"))
  , mkBool "reject fractional machine constant" (isLeft (parseMachine "[{\"CONST\":1.5}]"))
  , mkBool "reject decimal machine constant" (isLeft (parseMachine "[{\"CONST\":1.0}]"))
  , mkBool "reject overflowing machine constant" (isLeft (parseMachine "[{\"CONST\":999999999999999999999999999999999999}]"))
  , mkBool "machine parse error identifies instruction"
      (case parseMachine "[{\"CONST\":1},{\"ST\":2}]" of
        Left err -> "$[1].ST" `isInfixOf` err
        Right _ -> False)
  ]

compilerChecks :: Test
compilerChecks = TestList
  [ mkEq "skip emits the program terminator" (M.MachineProgram [M.End])
      (compileProgram (Program [Skip]))
  , mkEq "if without else falls through without an unconditional jump"
      (M.MachineProgram [M.PushConst 1, M.JumpIfZero "L_else_0",
                         M.PushConst 2, M.WriteOutput, M.DefineLabel "L_else_0", M.End])
      (compileProgram (Program [If (Const 1) (Write (Const 2)) Nothing]))
  , mkEq "empty branches still evaluate the condition"
      (Left MI.DivisionByZero)
      (MI.runMachine [] (compileProgram
        (Program [If (Bin Div (Const 1) (Const 0)) Skip (Just Skip)])))
  , mkEq "straight-line compilation follows stack operand order"
      (M.MachineProgram [M.ReadInput, M.StoreVar (M.Glob "x"), M.LoadVar (M.Glob "x"), M.PushConst 2,
                         M.ApplyBinOp Sub, M.StoreVar (M.Glob "x"), M.LoadVar (M.Glob "x"), M.WriteOutput, M.End])
      (compileProgram (parseJsonOK (programToJson (parseOK "{ read(x); x -= 2; write(x); }"))))
  , mkEq "compiled instructions round-trip through SAM JSON"
      (Right (compileProgram (parseOK "{ if (1) write(2); else write(3); }")))
      (parseMachine (machineToJson (compileProgram (parseOK "{ if (1) write(2); else write(3); }"))))
  , mkEq "compiled expression keeps eager boolean evaluation"
      (Left MI.DivisionByZero)
      (MI.runMachine [] (compileProgram (parseOK "{ write(0 && (1 / 0)); }")))
  , TestList (map matches directCases)
  , TestList (map matchesWithInput inputCases)
  ]
  where
    directCases =
      [ "{ if (0) write(1); else write(2); }"
      , "{ if (1) write(1); else write(2); }"
      , "{ if (0) write(1); }"
      , "{ if (0) skip; else write(2); }"
      , "{ x = 0; while (x < 3) { write(x); x += 1; } }"
      , "{ x = 0; do { write(x); x += 1; } while (x < 3); }"
      , "{ for (i = 0; i < 3; i += 1) write(i); }"
      , "{ x = 2; while (x > 0) { y = 2; while (y > 0) { write(x * y); y -= 1; } x -= 1; } }"
      , "{ x = 2; while (x) { x -= 1; if (x) write(x); } }"
      ]
    inputCases =
      [ ([4, 5], "{ read(x); read(y); if (x < y) write(y); else write(x); }")
      , ([0], "{ read(x); if (x) write(1); else write(2); }")
      ]
    matches source = matchesWithInput ([], source)
    matchesWithInput (values, source) =
      let ast = parseOK source
          machine = compileProgram ast
      in TestList
        [ mkEq ("valid labels: " ++ source) (Right ()) (MI.validateMachine machine)
        , mkEq ("same output: " ++ source) (runProgram values ast)
            (case MI.runMachine values machine of
              Right result -> Right result
              Left err -> error (show err))
        ]

coloringChecks :: Test
coloringChecks = TestList
  [ Right (CompileAllocation "a.sam" (Just "homes")) ~=?
      parseCommand ["compile-asm","a.sam","--allocation","-o","homes"]
  , "reuses a color for nonadjacent nodes" ~: TestCase (do
      let result = C.colorGraph 2 Map.empty (graph [(V 0,V 1),(V 1,V 2)])
      result Map.! V 0 @=? result Map.! V 2
      [] @=? spills result)
  , "cheapest spill in a clique" ~: TestCase (do
      let costs = Map.fromList [(v,if v == V 3 then 1 else 10) | v <- vertices]
          result = C.colorGraph 4 costs (graph edges)
      C.Spill 0 @=? result Map.! V 3
      [0] @=? spills result)
  , "all simple graphs on five vertices" ~: TestCase
      (mapM_ verify [(k,es) | k <- [0..5], es <- subsequences edges])
  ]
  where
    vertices = map V [0..4]
    edges = [(a,b) | a <- vertices, b <- vertices, a < b]
    graph es = Map.fromList [(a, Set.fromList [b | (x,b) <- es ++ map swap es, x == a]) | a <- vertices]
    swap (a,b) = (b,a)
    spills result = sort [i | C.Spill i <- Map.elems result]
    verify (k,es) = do
      let result = C.colorGraph k Map.empty (graph es)
          slots = spills result
      vertices @=? Map.keys result
      [0..length slots-1] @=? slots
      assertBool "color outside palette" (and [0 <= i && i < k | C.Color i <- Map.elems result])
      assertBool "interfering vertices share a home"
        (all (\(a,b) -> result Map.! a /= result Map.! b) es)

interferenceChecks :: Test
interferenceChecks = TestList
  [ Right (CompileAnalysis "a.sam" (Just "a.txt") True) ~=?
      parseCommand ["compile-asm","a.sam","--ir","-o","a.txt","--live-ranges"]
  , Right (CompileAnalysis "a.sil" Nothing False) ~=?
      parseCommand ["compile-asm","a.sil","--interference"]
  , "back edge keeps a live across a dead write" ~:
      check [constant a, label "loop", write a, constant b, Effect (M.Jump "loop") []] (\result -> do
        pair @=? I.interference result
        Set.singleton a @=? I.liveOut (snd (I.listing result !! 2)))
  , "branch joins and overwrites" ~:
      check [constant a, constant b, Effect (M.JumpIfZero "join") [b],
             constant a, label "join", write a] (\result -> do
        pair @=? I.interference result
        Set.singleton a @=? I.liveOut (snd (I.listing result !! 2))
        Set.empty @=? I.liveIn (snd (I.listing result !! 3)))
  , "dying source, isolated registers and separate segments" ~:
      check [constant a,Move b a,Move b b,write b] (\result -> do
        Map.fromList [(a,Set.empty),(b,Set.empty)] @=? I.interference result
        assertBool "split at redefinition" $
          "2.out-3.in, 3.out-4.in" `isInfixOf` I.renderAnalysis True [result])
  , "frame-local graphs" ~: TestCase (case I.analyzeIR
      [constant a,Compute b (M.Call "f") [],write b,write a,Effect M.End [],
       label "f",Effect (M.Begin 0 0) [],constant a,Effect M.End [a]] of
        Right [caller,callee] -> do
          pair @=? I.interference caller
          Map.singleton a Set.empty @=? I.interference callee
        other -> assertFailure (show other))
  , TestCase $ assertBool "unknown target" (isLeft (I.analyzeIR [Effect (M.Jump "bad") []]))
  ]
  where
    a = V 0
    b = V 1
    pair = Map.fromList [(a,Set.singleton b),(b,Set.singleton a)]
    constant r = Compute r (M.PushConst 1) []
    label name = Effect (M.DefineLabel name) []
    write r = Effect M.WriteOutput [r]
    check code verify = TestCase $ case I.analyzeIR code of
      Right [result] -> verify result
      other -> assertFailure (show other)

registerChecks :: Test
registerChecks = TestList
  [ Right (CompileIR "a.sam" (Just "a.ir")) ~=?
      parseCommand ["compile-asm", "a.sam", "--output", "a.ir", "--ir"]
  , TestCase $ assertBool "duplicate flag" $
      isLeft (parseCommand ["compile-asm", "a.sam", "--ir", "--ir"])
  , "right-heavy subtraction uses two registers" ~:
      Right [constant 0 2, constant 1 3, Compute (V 0) (M.ApplyBinOp Mul) [V 0,V 1],
             constant 1 10, Compute (V 0) (M.ApplyBinOp Sub) [V 1,V 0],
             Effect M.WriteOutput [V 0]] ~=?
      lower [c 10,c 2,c 3,M.ApplyBinOp Mul,M.ApplyBinOp Sub,M.WriteOutput]
  , "join and duplicate" ~:
      Right [Compute (V 0) M.ReadInput [],Move (V 1) (V 0),
             Effect (M.JumpIfZero "done") [V 1],constant 0 42,
             Effect (M.DefineLabel "done") [],Effect M.WriteOutput [V 0]] ~=?
      lower [M.ReadInput,M.DupTop,M.JumpIfZero "done",M.DropTop,c 42,
             M.DefineLabel "done",M.WriteOutput]
  , "call preserves caller and passes top as argument zero" ~:
      Right [constant 0 9,constant 1 2,constant 2 1,
             Compute (V 1) (M.Call "f") [V 2,V 1],Effect M.End [],
             Effect (M.DefineLabel "f") [],Effect (M.Begin 2 0) [],
             Compute (V 0) (M.LoadVar (M.Arg 0)) [],Effect M.End [V 0]] ~=?
      lower [c 9,c 2,c 1,M.Call "f",M.End,M.DefineLabel "f",M.Begin 2 0,
             M.LoadVar (M.Arg 0),M.End]
  , TestCase $ assertBool "underflow" (isLeft (lower [M.WriteOutput]))
  ]
  where
    lower = machineToIR . M.MachineProgram
    c = M.PushConst
    constant n value = Compute (V n) (c value) []

tests :: Test
tests = TestList
  [ TestLabel "Chaitin" coloringChecks
  , TestLabel "interference" interferenceChecks
  , TestLabel "register IR" registerChecks
  , TestLabel "environment" environmentChecks
  , TestLabel "scoped interpreter" scopedInterpreterChecks
  , TestLabel "scoped stack machine" scopedMachineChecks
  , TestLabel "machine binding scopes" machineScopeChecks
  , TestLabel "compiled matching" compiledPatternChecks
  , TestLabel "pattern matching" patternChecks
  , TestLabel "parser" checks
  , TestLabel "runtime" runtimeChecks
  , TestLabel "cli" cliChecks
  , TestLabel "json" jsonChecks
  , TestLabel "array input" arrayInputChecks
  , TestLabel "string input" stringInputChecks
  , TestLabel "machine" machineChecks
  , TestLabel "machine parser" machineParserChecks
  , TestLabel "compiler" compilerChecks
  , TestLabel "compiled strings and arrays" extendedCompilerChecks
  , TestLabel "tagged expressions" taggedExprChecks
  , TestLabel "S-expressions" sexpressionChecks
  , TestLabel "value operations and traversal" valueOperationChecks
  , TestLabel "stack depths" stackDepthChecks
  , TestLabel "x86-64 assembly" x86Checks
  ]

x86Checks :: Test
x86Checks = TestList
  [ mkEq "teacher example compiles to the expected machine instructions"
      (Right (M.MachineProgram
        [ M.PushConst 0, M.StoreVar (M.Glob "x")
        , M.PushConst 0, M.StoreVar (M.Glob "y")
        , M.PushConst 0, M.StoreVar (M.Glob "z")
        , M.PushConst 3, M.StoreVar (M.Glob "x")
        , M.PushConst 4, M.StoreVar (M.Glob "y")
        , M.LoadVar (M.Glob "x"), M.LoadVar (M.Glob "y"), M.ApplyBinOp Add
        , M.PushConst 6, M.ApplyBinOp Mul, M.StoreVar (M.Glob "z"), M.End ]))
      compiled
  , mkBool "x86-64 assembly translates the teacher example"
      (case compiled >>= machineToX86 of
        Right assembly -> all (`isInfixOf` assembly)
          [ ".globl main", ".bss", "movabsq $7, %rax"
          , "movq .L_sil_global_0(%rip), %rax", "movq %rax, .L_sil_global_2(%rip)"
          , "addq %rcx, %rax", "imulq %rcx, %rax", "call sil_binop", "jo 8f"
          , "xorl %eax, %eax", "movq -8(%rbp), %rbx", "leave\n    ret" ]
        Left _ -> False)
  , mkBool "small integers need no runtime helpers"
      (case machineToX86 (M.MachineProgram [M.PushConst (-1),M.End]) of
        Right assembly -> "movabsq $-1, %rax" `isInfixOf` assembly && not ("call " `isInfixOf` assembly)
        Left _ -> False)
  , mkBool "large constants use the wide integer helper"
      (case machineToX86 (M.MachineProgram [M.PushConst maxBound,M.End]) of
        Right assembly -> "call sil_wide" `isInfixOf` assembly
        Left _ -> False)
  , mkBool "invalid frame offsets rejected before assembly"
      (isLeft (machineToX86 (M.MachineProgram [M.Begin 0 1,M.LoadVar (M.Loc 1),M.End])))
  , mkBool "all reference machine instruction forms lower to x86-64"
      (all (not . isLeft . machineToX86 . M.MachineProgram . (replicate 3 (M.PushConst 1) ++) . pure)
        [ M.ReadInput, M.WriteOutput, M.LoadVar (M.Glob "x")
        , M.StoreVar (M.Glob "x"), M.PushConst 1, M.ApplyBinOp Sub
        , M.MakeArray 2, M.PushString "hello", M.ObjectLength
        , M.LoadIndex, M.StoreIndex, M.MakeSExpression "Node" 1
        , M.MatchPattern (M.TypeTest IntType), M.MatchPattern (M.TagTest "Node" 1)
        , M.DupTop, M.DropTop, M.PrepareScope, M.EnterScope, M.LeaveScope
        ])
  , mkBool "labels and jumps lower to native control flow"
      (case machineToX86 (M.MachineProgram
          [M.DefineLabel "again", M.PushConst 1, M.JumpIfZero "again",
           M.PushConst 0, M.JumpIfNonZero "again", M.Jump "again"]) of
        Right assembly -> all (`isInfixOf` assembly)
          [".L_sil_label_0:", "je .L_sil_label_0",
           "jne .L_sil_label_0", "jmp .L_sil_label_0"]
        Left _ -> False)
  , mkBool "assembly rejects stack underflow"
      (isLeft (machineToX86 (M.MachineProgram [M.WriteOutput])))
  , mkBool "invalid jump still fails validation"
      (isLeft (machineToX86 (M.MachineProgram [M.Jump "missing"])))
  , mkBool "string bytes are emitted in UTF-8"
      (case machineToX86 (M.MachineProgram [M.PushString "é"]) of
        Right assembly -> ".byte 195, 169, 0" `isInfixOf` assembly
        Left _ -> False)
  ]
  where
    compiled = parseProgram
      "{ var x, y, z; x = 3; y = 4; z = (x + y) * 6; }" >>= compileProgramChecked

scopedInterpreterChecks :: Test
scopedInterpreterChecks = TestList
  [ runs "declarations, ordered initializers, and read" [8] [6, 8, 4, 5]
      "{ var x, y = 4, z = y + 1; read(x); { var x = 6; write(x); } write(x); write(y); write(z); }"
  , runs "forward calls and mutual recursion" [] [1, 0]
      ("{ var result = even(6); fun even(n) { if (n == 0) return 1; return odd(n - 1); };"
        ++ " fun odd(n) { if (n == 0) return 0; return even(n - 1); }; write(result); write(even(3)); }")
  , runs "lexical lookup and mutation across calls in different scopes" [] [3, 100, 3, 99]
      ("{ var x = 99; fun outer() { var x = 1; fun bump(n) { x += n; return x; };"
        ++ " { var x = 100; write(bump(2)); write(x); } write(x); }; outer(); write(x); }")
  , runs "arguments are evaluated in order and returned objects retain identity" [] [7, 12, 7]
      ("{ var a = [0], order = 0; fun mark(n) { order = order * 10 + n; return n; };"
        ++ " fun put(obj, i, j) { obj[0] = i + j + 4; return obj; };"
        ++ " write(put(a, mark(1), mark(2))[0]); write(order); write(a[0]); }")
  , runs "return escapes switch, block, and for before the step" [] [4]
      ("{ fun find() { var i; for (i = 4; i < 5; i += 1 / 0) { switch (i) { case x -> return x: } }"
        ++ " return 0; }; write(find()); }")
  , runs "bare return escapes do-while before the condition" [] [6]
      "{ fun stop() { do { return; } while (1 / 0); }; stop() write(6); }"
  , runs "call statements are accepted in the for header" [] [0, 1]
      "{ var x; fun start() { x = 0; }; fun step() { x += 1; }; for (start(); x < 2; step()) write(x); }"
  , runs "return preserves cons and accepts a trailing colon" [] [1]
      "{ fun list() { return 3 : {}: }; write(list() == {3}); }"
  , fails "assignment needs a declaration" (UndefinedVariable "x") "{ x = 2; }"
  , fails "read needs a declaration before checking input" (UndefinedVariable "x") "{ read(x); }"
  , fails "uninitialized variable in compound assignment" (UninitializedVariable "x") "{ var x; x += 1; }"
  , fails "a reserved local hides an outer value in its initializer" (UninitializedVariable "x")
      "{ var x = 5; { var x = x; write(x); } }"
  , fails "a local does not escape its block" (UndefinedVariable "x") "{ { var x = 1; skip; } write(x); }"
  , fails "a function cannot see the caller's locals" (UndefinedVariable "x")
      "{ fun f() { return x; }; { var x = 1; write(f()); } }"
  , fails "a variable and function in the same scope collide" (DuplicateBinding "f")
      "{ var f; fun f() { skip; }; skip; }"
  , fails "duplicate parameters are detected at declaration" (DuplicateBinding "x")
      "{ fun f(x, x) { skip; }; skip; }"
  , fails "a variable shadows an enclosing function" (ExpectedFunction "f")
      "{ fun f() { skip; }; { var f; f(); } }"
  , fails "a function shadows an enclosing variable" (ExpectedVariable "f")
      "{ var f = 1; { fun f() { skip; }; f = 2; } }"
  , fails "unbound function" (UndefinedFunction "f") "{ f(); }"
  , fails "wrong number of arguments" (WrongArity "f" 1 0) "{ fun f(x) { skip; }; f(); }"
  , fails "fallthrough provides no expression value" (MissingReturnValue "f")
      "{ fun f() { skip; }; write(f()); }"
  , fails "top-level return" ReturnOutsideFunction "{ { return 1 / 0; } }"
  , TestList [mkBool ("invalid scope syntax: " ++ source) (isLeft (parseProgram source))
      | source <- ["{ var x; }", "{ skip; var x; }", "{ fun f() { skip; } f(); }", "{ var return; skip; }"]]
  , mkBool "compiled API rejects an undefined call nested in an expression"
      (isLeft (compileProgramChecked (Program [Write (ArrayLiteral [Call "f" []])])))
  ]
  where
    parseScoped source = either (error . ("parse failed: " ++)) id (parseProgram source)
    runs label inputs expected source = mkEq label (Right expected) (runProgram inputs (parseScoped source))
    fails label expected source = mkEq label (Left expected) (runProgram [] (parseScoped source))

scopedMachineChecks :: Test
scopedMachineChecks = TestList
  [ runs "block declarations reset on every loop entry" [0]
      ("{ var i = 0; while (i < 2) { var x;"
        ++ " if (i == 0) { x = 41; } else { write(x); } i = i + 1; } }")
  , runs "arguments evaluate left to right and bind first argument from top" [107, 12]
      ("{ var order; fun mark(x) { order = order * 10 + x; return x; };"
        ++ " fun diff(x, y) { x += 8; return x - y; };"
        ++ " write(100 + diff(mark(1), mark(2))); write(order); }")
  , runs "recursive calls restore local and argument slots" [24]
      ("{ fun fact(n) { var saved = n; if (n == 0) return 1;"
        ++ " return fact(n - 1) * saved; }; write(fact(4)); }")
  , runs "bare return and fallthrough supply zero" [0, 0]
      "{ fun bare() { return; }; fun fall() { skip; }; bare(); write(bare()); write(fall()); }"
  , runs "an early return leaves a switch and its enclosing loop" [4]
      ("{ fun find() { var i; for (i = 4; i < 5; i += 1 / 0) {"
        ++ " switch (i) { case x -> return x: } } return 0; }; write(find()); }")
  , runs "nested functions can see globals despite an enclosing local" [99]
      ("{ var x = 99; fun outer(x) { fun inner() { return x; }; return inner(); };"
        ++ " write(outer(1)); }")
  , mkEq "nested function cannot capture a local" (Left "undefined variable: x")
      (compile "{ fun outer() { var x = 1; fun inner() { return x; }; return inner(); }; outer(); }")
  , mkEq "source assignments require declarations" (Left "undefined variable: x")
      (compile "{ x = 1; write(x); }")
  , mkEq "source call arity is checked" (Left "f expects 1 arguments, got 0")
      (compile "{ fun f(x) { return x; }; write(f()); }")
  , mkEq "raw SAM takes the first argument from the top and keeps the caller stack" (Right [107])
      (execute (M.MachineProgram
        [ M.PushConst 100, M.PushConst 2, M.PushConst 9, M.Call "diff", M.ApplyBinOp Add, M.WriteOutput, M.End
        , M.DefineLabel "diff", M.Begin 2 1, M.LoadVar (M.Arg 0), M.LoadVar (M.Arg 1)
        , M.ApplyBinOp Sub, M.StoreVar (M.Loc 0), M.LoadVar (M.Loc 0), M.End
        ]))
  , mkBool "CALL target requires BEGIN"
      (isLeft (MI.validateMachine (M.MachineProgram [M.Call "f", M.End, M.DefineLabel "f", M.End])))
  , mkBool "callee cannot read below its operand stack boundary"
      (isLeft (MI.runMachine [] (M.MachineProgram
        [M.PushConst 99, M.Call "f", M.End, M.DefineLabel "f", M.Begin 0 0, M.DropTop, M.End])))
  ]
  where
    compile source = parseProgram source >>= compileProgramChecked
    execute program = do
      decoded <- parseMachine (machineToJson program)
      either (Left . show) Right (MI.runMachine [] decoded)
    runs name expected source = mkEq name (Right expected) (compile source >>= execute)

valueOperationChecks :: Test
valueOperationChecks = TestList
  [ matching "string concatenation and integer conversion"
      "{ write(\"a\" + \"b\"); write(\"n=\" + -42); write(7 + \"!\"); write(1 + 2); }"
      [OutputString "ab", OutputString "n=-42", OutputString "7!", OutputNumber 3]
  , matching "concatenation allocates a fresh string"
      "{ a = \"x\"; b = a; a += \"y\"; a[0] = 90; write(a); write(b); }"
      [OutputString "Zy", OutputString "x"]
  , matching "indexed string compound concatenation"
      "{ a = [\"x\"]; a[0] += 42; write(a[0]); }" [OutputString "x42"]
  , matching "structural list and object equality"
      ("{ write({} == {}); write({1} != {}); write({1, 2} == 1:2:{}); "
       ++ "write(Node([1, \"x\"], {}) == Node([1, \"x\"], {})); "
       ++ "write(Node(1) != Other(1)); write(Node(1) != Node(2)); "
       ++ "write(Node(1) != Node(1, 2)); write([] != {}); write(0 != {}); "
       ++ "write(\"1\" == 1); write([1] == [1, 2]); }")
      (map OutputNumber [1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 0])
  , matching "cyclic equality terminates and checks other fields"
      ("{ a = [0, 1]; a[0] = a; b = [0, 1]; b[0] = b; "
       ++ "write(a == b); b[1] = 2; write(a != b); "
       ++ "x = Node(0); x[0] = x; y = Node(0); y[0] = y; write(x == y); }")
      (map OutputNumber [1, 1, 1])
  , TestList [matching ("stack traversal: " ++ expression)
      (traversal expression) [OutputString expected]
      | (expression, expected) <-
          [("42", "[42]"), ("\"hello\"", "[hello]"), ("[]", "[array []]"),
           ("[1, \"hello\", [2, []]]", "[array [1, hello, array [2, array []]]]"),
           ("Node(1, [2], Leaf(\"x\"), Nil)", "[sexp [1, array [2], sexp [x], sexp []]]"),
           ("{}", "[sexp []]")]]
  , TestList [TestList
      [ mkBool ("direct invalid addition: " ++ source)
          (isLeft (runProgramValues [] (parseOK source)))
      , mkBool ("machine invalid addition: " ++ source)
          (isLeft (MI.runMachineValues [] (compileProgram (parseOK source))))
      ] | source <- ["{ write(\"x\" + []); }", "{ write([] + 1); }",
                     "{ write(1 + Node()); }", "{ write(\"x\" + Node()); }"]]
  ]
  where
    matching label source expected =
      let ast = parseOK source
      in TestList
        [ mkEq ("direct " ++ label) (Right expected) (runProgramValues [] ast)
        , mkEq ("machine " ++ label) (Right expected)
            (compileProgramChecked ast >>= either (Left . show) Right . MI.runMachineValues [])
        ]
    traversal expression = unlines
      [ "{ smth = " ++ expression ++ "; buf = \"[\"; stack = {[[smth], 0]};"
      , "while (stack != {}) { switch (stack) { case [vector, pos]:tl ->"
      , "if (pos >= vector.length) { buf += \"]\"; stack = tl } else {"
      , "if (pos < vector.length && pos > 0) { buf += \", \"; }"
      , "current = vector[pos]; pos += 1; switch (current) {"
      , "case x@#int -> buf += x; stack = [vector, pos]:tl"
      , "| case s@#string -> buf += s; stack = [vector, pos]:tl"
      , "| case a@#array -> buf += \"array [\"; stack = [a, 0]:[vector, pos]:tl"
      , "| case s@#sexp -> buf += \"sexp [\"; stack = [s, 0]:[vector, pos]:tl"
      , "} } } } write(buf) }"
      ]

stackDepthChecks :: Test
stackDepthChecks = TestList
  [ mkEq "empty program has zero depth" (Right (StackDepthInfo [] 0 (Just 0))) (analyze [])
  , mkEq "arithmetic depths are after each instruction"
      (Right (StackDepthInfo (map Just [1, 2, 3, 2, 1, 0]) 3 (Just 0)))
      (analyze [M.PushConst 1, M.PushConst 2, M.PushConst 3, M.ApplyBinOp Mul, M.ApplyBinOp Add, M.WriteOutput])
  , mkEq "branch joins use incoming edges, not textual order"
      (Right (StackDepthInfo (map Just [1, 0, 1, 1, 0, 1, 1, 0]) 1 (Just 0)))
      (analyze [M.PushConst 1, M.JumpIfZero "else", M.PushConst 2, M.Jump "end",
                M.DefineLabel "else", M.PushConst 3, M.DefineLabel "end", M.WriteOutput])
  , mkEq "loop back edge has a consistent depth"
      (Right (StackDepthInfo (map Just [0, 1, 0]) 1 (Just 0)))
      (analyze [M.DefineLabel "loop", M.PushConst 0, M.JumpIfNonZero "loop"])
  , mkEq "stack growth on a loop is rejected" (Left (InconsistentStackDepth 0 0 1))
      (analyze [M.DefineLabel "loop", M.PushConst 1, M.Jump "loop"])
  , mkEq "different branch depths are rejected" (Left (InconsistentStackDepth 4 0 1))
      (analyze [M.PushConst 1, M.JumpIfZero "end", M.PushConst 2, M.Jump "end", M.DefineLabel "end"])
  , mkEq "expression programs may leave a result at exit"
      (Right (StackDepthInfo [Just 1] 1 (Just 1))) (analyze [M.PushConst 42])
  , mkEq "MF has no successor and unreachable instructions cannot underflow"
      (Right (StackDepthInfo [Just 0, Nothing] 0 Nothing))
      (analyze [M.MatchFail, M.DropTop])
  , mkEq "jump skips unreachable code"
      (Right (StackDepthInfo [Just 0, Nothing, Just 0] 0 (Just 0)))
      (analyze [M.Jump "end", M.DropTop, M.DefineLabel "end"])
  , mkEq "unknown labels remain errors" (Left (InvalidMachine (MI.UnknownLabel "missing")))
      (analyze [M.Jump "missing"])
  , mkEq "duplicate labels remain errors" (Left (InvalidMachine (MI.DuplicateLabel "x")))
      (analyze [M.DefineLabel "x", M.DefineLabel "x"])
  , mkEq "negative constructor arity is rejected"
      (Left (InvalidStackOperand 0 "negative S-expression arity")) (analyze [M.MakeSExpression "X" (-1)])
  , TestList [mkEq ("underflow: " ++ show instruction)
      (Left (StackDepthUnderflow 0 required 0)) (analyze [instruction])
      | (instruction, required) <-
          [(M.WriteOutput, 1), (M.StoreVar (M.Glob "x"), 1), (M.MakeArray 2, 2), (M.MakeSExpression "X" 2, 2),
           (M.LoadIndex, 2), (M.StoreIndex, 3), (M.MatchPattern (M.TypeTest IntType), 1),
           (M.DupTop, 1), (M.DropTop, 1), (M.ObjectLength, 1), (M.ApplyBinOp Add, 2)]]
  , mkEq "objects, predicates and scopes preserve the right depths"
      (Right (StackDepthInfo (map Just [1, 2, 1, 2, 2, 1, 1, 2, 3, 0, 0, 1, 0, 0, 0]) 3 Nothing))
      (analyze [M.PushConst 1, M.PushConst 2, M.MakeArray 2, M.DupTop,
                M.MatchPattern (M.TypeTest ArrayType), M.DropTop, M.PrepareScope,
                M.PushConst 0, M.PushConst 3, M.StoreIndex, M.EnterScope,
                M.MakeSExpression "Nil" 0, M.WriteOutput, M.LeaveScope, M.MatchFail])
  , TestList [mkBool ("compiled source has balanced stack: " ++ source)
      (case analyzeStackDepth (compileProgram (parseOK source)) of
        Right info -> finalStackDepth info == Just 0
        Left _ -> False)
      | source <-
          [ "{ read(x); x += 1; if (x) write([x, 2]); else write(3); }"
          , "{ a = [[1]]; a[0][0] += 2; a[0][0] = 3; write(a); }"
          , "{ for (i = 0; i < 3; i += 1) { switch (Pair(i, Nil)) { case Pair(x, Nil) -> if (x) write(x); | case _ -> skip; } } }"
          , "{ do { switch (1) { case x -> switch (2) { case y -> write(x + y); } } } while (0); }"
          ]]
  , mkBool "listing uses aligned labels and after-instruction comments"
      (case machineToStackListing (M.MachineProgram [M.DefineLabel "start", M.PushConst 42, M.WriteOutput]) of
        Right listing -> "start:" `isInfixOf` listing && "CONST 42" `isInfixOf` listing
          && "--   1\n" `isInfixOf` listing && "--   0\n" `isInfixOf` listing
        Left _ -> False)
  , mkBool "listing identifies unreachable code"
      (case machineToStackListing (M.MachineProgram [M.MatchFail, M.WriteOutput]) of
        Right listing -> "-- unreachable" `isInfixOf` listing
        Left _ -> False)
  , mkEq "parse annotated compilation" (Right (CompileStackDepth "program.sil" Nothing))
      (parseCommand ["compile", "program.sil", "--stack-depth"])
  , mkEq "annotated compilation supports output before flag" (Right (CompileStackDepth "program.json" (Just "out.txt")))
      (parseCommand ["compile", "program.json", "-o", "out.txt", "--stack-depth"])
  , mkEq "annotated compilation supports output after flag" (Right (CompileStackDepth "program.sil" (Just "out.txt")))
      (parseCommand ["compile", "program.sil", "--stack-depth", "--output", "out.txt"])
  , mkBool "duplicate depth flag rejected" (isLeft (parseCommand ["compile", "p.sil", "--stack-depth", "--stack-depth"]))
  ]
  where
    analyze = analyzeStackDepth . M.MachineProgram

patternChecks :: Test
patternChecks = TestList
  [ TestList [mkEq ("direct matching: " ++ source) (Right expected) (run source)
      | (source, expected) <- successful]
  , TestList [mkEq ("JSON matching: " ++ source) (Right expected)
      (runProgram [] (parseJsonOK (programToJson (parseOK source))))
      | (source, expected) <- successful]
  , TestList [patternParity [] (parseOK source) | (source, _) <- successful]
  , mkEq "no matching branch" (Left NoMatchingPattern)
      (run "{ switch (1) { case 'a' -> skip; } }")
  , mkEq "pattern binding does not escape" (Left (UndefinedVariable "item"))
      (run "{ switch (1) { case item -> skip; } write(item); }")
  , mkEq "scrutinee errors propagate" (Left DivisionByZero)
      (run "{ switch (1 / 0) { case _ -> skip; } }")
  , mkEq "target JSON schema" targetJson (programToJson (parseOK schemaSource))
  , mkEq "target JSON schema decodes" (Right [97])
      (runProgram [] (parseJsonOK targetJson))
  , TestList [mkBool ("reject malformed switch: " ++ source) (isLeft (parseProgram source))
      | source <- ["{ switch (1) {} }", "{ switch (1) { case _ -> } }"
                  , "{ switch (1) { case #other -> skip; } }"
                  , "{ switch (1) { case 1 -> skip; } }"
                  , "{ switch (1) { case _ -> skip; | } }"
                  , "{ case = 1; }", "{ switch = 1; }"]]
  , TestList [mkBool ("reject malformed switch JSON: " ++ source)
        (isLeft (parseJsonProgram source)) | source <- malformedJson]
  , TestList [mkEq ("accept compiled pattern matching: " ++ source)
        (Right (compileProgram (parseOK source))) (compileProgramChecked (parseOK source))
      | source <- ["{ switch (1) { case _ -> skip; } }"
                  , "{ if (0) { switch (1) { case _ -> skip; } } }"
                  , "{ while (0) switch (1) { case _ -> skip; } }"]]
  , mkEq "checked compilation preserves existing compiler" (Right (compileProgram ordinary))
      (compileProgramChecked ordinary)
  ]
  where
    run source = runProgram [] (parseOK source)
    ordinary = parseOK "{ write(42); }"
    schemaSource = "{ switch (Leaf('a')) { case whole @ Leaf(x) -> write(x); | case _ -> skip; } }"
    targetJson = "{\"switch\":{\"scrutinee\":{\"sexp\":\"Leaf\",\"args\":[{\"const\":97}]},\"branches\":[{\"pattern\":{\"bind\":{\"pattern\":{\"sexp\":\"Leaf\",\"args\":[{\"bind\":{\"pattern\":{\"wildcard\":[]},\"name\":\"x\"}}]},\"name\":\"whole\"}},\"branch\":{\"write\":{\"var\":\"x\"}}},{\"pattern\":{\"wildcard\":[]},\"branch\":\"skip\"}]}}"
    malformedJson =
      [ "{\"switch\":{\"scrutinee\":{\"const\":1},\"branches\":[]}}"
      , "{\"switch\":{\"scrutinee\":{\"const\":1},\"branches\":false}}"
      , badPattern "{\"wildcard\":[1]}"
      , badPattern "{\"bind\":{\"name\":\"x\"}}"
      , badPattern "{\"array\":false}"
      , badPattern "{\"sexp\":\"Leaf\",\"args\":[false]}"
      , badPattern "{\"wildcard\":[],\"extra\":1}"
      ]
    badPattern p = "{\"switch\":{\"scrutinee\":{\"const\":1},\"branches\":[{\"pattern\":" ++ p ++ ",\"branch\":\"skip\"}]}}"
    successful =
      [ ("{ switch (42) { case _ -> write(1); write(2); | case _ -> write(3); } }", [1, 2])
      , ("{ switch (42) { case value -> write(value); } }", [42])
      , ("{ switch (\"hello\") { case \"other\" -> write(0); | case \"hello\" -> write(3); } }", [3])
      , ("{ switch ('a') { case 'b' -> write(0); | case 'a' -> write(5); } }", [5])
      , ("{ switch (Node(Leaf('a'), Nil)) { case whole @ Node(Leaf(item), Nil) -> write(item); write(whole.length); } }", [97, 2])
      , ("{ switch (['a', ['b']]) { case [first, [second]] -> write(first); write(second); } }", [97, 98])
      , ("{ switch ({}) { case {} -> write(8); } switch ({'a', 'b'}) { case {first, second} -> write(first); write(second); } }", [8, 97, 98])
      , ("{ switch ({'a', 'b', 'c'}) { case (first : second : rest) -> write(first); write(second); write(rest[0]); } }", [97, 98, 99])
      , ("{ switch ([1]) { case #int -> write(0); | case #string -> write(0); | case #sexp -> write(0); | case #array -> write(9); } switch (42) { case number @ #int -> write(number); } switch (\"hello\") { case #string -> write(10); } switch (Leaf(1)) { case #sexp -> write(11); } }", [9, 42, 10, 11])
      , ("{ switch (Pair(11, 11)) { case Pair(x, x) -> write(x); } switch (Pair(11, 22)) { case Pair(x, x) -> write(x); } switch ([33, 44]) { case [x, x] -> write(x); } switch ({55, 66}) { case {x, x} -> write(x); } switch (Leaf(77)) { case x @ Leaf(x) -> write(x); } switch (Pair(Leaf(88), Leaf(99))) { case Pair(Leaf(x), Leaf(x)) -> write(x); } }", [11, 22, 44, 66, 77, 99])
      , ("{ x = 5; switch (Pair(1, 2)) { case Pair(x, 'z') -> skip; | case _ -> write(x); } write(x); }", [5, 5])
      , ("{ x = 5; switch (1) { case x -> x = 2; y = 3; write(x); } write(x); write(y); }", [2, 5, 3])
      , ("{ total = 0; switch (1) { case _ -> total = 7; } write(total); }", [7])
      , ("{ switch (1) { case x -> switch (2) { case x -> write(x); } write(x); } }", [2, 1])
      , ("{ a = [1]; switch (a) { case whole @ [item] -> whole[0] = 9; } write(a[0]); }", [9])
      , ("{ switch (Pair(1, 2)) { case Other(a, b) -> write(0); | case Pair(a) -> write(0); | case [a, b] -> write(0); | case Pair(a, b) -> write(b); } }", [2])
      , ("{ switch ([1, 2]) { case [x] -> write(0); | case [x, y, z] -> write(0); | case #array -> write(1); } }", [1])
      , ("{ a = Loop(0); a[0] = a; switch (a) { case Loop(Loop(x)) -> write(x.length); } }", [1])
      , ("{ switch ([]) { case [] -> write(1); } }", [1])
      ]

sexpressionChecks :: Test
sexpressionChecks = TestList
  [ mkEq "constructor and list syntax lower to the requested AST" expected (parseOK source)
  , mkEq "constructor JSON matches the supplied schema"
      "{\"write\":{\"sexp\":\"Node\",\"args\":[{\"const\":1},{\"sexp\":\"Nil\",\"args\":[]}]}}"
      (programToJson (Program [Write node]))
  , mkEq "compiled constructors match the supplied machine representation"
      (M.MachineProgram
        [ M.PushConst 1, M.MakeSExpression "Nil" 0, M.MakeSExpression "Node" 2, M.StoreVar (M.Glob "x")
        , M.PushConst 1, M.PushConst 2, M.PushConst 3, M.MakeSExpression "nil" 0
        , M.MakeSExpression "cons" 2, M.MakeSExpression "cons" 2, M.MakeSExpression "cons" 2
        , M.StoreVar (M.Glob "xs"), M.PushConst 0, M.LoadVar (M.Glob "xs"), M.MakeSExpression "cons" 2
        , M.StoreVar (M.Glob "ys"), M.LoadVar (M.Glob "x"), M.WriteOutput, M.LoadVar (M.Glob "ys"), M.WriteOutput, M.End ])
      (compileProgram (parseOK source))
  , TestList [matching code result | (code, result) <-
      [ (source, ["Node(1, Nil)", "{0, 1, 2, 3}"])
      , ("{ write({}); write(Nil); write(Node()); }", ["{}", "Nil", "Node"])
      , ("{ write(1 : 2 : {}); write(1 + 2 : {}); }", ["{1, 2}", "{3}"])
      , ("{ write(Node({1, {2}}, [Nil, Leaf(3)], \"x\")); }",
         ["Node({1, {2}}, [Nil; Leaf(3)], x)"])
      , ("{ x = Node(1, Leaf(2)); write(x.length); write(x[1][0]); x[0] += 3; write(x); }",
         ["2", "2", "Node(4, Leaf(2))"])
      , ("{ xs = {1, 2}; write(xs[0]); write(xs[1]); write(xs.length); }", ["1", "{2}", "2"])
      , ("{ write(1 : 2); write('A'); }", ["cons(1, 2)", "65"])
      ]]
  , TestList [mkBool ("reject malformed constructor: " ++ code) (isLeft (parseProgram code))
      | code <- ["{ write(Node(1,)); }", "{ write({1,}); }", "{ write(1 :); }", "{ write(Node(,1)); }"]]
  , TestList [mkBool ("reject malformed SEXP JSON: " ++ json) (isLeft (parseMachine json))
      | json <- ["[{\"SEXP\":[\"X\",-1]}]", "[{\"SEXP\":[\"X\",1.0]}]",
                 "[{\"SEXP\":[1,0]}]", "[{\"SEXP\":[\"X\"]}]", "[{\"SEXP\":\"X\"}]"]]
  , TestList [mkBool ("reject malformed sexp AST: " ++ json) (isLeft (parseJsonProgram json))
      | json <- ["{\"write\":{\"sexp\":\"X\"}}", "{\"write\":{\"sexp\":1,\"args\":[]}}",
                 "{\"write\":{\"sexp\":\"X\",\"args\":1}}",
                 "{\"write\":{\"sexp\":\"X\",\"args\":[],\"extra\":0}}"]]
  , mkEq "SEXP arity underflow" (Left (MI.StackUnderflow 1))
      (MI.runMachineValues [] (M.MachineProgram [M.PushConst 1, M.MakeSExpression "X" 2]))
  , mkEq "negative SEXP arity rejected at runtime" (Left (MI.TypeError "S-expression arity must be nonnegative"))
      (MI.runMachineValues [] (M.MachineProgram [M.MakeSExpression "X" (-1)]))
  , mkEq "S-expression cycles fail safely" (Left CyclicOutput)
      (runProgramValues [] (parseOK "{ x = Node(0); x[0] = x; write(x); }"))
  , mkEq "compiled S-expression cycles fail safely" (Left MI.CyclicOutput)
      (MI.runMachineValues [] (compileProgram (parseOK "{ x = Node(0); x[0] = x; write(x); }")))
  , mkEq "shared list tails are not cycles" (Right ["Pair({1}, {1})"])
      (rendered (parseOK "{ xs = {1}; write(Pair(xs, xs)); }"))
  ]
  where
    node = SExpression "Node" [Const 1, SExpression "Nil" []]
    list = foldr (\item rest -> SExpression "cons" [Const item, rest]) (SExpression "nil" []) [1, 2, 3]
    source = "{ x = Node(1, Nil); xs = {1, 2, 3}; ys = 0 : xs; write(x); write(ys); }"
    expected = Program [Assign "x" node, Assign "xs" list,
      Assign "ys" (SExpression "cons" [Const 0, Var "xs"]), Write (Var "x"), Write (Var "ys")]
    rendered ast = map renderOutputValue <$> runProgramValues [] ast
    matching code result =
      let ast = parseOK code
          machine = compileProgram ast
      in TestList
        [ mkEq ("direct S-expression output: " ++ code) (Right result) (rendered ast)
        , mkEq ("compiled S-expression output: " ++ code) (Right result)
            (map renderOutputValue <$> MI.runMachineValues [] machine)
        , mkEq ("S-expression AST JSON semantics: " ++ code) (Right result)
            (parseJsonProgram (programToJson ast) >>= either (Left . show) Right . rendered)
        , mkEq ("S-expression machine JSON roundtrip: " ++ code) (Right machine)
            (parseMachine (machineToPrettyJson machine))
        ]

taggedExprChecks :: Test
taggedExprChecks = TestList
  [ mkEq "tagged expression: a plus one"
      (Right (9, [M.LoadVar (M.Glob "a"), M.PushConst 1, M.ApplyBinOp Add], 9))
      (runTagged "[2,\"+\",[1,\"a\"],[0,1]]" "[1,[\"a\",8],[0]]")
  , mkEq "tagged expression: direct and machine"
      (Right (19,
        [ M.LoadVar (M.Glob "a"), M.PushConst 5, M.ApplyBinOp Mul
        , M.PushConst 0, M.PushConst 1, M.ApplyBinOp Sub, M.ApplyBinOp Add
        ], 19))
      (runTagged
        "[2,\"+\",[2,\"*\",[1,\"a\"],[0,5]],[2,\"-\",[0,0],[0,1]]]"
        "[1,[\"a\",4],[0]]")
  , mkEq "tagged expression: subtraction order"
      (Right (-1, [M.PushConst 0, M.PushConst 1, M.ApplyBinOp Sub], -1))
      (runTagged "[2,\"-\",[0,0],[0,1]]" "[0]")
  , mkEq "tagged expression: first state binding wins"
      (Right (4, [M.LoadVar (M.Glob "a")], 4))
      (runTagged "[1,\"a\"]" "[1,[\"a\",4],[1,[\"a\",8],[0]]]")
  , mkBool "tagged expression: malformed tree rejected"
      (isLeft (runTagged "[2,\"+\",[0,1]]" "[0]"))
  , mkBool "tagged expression: undefined variable"
      (isLeft (runTagged "[1,\"missing\"]" "[0]"))
  , mkBool "tagged expression: division by zero"
      (isLeft (runTagged "[2,\"/\",[0,1],[0,0]]" "[0]"))
  , mkEq "tagged expression: machine rejects arrays"
      (Left "only integer expressions are supported")
      (evalCompiled [] (ArrayLiteral [Const 1]))
  ]

extendedCompilerChecks :: Test
extendedCompilerChecks = TestList
  [ TestList (map matching successful)
  , TestList (map matchingFailure failureCases)
  , mkEq "extended instruction names and stack order"
      (Right [OutputString "ZB", OutputNumber 2, OutputNumber 7])
      (parseMachine "[ {\"STRING\":\"AB\"}, {\"ST\":[\"Glob\",\"s\"]}, {\"LD\":[\"Glob\",\"s\"]}, {\"CONST\":0}, {\"CONST\":90}, \"SET\", {\"LD\":[\"Glob\",\"s\"]}, \"WRITE\", {\"LD\":[\"Glob\",\"s\"]}, \"LENGTH\", \"WRITE\", {\"CONST\":7}, {\"ARRAY\":1}, {\"CONST\":0}, \"ELEM\", \"WRITE\"]"
        >>= either (Left . show) Right . MI.runMachineInput [])
  , TestList [mkEq ("extended instruction underflow " ++ show instruction)
      (Left (MI.StackUnderflow 0)) (MI.runMachine [] (M.MachineProgram [instruction]))
      | instruction <- [M.MakeArray 1, M.LoadIndex, M.StoreIndex, M.ObjectLength]]
  , mkBool "negative ARRAY operand is rejected" (isLeft (parseMachine "[{\"ARRAY\":-1}]"))
  , mkEq "compiler temporaries do not overwrite JSON variables"
      (Right [OutputNumber 42, OutputArray [OutputNumber 3]])
      (MI.runMachineInput [] (compileProgram (Program
        [Assign "$object_0" (Const 42), Assign "a" (ArrayLiteral [Const 1]),
         SetIndexOp (Var "a") (Const 0) Add (Const 2), Write (Var "$object_0"), Write (Var "a")])))
  , TestList [mkBool ("invalid literal: " ++ source) (isLeft (parseProgram source))
      | source <- ["{ write([1,]); }", "{ write(\"bad\\q\"); }", "{ write(\"unterminated); }"]]
  ]
  where
    successful =
      [ ([], "{ write(\"hello\"); write(\"\"); write(\"Привет 😀\"); write(\"a\\n\\u0041\"); }")
      , ([], "{ a = [1, [2, \"text\"], []]; write(a); write(a[1][1].length); }")
      , ([], "{ a = [1]; b = a; b[0] += 2; write(a); a += [4]; write(a); write(b); }")
      , ([], "{ a = [\"AB\"]; b = a[0]; a[0][0] = 90; b[1] += 1; write(a); write(b); }")
      , ([], "{ length = [1, 2]; write(length.length); }")
      , ([], "{ i = 0; while (i < 2) { a = [0]; a[0] = i; write(a); i += 1; } }")
      , ([], "{ [1][0] += 2; (\"AB\")[0] = 90; write([[], [1]].length); }")
      , ([InputString "AB", InputArray [InputNumber 7, InputArray []]],
         "{ read(s); read(a); s[0] = 90; a[0] *= 2; write(s); write(a); write(s.length); }")
      ]
    failureCases =
      [ "{ write([][0]); }", "{ write([1][-1]); }", "{ write(1.length); }"
      , "{ write([1][\"x\"]); }", "{ a = \"A\"; a[0] = -1; }"
      , "{ a = \"A\"; a[0] = 55296; }", "{ a = [0]; a[0] = a; write(a); }"
      , "{ if ([]) skip; }", "{ write([1] - [2]); }"
      , "{ a = []; a[\"x\"] = missing; }"
      , "{ a = []; a[0] += missing; }", "{ write([missing, 1 / 0]); }"
      ]
    matching (values, source) =
      let ast = parseOK source
          machine = compileProgram ast
          expected = runProgramInput values ast
          normalized = either (Left . show) Right expected
      in TestList
        [ mkEq ("compiled parity: " ++ source) normalized
            (either (Left . show) Right (MI.runMachineInput values machine))
        , mkEq ("SAM roundtrip: " ++ source) (Right machine) (parseMachine (machineToJson machine))
        , mkEq ("AST JSON semantics: " ++ source) normalized
            (parseJsonProgram (programToPrettyJson ast) >>= either (Left . show) Right . runProgramInput values)
        ]
    matchingFailure source = mkEq ("compiled runtime error: " ++ source)
      (either (Left . show) (Right . show) (runProgramInput [] (parseOK source)))
      (either (Left . show) (Right . show) (MI.runMachineInput [] (compileProgram (parseOK source))))

-- Exercise the environment's binding and variable scope rules directly.
environmentChecks :: Test
environmentChecks = TestList
  [ mkEq "empty environment has no names" Nothing (Env.lookup "x" initial)
  , mkEq "global scope cannot be popped" Nothing (Env.popScope initial)
  , mkEq "define replaces a binding in the same scope" (Just 2)
      (Env.lookup "x" (Env.define "x" 2 global))
  , mkEq "lookup traverses several scopes" (Just 1)
      (Env.lookup "x" (Env.pushScope Env.BindingScope local))
  , mkEq "local definition shadows global" (Just 2) (Env.lookup "x" shadowed)
  , mkEq "popping restores outer binding" (Just (Just 1))
      (Env.lookup "x" <$> Env.popScope shadowed)
  , mkEq "local names disappear on pop" (Just Nothing)
      (Env.lookup "temporary" <$> Env.popScope (Env.define "temporary" 3 local))
  , mkEq "assignment updates nearest binding" (Just 4)
      (Env.lookup "x" (Env.assign "x" 4 shadowed))
  , mkEq "assignment to shadow leaves global intact" (Just (Just 1))
      (Env.lookup "x" <$> Env.popScope (Env.assign "x" 4 shadowed))
  , mkEq "assignment traverses scopes to existing global" (Just (Just 4))
      (Env.lookup "x" <$> Env.popScope (Env.assign "x" 4 local))
  , mkEq "new assignment passes through binding scopes to global" (Just (Just 5))
      (Env.lookup "new" <$> (Env.popScope (Env.assign "new" 5 nested) >>= Env.popScope))
  , mkEq "new assignment belongs to nearest variable scope" (Just (Just 6))
      (Env.lookup "new" <$> Env.popScope owned)
  , mkEq "variable scope names disappear when it is popped" (Just Nothing)
      (Env.lookup "new" <$> (Env.popScope owned >>= Env.popScope))
  , mkEq "existing globals remain writable through variable scopes" (Just (Just 7))
      (Env.lookup "x" <$> Env.popScope (Env.assign "x" 7 variable))
  , mkEq "missing lookup traverses scopes" Nothing (Env.lookup "missing" nested)
  , mkEq "AST blocks and branches still share global scope" (Right [3, 4])
      (runProgram [] blockProgram)
  , mkEq "compiled blocks and branches still share global scope" (Right [3, 4])
      (MI.runMachine [] (compileProgram blockProgram))
  ]
  where
    initial = Env.empty :: Env.Environment Int
    global = Env.define "x" 1 initial
    local = Env.pushScope Env.BindingScope global
    nested = Env.pushScope Env.BindingScope local
    shadowed = Env.define "x" 2 local
    variable = Env.pushScope Env.VariableScope global
    owned = Env.assign "new" 6 (Env.pushScope Env.BindingScope variable)
    blockProgram = Program
      [ Assign "x" (Const 1)
      , Block [Assign "x" (Const 3)]
      , If (Const 1) (Block [Assign "y" (Const 4)]) Nothing
      , Write (Var "x"), Write (Var "y")
      ]

-- Compare both successful values and the precise runtime error constructors.
patternParity :: [InputValue] -> Program -> Test
patternParity values ast =
  let machine = compileProgram ast
  in TestList
    [ mkEq ("pattern runtime parity: " ++ show ast)
        (either (Left . show) Right (runProgramInput values ast))
        (either (Left . show) Right (MI.runMachineInput values machine))
    , mkEq "compiled match has valid labels" (Right ()) (MI.validateMachine machine)
    , mkEq "compiled match compact SAM roundtrip" (Right machine) (parseMachine (machineToJson machine))
    , mkEq "compiled match pretty SAM roundtrip" (Right machine) (parseMachine (machineToPrettyJson machine))
    ]

compiledPatternChecks :: Test
compiledPatternChecks = TestList
  [ TestList [patternParity [] (parseOK source) | source <-
      [ "{ switch (1) { case 'a' -> skip; } }"
      , "{ switch (1 / 0) { case _ -> skip; } }"
      , "{ switch (missing) { case _ -> skip; } }"
      , "{ switch (1) { case x -> skip; } write(x); }"
      , "{ x = 9; switch (Pair(1, 2)) { case Pair(x, 'a') -> skip; | case Pair('a', x) -> skip; } }"
      , "{ x = 9; switch (1) { case x -> switch (2) { case y -> x += y; } write(x); } write(x); }"
      , "{ i = 0; while (i < 3) { switch (i) { case 'a' -> skip; | case x -> if (x < 2) write(x); else write(9); } i += 1; } }"
      , "{ i = 0; do { switch (i) { case x -> write(x); } i += 1; } while (i < 2); }"
      , "{ for (i = 0; i < 2; i += 1) switch (i) { case x -> if (x) write(x); } }"
      , "{ switch (Box([Leaf('z')])) { case Box([Leaf(x)]) -> switch (x) { case 'z' -> write(x); | case _ -> skip; } | case _ -> skip; } }"
      , "{ a = [0]; switch (a + []) { case x @ [y] -> x[0] = 7; write(x); } write(a); }"
      , "{ a = Node(0); a[0] = a; switch (a) { case Node(Node(x)) -> write(x); } }"
      , "{ s = \"abc\"; s[0] = 122; switch (s) { case \"abc\" -> write(0); | case \"zbc\" -> write(1); } }"
      ]]
  , patternParity [InputNumber 8] (parseOK
      "{ x = 7; switch (1) { case x -> read(x); write(x); } write(x); }")
  , patternParity [InputString "abc", InputArray [InputNumber 1]] (parseOK
      "{ read(s); read(a); switch (Pair(s, a)) { case Pair(\"abc\", [x]) -> write(x); } }")
  , patternParity [] (Program [Switch (Const 1) []])
  , patternParity [] (Program
      [ Assign "$match_0" (Const 91)
      , Switch (ArrayLiteral [Const 2])
          [(BindPattern "$binding_0_0_0" (ArrayPattern [BindPattern "$object_0" Wildcard]),
            Block [Write (Var "$object_0"), Write (Var "$binding_0_0_0")])]
      , Write (Var "$match_0") ])
  -- Bounded cross-product exercises specialization/default interactions,
  -- including broad type rows before and after structural rows.
  , TestList [patternParity [] (Program [Switch value
        [(p, Write (Const 1)), (q, Write (Const 2)), (Wildcard, Write (Const 3))]])
      | value <- values, p <- patterns, q <- patterns]
  , TestList [patternParity [] (Program [Switch (ArrayLiteral [value, Const n])
        [(ArrayPattern [TypePattern ArrayType, NumberPattern 0], Write (Const 1)),
         (ArrayPattern [ArrayPattern [Wildcard], NumberPattern 1], Write (Const 2)),
         (ArrayPattern [TypePattern IntType, NumberPattern 0], Write (Const 3)),
         (ArrayPattern [NumberPattern 0, Wildcard], Write (Const 4)),
         (ArrayPattern [Wildcard, TypePattern IntType], Write (Const 5))]])
      | value <- [ArrayLiteral [], ArrayLiteral [Const 0], Const 0, StringLiteral ""], n <- [0, 1]]
  , mkEq "common outer constructor test is shared" 1
      (length [() | M.MatchPattern (M.TagTest "Pair" 2) <- sharedCode])
  , mkEq "branch body is emitted once despite specialization" 1
      (length [() | M.PushConst 9876 <- sharedCode])
  , TestList [mkEq "predicate/stack operation underflow" (Left (MI.StackUnderflow 0))
        (MI.runMachine [] (M.MachineProgram [instruction]))
      | instruction <- [M.MatchPattern (M.TypeTest IntType), M.MatchPattern (M.TagTest "X" 0), M.DupTop, M.DropTop]]
  , mkEq "DUP preserves reference identity" (Right [OutputArray [OutputNumber 9]])
      (MI.runMachineInput [] (M.MachineProgram
        [M.PushConst 1, M.MakeArray 1, M.DupTop, M.PushConst 0, M.PushConst 9,
         M.StoreIndex, M.WriteOutput]))
  , mkEq "DUP and DROP preserve operand order" (Right [4, 8])
      (MI.runMachine [] (M.MachineProgram
        [M.PushConst 8, M.PushConst 4, M.DupTop, M.DropTop, M.WriteOutput, M.WriteOutput]))
  , mkEq "explicit machine match failure" (Left MI.NoMatchingPattern)
      (MI.runMachine [] (M.MachineProgram [M.MatchFail]))
  , mkEq "predicates reject incompatible values without errors" (Right [0, 0])
      (MI.runMachine [] (M.MachineProgram
        [ M.PushConst 0, M.MatchPattern (M.TagTest "X" 0), M.WriteOutput
        , M.PushConst 0, M.MatchPattern (M.TypeTest ArrayType), M.WriteOutput ]))
  , mkEq "string equality uses content" (Right [1, 0])
      (MI.runMachine [] (M.MachineProgram
        [ M.PushString "hello", M.PushString "hello", M.ApplyBinOp Eq, M.WriteOutput
        , M.PushString "hello", M.PushString "other", M.ApplyBinOp Eq, M.WriteOutput ]))
  , mkEq "all predicates serialize and parse" (Right predicateProgram)
      (parseMachine (machineToPrettyJson predicateProgram))
  , TestList [mkBool ("reject malformed predicate: " ++ source) (isLeft (parseMachine source))
      | source <- ["[{\"PATT\":\"unknown\"}]", "[{\"PATT\":1}]",
                   "[{\"PATT\":[\"Tag\",\"X\",-1]}]", "[{\"PATT\":[\"Tag\",\"X\",1.0]}]",
                   "[{\"PATT\":[\"Tag\",1,0]}]", "[{\"PATT\":[\"Tag\",\"X\"]}]",
                   "[{\"MF\":0}]", "[{\"DUP\":1}]", "[{\"DROP\":1}]"]]
  , TestList [mkBool ("reject replaced instruction: " ++ source) (isLeft (parseMachine source))
      | source <- ["[{\"ISTYPE\":\"int\"}]", "[{\"ISTAG\":[\"X\",0]}]",
                   "[{\"STREQ\":\"x\"}]", "[{\"BIND\":\"x\"}]",
                   "[\"ENDSCOPE\"]", "[\"MATCHFAIL\"]"]]

  ]
  where
    values = [Const 0, Const 1, StringLiteral "", StringLiteral "a",
              ArrayLiteral [], ArrayLiteral [Const 1],
              SExpression "Pair" [Const 0, Const 1], SExpression "Other" []]
    patterns = [Wildcard, NumberPattern 0, StringPattern "a", ArrayPattern [],
                ArrayPattern [NumberPattern 1],
                SExpressionPattern "Pair" [NumberPattern 0, Wildcard],
                SExpressionPattern "Pair" [Wildcard, NumberPattern 0],
                SExpressionPattern "Other" [],
                TypePattern IntType, TypePattern StringType,
                TypePattern ArrayType, TypePattern SExpressionType]
    M.MachineProgram sharedCode = compileProgram (Program
      [Switch (SExpression "Pair" [Const 0, Const 1])
        [(SExpressionPattern "Pair" [NumberPattern 0, NumberPattern 0], Write (Const 1)),
         (SExpressionPattern "Pair" [NumberPattern 0, NumberPattern 1], Write (Const 2)),
         (TypePattern SExpressionType, Write (Const 9876))]])
    predicateProgram = M.MachineProgram
      ([M.MatchPattern (M.TypeTest kind) | kind <- [IntType, ArrayType, StringType, SExpressionType]]
       ++ [M.MatchPattern (M.TagTest "X" 2), M.DupTop, M.DropTop, M.MatchFail])


machineScopeChecks :: Test
machineScopeChecks = TestList
  [ mkEq "scope markers preserve the value stack and explicit locations" (Right [2, 77, 10])
      (MI.runMachine [] (M.MachineProgram
        [ M.Begin 0 1, M.PushConst 10, M.StoreVar (M.Glob "x"), M.PushConst 77, M.PrepareScope
        , M.PushConst 2, M.StoreVar (M.Loc 0), M.EnterScope, M.LoadVar (M.Loc 0), M.WriteOutput
        , M.LeaveScope, M.WriteOutput, M.LoadVar (M.Glob "x"), M.WriteOutput ]))
  , mkEq "cannot leave the global environment" (Left (MI.TypeError "LEAVE requires an entered scope"))
      (MI.runMachine [] (M.MachineProgram [M.LeaveScope]))
  , mkEq "ST stack underflow during setup" (Left (MI.StackUnderflow 1))
      (MI.runMachine [] (M.MachineProgram [M.PrepareScope, M.StoreVar (M.Glob "x")]))
  , mkEq "scope instructions parse" (Right scopeProgram)
      (parseMachine "[\"SCOPE\",{\"CONST\":1},{\"ST\":[\"Glob\",\"x\"]},\"ENTER\",\"LEAVE\"]")
  , mkEq "scope instructions serialize" (Right scopeProgram)
      (parseMachine (machineToJson scopeProgram))
  , TestList [mkBool ("reject malformed scope instruction: " ++ source) (isLeft (parseMachine source))
      | source <- ["[{\"ENTER\":0}]", "[{\"SCOPE\":0}]", "[{\"LEAVE\":0}]"]]
  , TestList [mkBool ("reject invalid scope lifecycle: " ++ show code)
      (isLeft (MI.runMachine [] (M.MachineProgram code)))
      | code <- [[M.EnterScope], [M.PrepareScope, M.EnterScope, M.EnterScope],
                 [M.PrepareScope, M.LeaveScope], [M.PrepareScope, M.PrepareScope],
                 [M.PrepareScope], [M.PrepareScope, M.EnterScope]]]
  , TestList [patternParity [] (parseOK source) | source <-
      [ "{ x = 3; while (x) { switch (x) { case x -> x = 0; } x -= 1; } write(x); }"
      , "{ i = 0; x = 9; while (i < 3) { switch (i) { case x -> if (x < 2) skip; else if (x) x = 0; } write(x); i += 1; } }"
      , "{ x = 9; switch (1) { case x -> if (x) switch (2) { case x -> x = 3; } else skip; } write(x); }"
      , "{ switch (1) { case x -> if (x) switch (2) { case y -> z = x + y; } } write(z); }"
      , "{ switch (1) { case _ -> skip; } write(missing); }"
      ]]
  ]
  where
    scopeProgram = M.MachineProgram [M.PrepareScope, M.PushConst 1, M.StoreVar (M.Glob "x"), M.EnterScope, M.LeaveScope]
