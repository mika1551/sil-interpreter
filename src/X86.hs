module X86 (machineToX86, machineToAllocation) where

import Interference (analyzeIR, functionName)
import X86.Frame (assignHomes, Home(..))
import Data.Char (toLower)
import X86.Emit (function)
import qualified Data.ByteString as Bytes
import Data.List (nub)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Encoding
import Machine (Instruction (..), Location (..), MachineProgram (..), PatternTest (..))
import RegisterIR

machineToX86 :: MachineProgram -> Either String String
machineToX86 program@(MachineProgram instructions) = do
  functions <- machineToIR program >>= analyzeIR
  let names = nub [name | instruction <- instructions, name <- locationName instruction]
      strings = nub [value | instruction <- instructions, value <- stringValue instruction]
      table xs = Map.fromList (zip xs [0..])
      labels = table [name | DefineLabel name <- instructions]
      literals = table strings
      variables = table names
      global name = ".L_sil_global_" ++ show (variables Map.! name :: Int)
      globals = if null names then [] else [".bss", ".p2align 3"] ++
        concat [[global name ++ ":", "    .zero 8"] | name <- names]
      generate = function global (jumpLabel labels) (stringLabel . (literals Map.!))
      dataCode = if null strings then [] else
        [".section .rodata"] ++ concatMap (renderString literals) strings
  code <- concat <$> traverse generate functions
  pure (unlines ([".text", ".globl main"] ++ code ++ globals ++ dataCode ++ [".section .note.GNU-stack,\"\",@progbits"]))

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


machineToAllocation :: MachineProgram -> Either String String
machineToAllocation program = do
  functions <- machineToIR program >>= analyzeIR
  pure (unlines (concatMap report functions))
  where
    report analysis = maybe "main" ("function " ++) (functionName analysis) :
      ["  v" ++ show n ++ " -> " ++ location h | (V n,h) <- Map.toAscList (assignHomes analysis)]
    location (Physical r) = "%" ++ map toLower (show r)
    location (StackSlot i) = "spill[" ++ show i ++ "]"
