{-# LANGUAGE OverloadedStrings #-}

module MachineParser
  ( parseMachine
  ) where

import AST (PatternType (..))
import Data.Aeson (Value (..), eitherDecodeStrictText)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Scientific (floatingOrInteger)
import qualified Data.Text as Text
import JsonValidation (validateJsonSyntax)
import Machine (Instruction (..), Location (..), MachineProgram (..), PatternTest (..))
import Operations (parseBinOpName)

parseMachine :: String -> Either String MachineProgram
parseMachine source = do
  let input = Text.pack source
  value <- eitherDecodeStrictText input
  validateJsonSyntax input
  case value of
    Array instructions -> MachineProgram <$> traverse parseAt (zip [0 :: Int ..] (toList instructions))
    _ -> Left "$: expected an array of instructions"

parseAt :: (Int, Value) -> Either String Instruction
parseAt (index, value) = case value of
  String "SCOPE" -> Right PrepareScope
  String "ENTER" -> Right EnterScope
  String "LEAVE" -> Right LeaveScope
  String "DUP" -> Right DupTop
  String "DROP" -> Right DropTop
  String "MF" -> Right MatchFail
  String "READ" -> Right ReadInput
  String "WRITE" -> Right WriteOutput
  String "ELEM" -> Right LoadIndex
  String "SET" -> Right StoreIndex
  String "LENGTH" -> Right ObjectLength
  String "END" -> Right End
  String name -> Left (path ++ ": unknown instruction " ++ show (Text.unpack name))
  Object fields -> case KeyMap.toList fields of
    [(key, operand)] -> parseObject (path ++ "." ++ Key.toString key) (Key.toString key) operand
    _ -> Left (path ++ ": expected exactly one instruction field")
  _ -> Left (path ++ ": expected an instruction")
  where
    path = "$[" ++ show index ++ "]"

parseObject :: String -> String -> Value -> Either String Instruction
parseObject path name operand = case name of
  "PATT" -> MatchPattern <$> parsePatternTest path operand
  "LD" -> LoadVar <$> parseLocation path operand
  "ST" -> StoreVar <$> parseLocation path operand
  "CALL" -> Call <$> stringAt path operand
  "BEGIN" -> case operand of
    Array values | [arguments, locals] <- toList values ->
      Begin <$> nonnegativeAt (path ++ "[0]") arguments <*> nonnegativeAt (path ++ "[1]") locals
    _ -> Left (path ++ ": expected [argumentCount, localCount]")
  "CONST" -> PushConst <$> intAt path operand
  "STRING" -> PushString <$> stringAt path operand
  "ARRAY" -> do
    count <- intAt path operand
    if count < 0 then Left (path ++ ": array size must be nonnegative") else Right (MakeArray count)
  "SEXP" -> case operand of
    Array values -> case toList values of
      [tag, arity] -> do
        constructor <- stringAt (path ++ "[0]") tag
        count <- intAt (path ++ "[1]") arity
        if count < 0 then Left (path ++ "[1]: S-expression arity must be nonnegative")
          else Right (MakeSExpression constructor count)
      _ -> Left (path ++ ": expected [name, arity]")
    _ -> Left (path ++ ": expected [name, arity]")
  "BINOP" -> do
    operator <- stringAt path operand
    case parseBinOpName operator of
      Just op -> Right (ApplyBinOp op)
      Nothing -> Left (path ++ ": unknown operator " ++ show operator)
  "LABEL" -> DefineLabel <$> stringAt path operand
  "JMP" -> Jump <$> stringAt path operand
  "JZ" -> JumpIfZero <$> stringAt path operand
  "JNZ" -> JumpIfNonZero <$> stringAt path operand
  _ -> Left (path ++ ": unknown instruction " ++ show name)

stringAt :: String -> Value -> Either String String
stringAt _ (String value) = Right (Text.unpack value)
stringAt path _ = Left (path ++ ": expected a string")

parseLocation :: String -> Value -> Either String Location
parseLocation path operand = case operand of
  Array values -> case toList values of
    [String "Glob", name] -> Glob <$> stringAt (path ++ "[1]") name
    [String "Loc", index] -> Loc <$> nonnegativeAt (path ++ "[1]") index
    [String "Arg", index] -> Arg <$> nonnegativeAt (path ++ "[1]") index
    _ -> invalid
  _ -> invalid
  where
    invalid = Left (path ++ ": expected [locationKind, operand]")

nonnegativeAt :: String -> Value -> Either String Int
nonnegativeAt path value = do
  n <- intAt path value
  if n < 0 then Left (path ++ ": expected a nonnegative integer") else Right n

intAt :: String -> Value -> Either String Int
intAt path (Number value) = case floatingOrInteger value :: Either Double Integer of
  Right integer
    | integer >= toInteger (minBound :: Int) && integer <= toInteger (maxBound :: Int) -> Right (fromInteger integer)
    | otherwise -> Left (path ++ ": integer is outside the supported Int range")
  Left _ -> Left (path ++ ": expected an integer")
intAt path _ = Left (path ++ ": expected an integer")

parsePatternTest :: String -> Value -> Either String PatternTest
parsePatternTest path operand = case operand of
  String "#int" -> Right (TypeTest IntType)
  String "#array" -> Right (TypeTest ArrayType)
  String "#string" -> Right (TypeTest StringType)
  String "#sexp" -> Right (TypeTest SExpressionType)
  Array values -> case toList values of
    [String "Tag", tag, arity] -> do
      name <- stringAt (path ++ "[1]") tag
      count <- intAt (path ++ "[2]") arity
      if count < 0 then Left (path ++ "[2]: tag arity must be nonnegative")
        else Right (TagTest name count)
    _ -> Left (path ++ ": expected [\"Tag\", name, arity]")
  _ -> Left (path ++ ": expected #int, #array, #string, #sexp, or [\"Tag\", name, arity]")
