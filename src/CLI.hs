module CLI
  ( Command (..)
  , JsonFormat (..)
  , helpText
  , parseCommand
  ) where

import Data.List (intercalate)
import Input (InputValue (..), parseInputValues)

data Command
  = Run FilePath [Int]
  | RunValues FilePath [InputValue]
  | RunMachine FilePath [Int]
  | RunMachineValues FilePath [InputValue]
  | Ast FilePath JsonFormat
  | Compile FilePath (Maybe FilePath)
  | CompileIR FilePath (Maybe FilePath)
  | CompileAsm FilePath (Maybe FilePath)
  | CompileStackDepth FilePath (Maybe FilePath)
  | Check FilePath
  | Help
  | Version
  deriving (Eq, Show)

data JsonFormat = Compact | Pretty
  deriving (Eq, Show)

parseCommand :: [String] -> Either String Command
parseCommand arguments = case arguments of
  [] -> Right Help
  ["help"] -> Right Help
  ["--help"] -> Right Help
  ["-h"] -> Right Help
  ["--version"] -> Right Version
  "run" : rest -> parseRun rest
  "ast" : rest -> parseAst rest
  "compile" : rest -> parseCompile rest
  "compile-asm" : rest -> parseCompileAsm rest
  ["check", sourceFile] -> Right (Check sourceFile)
  "check" : _ -> Left "usage: sil-interpreter check <file>"
  command : _ -> Left ("unknown command '" ++ command ++ "'")

parseRun :: [String] -> Either String Command
parseRun arguments = case arguments of
  [] -> Left "usage: sil-interpreter run <file> [--machine] [--input <values...>]"
  sourceFile : options -> do
    let machineFlags = length (filter (== "--machine") options)
    if machineFlags > 1 then Left "--machine may only be specified once" else do
      values <- parseRunOptions (filter (/= "--machine") options)
      case traverse integerInput values of
        Just integers -> Right (if machineFlags == 1 then RunMachine sourceFile integers else Run sourceFile integers)
        Nothing | machineFlags == 1 -> Right (RunMachineValues sourceFile values)
                | otherwise -> Right (RunValues sourceFile values)
  where
    integerInput (InputNumber number) = Just number
    integerInput (InputString _) = Nothing
    integerInput (InputArray _) = Nothing

parseRunOptions :: [String] -> Either String [InputValue]
parseRunOptions options = case options of
  [] -> Right []
  "--input" : values -> parseInputValues values
  "-i" : values -> parseInputValues values
  option : values | "--input=" `prefixOf` option ->
    parseInputValues (drop (length "--input=") option : values)
  option : _ -> Left ("unknown run option '" ++ option ++ "'")

parseAst :: [String] -> Either String Command
parseAst arguments = case arguments of
  [sourceFile] -> Right (Ast sourceFile Compact)
  [sourceFile, "--pretty"] -> Right (Ast sourceFile Pretty)
  [] -> Left "usage: sil-interpreter ast <file> [--pretty]"
  _ : option : _ -> Left ("unknown ast option '" ++ option ++ "'")

parseCompile :: [String] -> Either String Command
parseCompile arguments = case arguments of
  sourceFile : options -> go Nothing False options
    where
      go output depth [] = Right ((if depth then CompileStackDepth else Compile) sourceFile output)
      go output False ("--stack-depth" : rest) = go output True rest
      go Nothing depth (option : path : rest)
        | option == "-o" || option == "--output" = go (Just path) depth rest
      go _ _ _ = Left usage
  [] -> Left usage
  where
    usage = "usage: sil-interpreter compile <file.sil|file.json> [--stack-depth] [-o <file>]"

parseCompileAsm :: [String] -> Either String Command
parseCompileAsm arguments = case arguments of
  sourceFile : options -> go CompileAsm Nothing options
    where
      go mode output [] = Right (mode sourceFile output)
      go _ output ("--ir" : rest) | "--ir" `notElem` rest = go CompileIR output rest
      go mode Nothing (flag : path : rest)
        | flag `elem` ["-o", "--output"] = go mode (Just path) rest
      go _ _ _ = Left usage
  [] -> Left usage
  where
    usage = "usage: sil-interpreter compile-asm <file.sil|file.json|file.sam> [--ir] [-o <file>]"

prefixOf :: String -> String -> Bool
prefixOf prefix value = take (length prefix) value == prefix

helpText :: String
helpText = intercalate "\n"
  [ "SIL interpreter"
  , ""
  , "Usage:"
  , "  sil-interpreter run <file> [--machine] [--input <values...>]"
  , "  sil-interpreter ast <file> [--pretty]"
  , "  sil-interpreter compile <file.sil|file.json> [--stack-depth] [-o <file>]"
  , "  sil-interpreter compile-asm <file.sil|file.json|file.sam> [--ir] [-o <file>]"
  , "  sil-interpreter check <file>"
  , "  sil-interpreter --help"
  , "  sil-interpreter --version"
  , ""
  , "Commands:"
  , "  run    Execute a .sil, .json, or .sam program and print its output."
  , "  ast    Print a .sil or .json program as JSON."
  , "  compile  Translate a .sil or .json program to .sam instructions."
  , "  compile-asm  Translate supported machine instructions to x86-64 macOS assembly."
  , "  check  Validate a .sil, .json, or .sam program."
  , ""
  , "Options:"
  , "  -i, --input <values>  Integers, JSON strings, or arrays consumed by read."
  , "                       Quote strings, e.g. --input '\"hello world\"'."
  , "                       Quote arrays, e.g. --input '[1, [2, 3]]' 4."
  , "      --machine         Compile .sil or .json and run it on the machine."
  , "      --pretty          Pretty-print JSON produced by ast."
  , "      --ir              Emit virtual register IR with compile-asm."
  , "      --stack-depth     Compile to a text listing with stack depths."
  , "  -h, --help            Show this help."
  , "      --version         Show the version."
  ]
