module Parser
  ( ParseError
  , parseProgram
  ) where

import AST
import Control.Applicative (empty, optional, (<|>))
import Control.Monad (void)
import Data.Aeson (eitherDecodeStrictText)
import qualified Data.Text as Text
import Data.Char (isAsciiLower, isAsciiUpper, isDigit, ord)
import Data.Void (Void)
import Text.Megaparsec (Parsec, anySingle, match, sepBy, sepBy1, between, eof, errorBundlePretty, many, notFollowedBy, parse, satisfy, some, try)
import Text.Megaparsec.Char (char, space1, string)
import qualified Text.Megaparsec.Char.Lexer as L
import Data.Maybe (fromMaybe)

type ParseError = String
type Parser = Parsec Void String

parseProgram :: String -> Either ParseError Program
parseProgram = parseWith (Program . pure . ScopedBlock <$> scopeP)

parseWith :: Parser Program -> String -> Either ParseError Program
parseWith program source = case parse (spaces *> program <* eof) "<input>" source of
  Left err -> Left (errorBundlePretty err)
  Right result -> Right result

scopeP :: Parser Scope
scopeP = braces (Scope <$> many (declarationP <* symbol ";") <*> some stmtP)

declarationP :: Parser Decl
declarationP = (keyword "var" *> (VarDecl <$> (variableP `sepBy1` symbol ",")))
  <|> (keyword "fun" *> (FunDecl <$> name <*> parenthesized (name `sepBy` symbol ",") <*> scopeP))
  where
    name = identifier
    variableP = (,) <$> name <*> optional (symbol "=" *> exprP)

stmtP :: Parser Stmt
stmtP = blockP <|> readP <|> writeP <|> ifP
    <|> whileP <|> doWhileP <|> forP <|> switchP
    <|> skipP <|> returnP <|> assignmentP
  where
    returnP = keyword "return" *> (Return <$> optional exprP)
      <* optional (symbol ";" <|> symbol ":")

switchP :: Parser Stmt
switchP = do
  keyword "switch"
  scrutinee <- parenthesized exprP
  branches <- between (symbol "{") (symbol "}") $ do
    first <- branchP
    rest <- many (symbol "|" *> branchP)
    pure (first : rest)
  optionalSemicolon
  pure (Switch scrutinee branches)
  where
    branchP = do
      keyword "case"
      patternValue <- patternP
      symbol "->"
      body <- some stmtP
      pure (patternValue, Block body)

patternP :: Parser Pattern
patternP = do
  first <- patternPrimaryP
  rest <- optional (symbol ":" *> patternP)
  pure (maybe first (\tailPattern -> SExpressionPattern "cons" [first, tailPattern]) rest)

patternPrimaryP :: Parser Pattern
patternPrimaryP = Wildcard <$ symbol "_"
  <|> StringPattern <$> stringLiteralP
  <|> NumberPattern . ord <$> lexeme (between (char '\'') (char '\'') L.charLiteral)
  <|> (do name <- identifier
          nested <- optional (symbol "@" *> patternP)
          pure (BindPattern name (fromMaybe Wildcard nested)))
  <|> ArrayPattern <$> between (symbol "[") (symbol "]") (patternP `sepBy` symbol ",")
  <|> foldr (\item rest -> SExpressionPattern "cons" [item, rest]) (SExpressionPattern "nil" [])
        <$> between (symbol "{") (symbol "}") (patternP `sepBy` symbol ",")
  <|> (do name <- lexeme ((:) <$> satisfy isAsciiUpper <*> many (satisfy identifierContinue))
          arguments <- optional (parenthesized (patternP `sepBy` symbol ","))
          pure (SExpressionPattern name (fromMaybe [] arguments)))
  <|> (symbol "#" *> (TypePattern <$> typeP))
  <|> parenthesized patternP
  where
    typeP = ArrayType <$ keyword "array" <|> IntType <$ keyword "int"
      <|> StringType <$ keyword "string" <|> SExpressionType <$ keyword "sexp"

blockP :: Parser Stmt
blockP = ScopedBlock <$> scopeP

readP :: Parser Stmt
readP = do
  keyword "read"
  name <- parenthesized identifier
  optionalSemicolon
  pure (ReadVar name)

writeP :: Parser Stmt
writeP = do
  keyword "write"
  value <- parenthesized exprP
  optionalSemicolon
  pure (Write value)

ifP :: Parser Stmt
ifP = do
  keyword "if"
  condition <- parenthesized exprP
  thenBranch <- stmtP
  elseBranch <- optional elsePartP
  pure (If condition thenBranch elseBranch)

elsePartP :: Parser Stmt
elsePartP = (keyword "else" *> stmtP) <|> do
  keyword "elif"
  condition <- parenthesized exprP
  thenBranch <- stmtP
  rest <- optional elsePartP
  pure (If condition thenBranch rest)

whileP :: Parser Stmt
whileP = do
  keyword "while"
  condition <- parenthesized exprP
  While condition <$> stmtP

doWhileP :: Parser Stmt
doWhileP = do
  keyword "do"
  body <- stmtP
  keyword "while"
  condition <- parenthesized exprP
  optionalSemicolon
  pure (DoWhile body condition)

forP :: Parser Stmt
forP = do
  keyword "for"
  symbol "("
  initial <- assignmentCore
  symbol ";"
  condition <- exprP
  symbol ";"
  step <- assignmentCore
  symbol ")"
  For initial condition step <$> stmtP

assignmentP :: Parser Stmt
assignmentP = assignmentCore <* optionalSemicolon

assignmentCore :: Parser Stmt
assignmentCore = do
  target <- primaryP
  case target of
    Call name arguments -> pure (CallStmt name arguments)
    Var name -> assignmentTo (Assign name) (AssignOp name)
    Index object index -> assignmentTo (SetIndex object index) (SetIndexOp object index)
    _ -> fail "statement requires a function call, a variable, or an indexed element"
  where
    assignmentTo assign assignOp = do
      operation <- assignmentOperator
      maybe assign assignOp operation <$> exprP

assignmentOperator :: Parser (Maybe BinOp)
assignmentOperator = (Nothing <$ symbol "=")
  <|> (Just Add <$ symbol "+=") <|> (Just Sub <$ symbol "-=")
  <|> (Just Mul <$ symbol "*=") <|> (Just Div <$ symbol "/=")
  <|> (Just Mod <$ symbol "%=")

skipP :: Parser Stmt
skipP = Skip <$ (keyword "skip" *> optionalSemicolon)

optionalSemicolon :: Parser ()
optionalSemicolon = void (optional (symbol ";"))

parenthesized :: Parser a -> Parser a
parenthesized = between (symbol "(") (symbol ")")

braces :: Parser a -> Parser a
braces = between (symbol "{") (symbol "}")

exprP :: Parser Expr
exprP = orP

orP :: Parser Expr
orP = chainLeft andP (Bin Or <$ symbol "!!")

andP :: Parser Expr
andP = chainLeft comparisonP (Bin And <$ symbol "&&")

comparisonP :: Parser Expr
comparisonP = chainLeft consP (Bin <$> comparisonOperator)

-- Cons binds less tightly than arithmetic and associates to the right.
consP :: Parser Expr
consP = do
  first <- additiveP
  -- In a return statement, a colon without a right operand ends the return.
  rest <- optional (try (symbol ":" *> consP))
  pure (maybe first (\tailExpr -> SExpression "cons" [first, tailExpr]) rest)

comparisonOperator :: Parser BinOp
comparisonOperator = Eq <$ symbol "==" <|> Neq <$ symbol "!="
  <|> Le <$ symbol "<=" <|> Ge <$ symbol ">="
  <|> Lt <$ symbol "<" <|> Gt <$ symbol ">"

additiveP :: Parser Expr
additiveP = chainLeft multiplicativeP
  (Bin Add <$ symbol "+" <|> Bin Sub <$ symbol "-")

multiplicativeP :: Parser Expr
multiplicativeP = chainLeft primaryP
  (Bin Mul <$ symbol "*" <|> Bin Div <$ symbol "/" <|> Bin Mod <$ symbol "%")

chainLeft :: Parser a -> Parser (a -> a -> a) -> Parser a
chainLeft operand operator = do
  first <- operand
  rest <- many ((,) <$> operator <*> operand)
  pure (foldl (\left (combine, right) -> combine left right) first rest)

primaryP :: Parser Expr
primaryP = atomP >>= postfix
  where
    postfix value =
      (do index <- between (symbol "[") (symbol "]") exprP
          postfix (Index value index))
      <|> (symbol "." *> keyword "length" *> postfix (Length value))
      <|> pure value

atomP :: Parser Expr
atomP = Const <$> integer <|> StringLiteral <$> stringLiteralP
  <|> Const . ord <$> lexeme (between (char '\'') (char '\'') L.charLiteral)
  <|> constructorP
  <|> ArrayLiteral <$> between (symbol "[") (symbol "]") (exprP `sepBy` symbol ",")
  <|> foldr (\item rest -> SExpression "cons" [item, rest]) (SExpression "nil" []) <$> between (symbol "{") (symbol "}") (exprP `sepBy` symbol ",")
  <|> namedAtom <|> parenthesized exprP
  where
    namedAtom = do
      name <- identifier
      arguments <- optional (parenthesized (exprP `sepBy` symbol ","))
      pure (maybe (Var name) (Call name) arguments)

constructorP :: Parser Expr
constructorP = do
  name <- lexeme ((:) <$> satisfy isAsciiUpper <*> many (satisfy identifierContinue))
  arguments <- optional (parenthesized (exprP `sepBy` symbol ","))
  pure (SExpression name (fromMaybe [] arguments))

stringLiteralP :: Parser String
stringLiteralP = lexeme $ do
  (source, _) <- match (between (char '"') (char '"') (many stringChar))
  either fail pure (eitherDecodeStrictText (Text.pack source))
  where
    stringChar = satisfy (\c -> c /= '"' && c /= '\\' && c >= ' ')
      <|> (char '\\' *> anySingle)

identifier :: Parser String
identifier = lexeme $ try $ do
  first <- satisfy isAsciiLower
  rest <- many (satisfy identifierContinue)
  let name = first : rest
  if name `elem` reservedWords
    then empty
    else pure name

reservedWords :: [String]
reservedWords = ["read", "write", "if", "else", "elif", "while", "do", "for", "skip", "switch", "case", "var", "fun", "return"]

identifierContinue :: Char -> Bool
identifierContinue c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '\''

integer :: Parser Int
integer = lexeme $ do
  sign <- optional (char '-')
  digits <- some (satisfy isDigit)
  pure $ case sign of
    Nothing -> read digits
    Just _ -> negate (read digits)

keyword :: String -> Parser ()
keyword name = void (lexeme (try (string name *> notFollowedBy (satisfy identifierContinue))))

symbol :: String -> Parser ()
symbol value = void (lexeme (string value))

lexeme :: Parser a -> Parser a
lexeme = L.lexeme spaces

spaces :: Parser ()
spaces = L.space space1 (L.skipLineComment "--") (L.skipBlockComment "(*" "*)")
