module Parser
  ( ParseError
  , parseProgram
  , parseInterpreterProgram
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

data Dialect = Legacy | Scoped
  deriving (Eq)

parseProgram :: String -> Either ParseError Program
parseProgram = parseWith (Program <$> braces (some (stmtP Legacy)))

parseInterpreterProgram :: String -> Either ParseError Program
parseInterpreterProgram = parseWith (Program . pure . ScopedBlock <$> scopeP)

parseWith :: Parser Program -> String -> Either ParseError Program
parseWith program source = case parse (spaces *> program <* eof) "<input>" source of
  Left err -> Left (errorBundlePretty err)
  Right result -> Right result

scopeP :: Parser Scope
scopeP = braces (Scope <$> many (declarationP <* symbol ";") <*> some (stmtP Scoped))

declarationP :: Parser Decl
declarationP = (keyword "var" *> (VarDecl <$> (variableP `sepBy1` symbol ",")))
  <|> (keyword "fun" *> (FunDecl <$> name <*> parenthesized (name `sepBy` symbol ",") <*> scopeP))
  where
    name = identifier Scoped
    variableP = (,) <$> name <*> optional (symbol "=" *> exprP Scoped)

stmtP :: Dialect -> Parser Stmt
stmtP dialect = blockP dialect <|> readP dialect <|> writeP dialect <|> ifP dialect
    <|> whileP dialect <|> doWhileP dialect <|> forP dialect <|> switchP dialect
    <|> skipP <|> returnP <|> assignmentP dialect
  where
    returnP
      | dialect == Scoped = keyword "return" *> (Return <$> optional (exprP Scoped))
          <* optional (symbol ";" <|> symbol ":")
      | otherwise = empty

switchP :: Dialect -> Parser Stmt
switchP dialect = do
  keyword "switch"
  scrutinee <- parenthesized (exprP dialect)
  branches <- between (symbol "{") (symbol "}") $ do
    first <- branchP
    rest <- many (symbol "|" *> branchP)
    pure (first : rest)
  optionalSemicolon
  pure (Switch scrutinee branches)
  where
    branchP = do
      keyword "case"
      patternValue <- patternP dialect
      symbol "->"
      body <- some (stmtP dialect)
      pure (patternValue, Block body)

patternP :: Dialect -> Parser Pattern
patternP dialect = do
  first <- patternPrimaryP dialect
  rest <- optional (symbol ":" *> (patternP dialect))
  pure (maybe first (\tailPattern -> SExpressionPattern "cons" [first, tailPattern]) rest)

patternPrimaryP :: Dialect -> Parser Pattern
patternPrimaryP dialect = Wildcard <$ symbol "_"
  <|> StringPattern <$> stringLiteralP
  <|> NumberPattern . ord <$> lexeme (between (char '\'') (char '\'') L.charLiteral)
  <|> (do name <- identifier dialect
          nested <- optional (symbol "@" *> (patternP dialect))
          pure (BindPattern name (fromMaybe Wildcard nested)))
  <|> ArrayPattern <$> between (symbol "[") (symbol "]") ((patternP dialect) `sepBy` symbol ",")
  <|> foldr (\item rest -> SExpressionPattern "cons" [item, rest]) (SExpressionPattern "nil" [])
        <$> between (symbol "{") (symbol "}") ((patternP dialect) `sepBy` symbol ",")
  <|> (do name <- lexeme ((:) <$> satisfy isAsciiUpper <*> many (satisfy identifierContinue))
          arguments <- optional (parenthesized ((patternP dialect) `sepBy` symbol ","))
          pure (SExpressionPattern name (fromMaybe [] arguments)))
  <|> (symbol "#" *> (TypePattern <$> typeP))
  <|> parenthesized (patternP dialect)
  where
    typeP = ArrayType <$ keyword "array" <|> IntType <$ keyword "int"
      <|> StringType <$ keyword "string" <|> SExpressionType <$ keyword "sexp"

blockP :: Dialect -> Parser Stmt
blockP Scoped = ScopedBlock <$> scopeP
blockP Legacy = Block <$> braces (many (stmtP Legacy))

readP :: Dialect -> Parser Stmt
readP dialect = do
  keyword "read"
  name <- parenthesized (identifier dialect)
  optionalSemicolon
  pure (ReadVar name)

writeP :: Dialect -> Parser Stmt
writeP dialect = do
  keyword "write"
  value <- parenthesized (exprP dialect)
  optionalSemicolon
  pure (Write value)

ifP :: Dialect -> Parser Stmt
ifP dialect = do
  keyword "if"
  condition <- parenthesized (exprP dialect)
  thenBranch <- stmtP dialect
  elseBranch <- optional (elsePartP dialect)
  pure (If condition thenBranch elseBranch)

elsePartP :: Dialect -> Parser Stmt
elsePartP dialect = (keyword "else" *> (stmtP dialect)) <|> do
  keyword "elif"
  condition <- parenthesized (exprP dialect)
  thenBranch <- stmtP dialect
  rest <- optional (elsePartP dialect)
  pure (If condition thenBranch rest)

whileP :: Dialect -> Parser Stmt
whileP dialect = do
  keyword "while"
  condition <- parenthesized (exprP dialect)
  While condition <$> (stmtP dialect)

doWhileP :: Dialect -> Parser Stmt
doWhileP dialect = do
  keyword "do"
  body <- stmtP dialect
  keyword "while"
  condition <- parenthesized (exprP dialect)
  optionalSemicolon
  pure (DoWhile body condition)

forP :: Dialect -> Parser Stmt
forP dialect = do
  keyword "for"
  symbol "("
  initial <- assignmentCore dialect
  symbol ";"
  condition <- exprP dialect
  symbol ";"
  step <- assignmentCore dialect
  symbol ")"
  For initial condition step <$> (stmtP dialect)

assignmentP :: Dialect -> Parser Stmt
assignmentP dialect = assignmentCore dialect <* optionalSemicolon

assignmentCore :: Dialect -> Parser Stmt
assignmentCore dialect = do
  target <- primaryP dialect
  case target of
    Call name arguments -> pure (CallStmt name arguments)
    Var name -> assignmentTo (Assign name) (AssignOp name)
    Index object index -> assignmentTo (SetIndex object index) (SetIndexOp object index)
    _ -> fail "statement requires a function call, a variable, or an indexed element"
  where
    assignmentTo assign assignOp = do
      operation <- assignmentOperator
      maybe assign assignOp operation <$> exprP dialect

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

exprP :: Dialect -> Parser Expr
exprP dialect = orP dialect

orP :: Dialect -> Parser Expr
orP dialect = chainLeft (andP dialect) (Bin Or <$ symbol "!!")

andP :: Dialect -> Parser Expr
andP dialect = chainLeft (comparisonP dialect) (Bin And <$ symbol "&&")

comparisonP :: Dialect -> Parser Expr
comparisonP dialect = chainLeft (consP dialect) (Bin <$> comparisonOperator)

-- Cons binds less tightly than arithmetic and associates to the right.
consP :: Dialect -> Parser Expr
consP dialect = do
  first <- additiveP dialect
  let tailP = symbol ":" *> consP dialect
  -- In a return statement, a colon without a right operand ends the return.
  rest <- optional (if dialect == Scoped then try tailP else tailP)
  pure (maybe first (\tailExpr -> SExpression "cons" [first, tailExpr]) rest)

comparisonOperator :: Parser BinOp
comparisonOperator = Eq <$ symbol "==" <|> Neq <$ symbol "!="
  <|> Le <$ symbol "<=" <|> Ge <$ symbol ">="
  <|> Lt <$ symbol "<" <|> Gt <$ symbol ">"

additiveP :: Dialect -> Parser Expr
additiveP dialect = chainLeft (multiplicativeP dialect)
  (Bin Add <$ symbol "+" <|> Bin Sub <$ symbol "-")

multiplicativeP :: Dialect -> Parser Expr
multiplicativeP dialect = chainLeft (primaryP dialect)
  (Bin Mul <$ symbol "*" <|> Bin Div <$ symbol "/" <|> Bin Mod <$ symbol "%")

chainLeft :: Parser a -> Parser (a -> a -> a) -> Parser a
chainLeft operand operator = do
  first <- operand
  rest <- many ((,) <$> operator <*> operand)
  pure (foldl (\left (combine, right) -> combine left right) first rest)

primaryP :: Dialect -> Parser Expr
primaryP dialect = atomP dialect >>= postfix
  where
    postfix value =
      (do index <- between (symbol "[") (symbol "]") (exprP dialect)
          postfix (Index value index))
      <|> (symbol "." *> keyword "length" *> postfix (Length value))
      <|> pure value

atomP :: Dialect -> Parser Expr
atomP dialect = Const <$> integer <|> StringLiteral <$> stringLiteralP
  <|> Const . ord <$> lexeme (between (char '\'') (char '\'') L.charLiteral)
  <|> constructorP dialect
  <|> ArrayLiteral <$> between (symbol "[") (symbol "]") ((exprP dialect) `sepBy` symbol ",")
  <|> foldr (\item rest -> SExpression "cons" [item, rest]) (SExpression "nil" []) <$> between (symbol "{") (symbol "}") ((exprP dialect) `sepBy` symbol ",")
  <|> namedAtom <|> parenthesized (exprP dialect)
  where
    namedAtom = do
      name <- identifier dialect
      arguments <- if dialect == Scoped
        then optional (parenthesized (exprP dialect `sepBy` symbol ","))
        else pure Nothing
      pure (maybe (Var name) (Call name) arguments)

constructorP :: Dialect -> Parser Expr
constructorP dialect = do
  name <- lexeme ((:) <$> satisfy isAsciiUpper <*> many (satisfy identifierContinue))
  arguments <- optional (parenthesized ((exprP dialect) `sepBy` symbol ","))
  pure (SExpression name (fromMaybe [] arguments))

stringLiteralP :: Parser String
stringLiteralP = lexeme $ do
  (source, _) <- match (between (char '"') (char '"') (many stringChar))
  either fail pure (eitherDecodeStrictText (Text.pack source))
  where
    stringChar = satisfy (\c -> c /= '"' && c /= '\\' && c >= ' ')
      <|> (char '\\' *> anySingle)

identifier :: Dialect -> Parser String
identifier dialect = lexeme $ try $ do
  first <- satisfy isAsciiLower
  rest <- many (satisfy identifierContinue)
  let name = first : rest
  if name `elem` reservedWords || (dialect == Scoped && name `elem` ["var", "fun", "return"])
    then empty
    else pure name

reservedWords :: [String]
reservedWords = ["read", "write", "if", "else", "elif", "while", "do", "for", "skip", "switch", "case"]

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
