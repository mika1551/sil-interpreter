module Interpreter
  ( Runtime (..)
  , Value (..)
  , HeapObject (..)
  , OutputValue (..)
  , StateError (..)
  , allocateInputs
  , allocate
  , lookupObject
  , expectNumber
  , readIndex
  , writeIndex
  , apply
  , resolveOutput
  , renderOutputValue
  , runProgram
  , runProgramValues
  , runProgramInput
  ) where

import AST
import qualified Environment as Env
import Control.Monad (foldM)
import Data.Char (chr, ord)
import qualified Data.IntMap.Strict as IntMap
import Data.List (intercalate)
import Input (InputValue (..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Operations

data Value
  = Number Int
  | Ref Int
  deriving (Eq, Show)

data HeapObject
  = ArrayObject [Value]
  | StringObject String
  | SExpressionObject String [Value]
  deriving (Eq, Show)

data OutputValue
  = OutputNumber Int
  | OutputString String
  | OutputArray [OutputValue]
  | OutputSExpression String [OutputValue]
  deriving (Eq, Show)

renderOutputValue :: OutputValue -> String
renderOutputValue value = case listElements value of
  Just elements -> "{" ++ intercalate ", " (map renderOutputValue elements) ++ "}"
  Nothing -> case value of
    OutputNumber n -> show n
    OutputString text -> text
    OutputArray values -> "[" ++ intercalate "; " (map renderOutputValue values) ++ "]"
    OutputSExpression name [] -> name
    OutputSExpression name values -> name ++ "(" ++ intercalate ", " (map renderOutputValue values) ++ ")"
  where
    listElements (OutputSExpression "nil" []) = Just []
    listElements (OutputSExpression "cons" [item, rest]) = (item :) <$> listElements rest
    listElements _ = Nothing

data Runtime = Runtime
  { variables :: Env.Environment Value
  , input :: [Value]
  , output :: [Value]
  , heap :: Map.Map Int HeapObject
  , nextAddress :: Int
  } deriving (Eq, Show)

data StateError
  = UndefinedVariable String
  | UninitializedVariable String
  | DuplicateBinding String
  | ExpectedVariable String
  | ExpectedFunction String
  | UndefinedFunction String
  | WrongArity String Int Int
  | MissingReturnValue String
  | ReturnOutsideFunction
  | InputExhausted
  | DivisionByZero
  | TypeError String
  | IndexOutOfBounds Int Int
  | InvalidCharacter Int
  | CyclicOutput
  | NoMatchingPattern
  deriving (Eq, Show)

runProgram :: [Int] -> Program -> Either StateError [Int]
runProgram values program = runProgramValues values program >>= traverse numberOutput
  where
    numberOutput (OutputNumber n) = Right n
    numberOutput _ = Left (TypeError "integer output expected; use runProgramValues")

runProgramValues :: [Int] -> Program -> Either StateError [OutputValue]
runProgramValues values = runProgramInput (map InputNumber values)

runProgramInput :: [InputValue] -> Program -> Either StateError [OutputValue]
runProgramInput values (Program statements) = do
  let (inputs, allocated) = allocateInputs (Runtime Env.empty [] [] Map.empty 0) values
      initial = allocated { input = inputs }
  (_, final) <- execute (Execution initial IntMap.empty Nothing 0 False) (Block statements)
  let finalState = runtime final
  traverse (resolveOutput finalState Set.empty) (reverse (output finalState))

allocateInputs :: Runtime -> [InputValue] -> ([Value], Runtime)
allocateInputs state [] = ([], state)
allocateInputs state (value : rest) =
  let (stored, next) = case value of
        InputNumber number -> (Number number, state)
        InputString text -> allocate state (StringObject text)
        InputArray elements ->
          let (items, afterItems) = allocateInputs state elements
          in allocate afterItems (ArrayObject items)
      (remaining, final) = allocateInputs next rest
  in (stored : remaining, final)

-- Active lexical frames have stable identities so a callee can update its
-- declaring scope even when the caller is in a different branch of the tree.
data Execution = Execution
  { runtime :: Runtime
  , frames :: IntMap.IntMap Frame
  , activeFrame :: Maybe Int
  , nextFrame :: Int
  , inFunction :: Bool
  }

data Frame = Frame (Maybe Int) (Map.Map String Binding)

data Binding
  = Variable (Maybe Value)
  | Function [String] Scope

data Flow = Continue | Returned (Maybe Value)

type Result a = Either StateError (a, Execution)

execute :: Execution -> Stmt -> Result Flow
execute state statement = case statement of
  ReadVar name -> do
    store <- variableWriter state name
    case input (runtime state) of
      [] -> Left InputExhausted
      value : rest ->
        continue (store value (state { runtime = (runtime state) { input = rest } }))
  Write expression -> do
    (value, next) <- evaluate state expression
    let current = runtime next
    continue next { runtime = current { output = value : output current } }
  Assign name expression -> do
    store <- variableWriter state name
    (value, next) <- evaluate state expression
    continue (store value next)
  AssignOp name op expression -> do
    store <- variableWriter state name
    oldValue <- lookupVar state name
    (rightValue, next) <- evaluate state expression
    (value, final) <- withRuntime next (\current -> apply current op oldValue rightValue)
    continue (store value final)
  SetIndex target index expression -> do
    (object, afterTarget) <- evaluate state target
    (indexValue, afterIndex) <- evaluate afterTarget index
    position <- expectNumber indexValue
    (value, afterValue) <- evaluate afterIndex expression
    updated <- writeIndex (runtime afterValue) object position value
    continue afterValue { runtime = updated }
  SetIndexOp target index op expression -> do
    (object, afterTarget) <- evaluate state target
    (indexValue, afterIndex) <- evaluate afterTarget index
    position <- expectNumber indexValue
    oldValue <- readIndex (runtime afterIndex) object position
    (rightValue, afterValue) <- evaluate afterIndex expression
    (value, final) <- withRuntime afterValue (\current -> apply current op oldValue rightValue)
    updated <- writeIndex (runtime final) object position value
    continue final { runtime = updated }
  While condition body -> loop state
    where
      loop current = do
        (value, next) <- evaluate current condition
        conditionValue <- expectNumber value
        if conditionValue /= 0
          then execute next body `thenExecute` loop
          else continue next
  DoWhile body condition ->
    execute state body `thenExecute` (\next -> execute next (While condition body))
  For initial condition step body ->
    execute state initial `thenExecute`
      (\next -> execute next (While condition (Block [body, step])))
  If condition thenBranch elseBranch -> do
    (value, next) <- evaluate state condition
    conditionValue <- expectNumber value
    if conditionValue /= 0
      then execute next thenBranch
      else maybe (continue next) (execute next) elseBranch
  Block statements -> executeStatements state statements
  ScopedBlock scope ->
    withFrame state (activeFrame state) Map.empty (\entered -> executeScope entered scope)
  CallStmt name arguments -> do
    (_, next) <- call state name arguments
    continue next
  Return expression
    | not (inFunction state) -> Left ReturnOutsideFunction
    | otherwise -> case expression of
        Nothing -> Right (Returned Nothing, state)
        Just item -> do
          (value, next) <- evaluate state item
          Right (Returned (Just value), next)
  Switch scrutinee branches -> do
    (value, next) <- evaluate state scrutinee
    let select [] = Left NoMatchingPattern
        select ((patternValue, body) : rest) =
          case matchPattern (runtime next) patternValue value of
            Nothing -> select rest
            Just bindings -> executeBranch next bindings body
    select branches
  Skip -> continue state

continue :: Execution -> Result Flow
continue state = Right (Continue, state)

thenExecute :: Result Flow -> (Execution -> Result Flow) -> Result Flow
thenExecute result next = do
  (flow, state) <- result
  case flow of
    Continue -> next state
    Returned _ -> Right (flow, state)

executeStatements :: Execution -> [Stmt] -> Result Flow
executeStatements state [] = continue state
executeStatements state (statement : rest) =
  execute state statement `thenExecute` (\next -> executeStatements next rest)

executeBranch :: Execution -> [(String, Value)] -> Stmt -> Result Flow
executeBranch state bindings body = case activeFrame state of
  Just frame -> withFrame state (Just frame)
    (Map.fromList [(name, Variable (Just value)) | (name, value) <- bindings])
    (\entered -> execute entered body)
  Nothing -> do
    let current = runtime state
        scoped = foldl (\env (name, value) -> Env.define name value env)
          (Env.pushScope Env.BindingScope (variables current)) bindings
    (flow, final) <- execute (state { runtime = current { variables = scoped } }) body
    let finished = runtime final
    case Env.popScope (variables finished) of
      Just outer -> Right (flow, final { runtime = finished { variables = outer } })
      Nothing -> Left (TypeError "missing pattern binding scope")

withFrame :: Execution -> Maybe Int -> Map.Map String Binding
  -> (Execution -> Result a) -> Result a
withFrame state parent bindings action = do
  let frame = nextFrame state
      entered = state
        { frames = IntMap.insert frame (Frame parent bindings) (frames state)
        , activeFrame = Just frame
        , nextFrame = frame + 1
        }
  (result, final) <- action entered
  Right (result, final
    { frames = IntMap.delete frame (frames final)
    , activeFrame = activeFrame state
    , nextFrame = frame
    })

lookupBinding :: Execution -> String -> Maybe (Int, Binding)
lookupBinding state name = search (activeFrame state)
  where
    search current = do
      frame <- current
      Frame parent bindings <- IntMap.lookup frame (frames state)
      case Map.lookup name bindings of
        Just binding -> Just (frame, binding)
        Nothing -> search parent

setBinding :: Int -> String -> Binding -> Execution -> Execution
setBinding frame name binding state = state
  { frames = IntMap.adjust update frame (frames state) }
  where
    update (Frame parent bindings) = Frame parent (Map.insert name binding bindings)

variableWriter :: Execution -> String -> Either StateError (Value -> Execution -> Execution)
variableWriter state name = case activeFrame state of
  Nothing -> Right $ \value next ->
    let current = runtime next
    in next { runtime = current { variables = Env.assign name value (variables current) } }
  Just _ -> case lookupBinding state name of
    Just (frame, Variable _) -> Right (\value -> setBinding frame name (Variable (Just value)))
    Just (_, Function _ _) -> Left (ExpectedVariable name)
    Nothing -> Left (UndefinedVariable name)

executeScope :: Execution -> Scope -> Result Flow
executeScope state (Scope declarations statements) = do
  let bindings = concatMap declaredBindings declarations
      initializers = [(name, value) | VarDecl items <- declarations, (name, Just value) <- items]
  declared <- foldM declare state bindings
  initialized <- foldM (\current (name, value) -> snd <$> execute current (Assign name value))
    declared initializers
  executeStatements initialized statements
  where
    declaredBindings (VarDecl items) = [(name, Variable Nothing) | (name, _) <- items]
    declaredBindings (FunDecl name params body) = [(name, Function params body)]
    declare current (name, binding) = do
      frame <- maybe (Left (TypeError "missing lexical scope")) Right (activeFrame current)
      Frame _ names <- maybe (Left (TypeError "missing lexical frame")) Right
        (IntMap.lookup frame (frames current))
      if Map.member name names then Left (DuplicateBinding name) else do
        case binding of
          Function params _ -> do
            _ <- foldM unique Set.empty params
            pure ()
          Variable _ -> pure ()
        pure (setBinding frame name binding current)
    unique seen name
      | Set.member name seen = Left (DuplicateBinding name)
      | otherwise = Right (Set.insert name seen)

call :: Execution -> String -> [Expr] -> Result (Maybe Value)
call state name arguments = case lookupBinding state name of
  Nothing -> Left (UndefinedFunction name)
  Just (_, Variable _) -> Left (ExpectedFunction name)
  Just (owner, Function params body) -> do
    (values, next) <- evaluateArguments state arguments
    let expected = length params
        actual = length values
    if expected /= actual then Left (WrongArity name expected actual) else do
      let bindings = Map.fromList (zip params (map (Variable . Just) values))
      (flow, final) <- withFrame next (Just owner) bindings $ \entered ->
        executeScope (entered { inFunction = True }) body
      let result = case flow of
            Continue -> Nothing
            Returned value -> value
      Right (result, final { inFunction = inFunction next })

evaluateArguments :: Execution -> [Expr] -> Result [Value]
evaluateArguments state expressions = do
  (values, final) <- foldM evaluateOne ([], state) expressions
  Right (reverse values, final)
  where
    evaluateOne (values, current) item = do
      (value, next) <- evaluate current item
      Right (value : values, next)

withRuntime :: Execution -> (Runtime -> Either StateError (a, Runtime)) -> Result a
withRuntime state action = do
  (value, updated) <- action (runtime state)
  Right (value, state { runtime = updated })

matchPattern :: Runtime -> Pattern -> Value -> Maybe [(String, Value)]
matchPattern state patternValue value = case patternValue of
  Wildcard -> Just []
  BindPattern name nested -> do
    bindings <- matchPattern state nested value
    pure ((name, value) : bindings)
  NumberPattern expected -> case value of
    Number actual | actual == expected -> Just []
    _ -> Nothing
  StringPattern expected -> case object of
    Just (StringObject actual) | actual == expected -> Just []
    _ -> Nothing
  ArrayPattern patterns -> case object of
    Just (ArrayObject values) -> matchElements patterns values
    _ -> Nothing
  SExpressionPattern name patterns -> case object of
    Just (SExpressionObject actual values) | actual == name -> matchElements patterns values
    _ -> Nothing
  TypePattern kind -> case (kind, value, object) of
    (IntType, Number _, _) -> Just []
    (ArrayType, _, Just (ArrayObject _)) -> Just []
    (StringType, _, Just (StringObject _)) -> Just []
    (SExpressionType, _, Just (SExpressionObject _ _)) -> Just []
    _ -> Nothing
  where
    object = case value of
      Ref address -> Map.lookup address (heap state)
      Number _ -> Nothing
    matchElements [] [] = Just []
    matchElements (p : ps) (v : vs) =
      (++) <$> matchPattern state p v <*> matchElements ps vs
    matchElements _ _ = Nothing

evaluate :: Execution -> Expr -> Result Value
evaluate state expression = case expression of
  Var name -> do
    value <- lookupVar state name
    Right (value, state)
  Call name arguments -> do
    (result, next) <- call state name arguments
    value <- maybe (Left (MissingReturnValue name)) Right result
    Right (value, next)
  Const value -> Right (Number value, state)
  Bin op left right -> do
    (leftValue, afterLeft) <- evaluate state left
    (rightValue, afterRight) <- evaluate afterLeft right
    withRuntime afterRight (\current -> apply current op leftValue rightValue)
  StringLiteral text -> allocateValue state (StringObject text)
  ArrayLiteral expressions -> do
    (values, next) <- evaluateArguments state expressions
    allocateValue next (ArrayObject values)
  SExpression name expressions -> do
    (values, next) <- evaluateArguments state expressions
    allocateValue next (SExpressionObject name values)
  Index target index -> do
    (object, afterTarget) <- evaluate state target
    (indexValue, afterIndex) <- evaluate afterTarget index
    position <- expectNumber indexValue
    value <- readIndex (runtime afterIndex) object position
    Right (value, afterIndex)
  Length target -> do
    (object, next) <- evaluate state target
    stored <- lookupObject (runtime next) object
    let size = case stored of
          ArrayObject values -> length values
          StringObject text -> length text
          SExpressionObject _ values -> length values
    Right (Number size, next)
  where
    allocateValue current object = withRuntime current (Right . flip allocate object)

allocate :: Runtime -> HeapObject -> (Value, Runtime)
allocate state object =
  let address = nextAddress state
  in (Ref address, state { heap = Map.insert address object (heap state), nextAddress = address + 1 })

lookupVar :: Execution -> String -> Either StateError Value
lookupVar state name = case activeFrame state of
  Nothing -> maybe (Left (UndefinedVariable name)) Right (Env.lookup name (variables (runtime state)))
  Just _ -> case lookupBinding state name of
    Just (_, Variable (Just value)) -> Right value
    Just (_, Variable Nothing) -> Left (UninitializedVariable name)
    Just (_, Function _ _) -> Left (ExpectedVariable name)
    Nothing -> Left (UndefinedVariable name)

lookupObject :: Runtime -> Value -> Either StateError HeapObject
lookupObject state (Ref address) =
  maybe (Left (TypeError "invalid object reference")) Right (Map.lookup address (heap state))
lookupObject _ (Number _) = Left (TypeError "array, string, or S-expression expected")

expectNumber :: Value -> Either StateError Int
expectNumber (Number value) = Right value
expectNumber _ = Left (TypeError "integer expected")

readIndex :: Runtime -> Value -> Int -> Either StateError Value
readIndex state reference position = do
  object <- lookupObject state reference
  case object of
    ArrayObject values -> elementAt position values
    StringObject text -> Number . ord <$> elementAt position text
    SExpressionObject _ values -> elementAt position values

writeIndex :: Runtime -> Value -> Int -> Value -> Either StateError Runtime
writeIndex state reference position value = do
  object <- lookupObject state reference
  updated <- case object of
    ArrayObject values -> ArrayObject <$> replaceAt position value values
    SExpressionObject name values -> SExpressionObject name <$> replaceAt position value values
    StringObject text -> do
      code <- expectNumber value
      if code < 0 || code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff)
        then Left (InvalidCharacter code)
        else StringObject <$> replaceAt position (chr code) text
  case reference of
    Ref address -> Right state { heap = Map.insert address updated (heap state) }
    Number _ -> Left (TypeError "array, string, or S-expression expected")

elementAt :: Int -> [a] -> Either StateError a
elementAt position values
  | position < 0 || position >= length values = Left (IndexOutOfBounds position (length values))
  | otherwise = Right (values !! position)

replaceAt :: Int -> a -> [a] -> Either StateError [a]
replaceAt position value values
  | position < 0 || position >= length values = Left (IndexOutOfBounds position (length values))
  | otherwise = Right (take position values ++ [value] ++ drop (position + 1) values)

apply :: Runtime -> BinOp -> Value -> Value -> Either StateError (Value, Runtime)
apply state op left right
  | op == Eq || op == Neq = do
      equal <- equalValues state Set.empty left right
      let matches = if op == Eq then equal else not equal
      Right (Number (if matches then 1 else 0), state)
apply state Add left@(Ref _) right@(Ref _) = do
  leftObject <- lookupObject state left
  rightObject <- lookupObject state right
  case (leftObject, rightObject) of
    (ArrayObject leftValues, ArrayObject rightValues) ->
      Right (allocate state (ArrayObject (leftValues ++ rightValues)))
    (StringObject a, StringObject b) ->
      Right (allocate state (StringObject (a ++ b)))
    _ -> Left (TypeError "addition expects two integers, two arrays, or a string with a string or integer")
apply state Add left@(Ref _) (Number right) = do
  object <- lookupObject state left
  case object of
    StringObject text -> Right (allocate state (StringObject (text ++ show right)))
    _ -> Left (TypeError "only strings can be concatenated with integers")
apply state Add (Number left) right@(Ref _) = do
  object <- lookupObject state right
  case object of
    StringObject text -> Right (allocate state (StringObject (show left ++ text)))
    _ -> Left (TypeError "only strings can be concatenated with integers")
apply state op left right = do
  leftNumber <- expectNumber left
  rightNumber <- expectNumber right
  case Operations.applyBinOp op leftNumber rightNumber of
    Left Operations.DivisionByZero -> Left DivisionByZero
    Right value -> Right (Number value, state)

-- Compare contents rather than allocation addresses. Remember pairs along each
-- path so mutable cyclic objects can be compared without infinite recursion.
equalValues :: Runtime -> Set.Set (Int, Int) -> Value -> Value -> Either StateError Bool
equalValues _ _ (Number left) (Number right) = Right (left == right)
equalValues state visited left@(Ref a) right@(Ref b) = do
  leftObject <- lookupObject state left
  rightObject <- lookupObject state right
  if Set.member (a, b) visited then Right True else
    let next = Set.insert (a, b) visited
        elements xs ys
          | length xs /= length ys = Right False
          | otherwise = and <$> sequence (zipWith (equalValues state next) xs ys)
    in case (leftObject, rightObject) of
      (StringObject x, StringObject y) -> Right (x == y)
      (ArrayObject xs, ArrayObject ys) -> elements xs ys
      (SExpressionObject x xs, SExpressionObject y ys)
        | x == y -> elements xs ys
      _ -> Right False
equalValues _ _ _ _ = Right False

resolveOutput :: Runtime -> Set.Set Int -> Value -> Either StateError OutputValue
resolveOutput _ _ (Number value) = Right (OutputNumber value)
resolveOutput state visited (Ref address)
  | Set.member address visited = Left CyclicOutput
  | otherwise = do
      object <- lookupObject state (Ref address)
      case object of
        StringObject text -> Right (OutputString text)
        ArrayObject values ->
          OutputArray <$> traverse (resolveOutput state (Set.insert address visited)) values
        SExpressionObject name values ->
          OutputSExpression name <$> traverse (resolveOutput state (Set.insert address visited)) values
