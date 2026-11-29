module Compiler (compileProgram, compileProgramChecked, compileExpr) where

import AST
import Control.Monad (foldM, forM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', runStateT)
import Data.Functor.Identity (runIdentity)
import Data.List (isPrefixOf)
import qualified Data.Map.Strict as Map
import qualified PatternMatrix as PM
import Machine hiding (Call)
import qualified Machine as M
import StackDepth (analyzeStackDepth)

compileProgram :: Program -> MachineProgram
compileProgram = either error id . generateProgram

generateProgram :: Program -> Either String MachineProgram
generateProgram (Program [ScopedBlock scope]) = compileFramedProgram False scope
generateProgram (Program statements)
  | all (legacyStmt False) statements = Right (MachineProgram compiled)
  | otherwise = compileFramedProgram (all (legacyStmt True) statements) (Scope [] statements)
  where
    names = concatMap statementNames statements
    prefix = head [replicate n '$' | n <- [1 ..], (not . any (replicate n '$' `isPrefixOf`)) names]
    compiled = fst (compileStatements prefix 0 Nothing statements)

compileProgramChecked :: Program -> Either String MachineProgram
compileProgramChecked program = do
  compiled <- generateProgram program
  either (Left . show) (const (Right compiled)) (analyzeStackDepth compiled)

requiresScope :: String
requiresScope = "declarations, calls, and returns require a scoped compilation context"

legacyStmt :: Bool -> Stmt -> Bool
legacyStmt allowSwitch statement = case statement of
  ScopedBlock _ -> False
  CallStmt _ _ -> False
  Return _ -> False
  ReadVar _ -> True
  Write expression -> legacyExpr expression
  Assign _ expression -> legacyExpr expression
  AssignOp _ _ expression -> legacyExpr expression
  SetIndex target index value -> all legacyExpr [target, index, value]
  SetIndexOp target index _ value -> all legacyExpr [target, index, value]
  While condition body -> legacyExpr condition && checkBody body
  DoWhile body condition -> legacyExpr condition && checkBody body
  For initial condition step body -> legacyExpr condition && all checkBody [initial, step, body]
  If condition yes no -> legacyExpr condition && checkBody yes && all checkBody no
  Switch expression branches -> allowSwitch && legacyExpr expression && all (checkBody . snd) branches
  Block body -> all checkBody body
  Skip -> True
  where
    checkBody = legacyStmt allowSwitch
    legacyExpr expression = case expression of
      Call _ _ -> False
      Bin _ left right -> legacyExpr left && legacyExpr right
      ArrayLiteral items -> all legacyExpr items
      SExpression _ items -> all legacyExpr items
      Index target index -> legacyExpr target && legacyExpr index
      Length target -> legacyExpr target
      Var _ -> True
      Const _ -> True
      StringLiteral _ -> True

compileStatements :: String -> Int -> Maybe String -> [Stmt] -> ([Instruction], Int)
compileStatements prefix next continuation statements = case statements of
  [] -> ([], next)
  statement : rest ->
    let firstContinuation = if null rest then continuation else Nothing
        (first, afterFirst) = compileStmt prefix next firstContinuation statement
        (remaining, afterRest) = compileStatements prefix afterFirst continuation rest
    in (first ++ remaining, afterRest)

compileStmt :: String -> Int -> Maybe String -> Stmt -> ([Instruction], Int)
compileStmt prefix next continuation statement = case statement of
  ReadVar name -> ([ReadInput, StoreVar (Glob name)], next)
  Write expression -> (compileExpr expression ++ [WriteOutput], next)
  Assign name expression -> (compileExpr expression ++ [StoreVar (Glob name)], next)
  AssignOp name op expression ->
    (LoadVar (Glob name) : compileExpr expression ++ [ApplyBinOp op, StoreVar (Glob name)], next)
  SetIndex target index value ->
    (compileExpr target ++ compileExpr index ++ [PushConst 0, ApplyBinOp Sub]
      ++ compileExpr value ++ [StoreIndex], next)
  SetIndexOp target index op value ->
    let objectTemp = prefix ++ "object_" ++ show next
        indexTemp = prefix ++ "index_" ++ show next
    in (compileExpr target ++ [StoreVar (Glob objectTemp)]
        ++ compileExpr index ++ [StoreVar (Glob indexTemp)]
        ++ [LoadVar (Glob objectTemp), LoadVar (Glob indexTemp), LoadVar (Glob objectTemp), LoadVar (Glob indexTemp), LoadIndex]
        ++ compileExpr value ++ [ApplyBinOp op, StoreIndex], next + 1)
  Block statements -> compileStatements prefix next continuation statements
  ScopedBlock _ -> error requiresScope
  CallStmt _ _ -> error requiresScope
  Return _ -> error requiresScope
  Skip -> ([], next)
  Switch _ _ -> error "switch requires framed compilation"
  If condition thenBranch elseBranch ->
    let (endLabel, afterEnd, endCode) = case continuation of
          Just name -> (name, next, [])
          Nothing -> let name = label "end" next
                     in (name, next + 1, [DefineLabel name])
        (thenCode, afterThen) = compileStmt prefix afterEnd (Just endLabel) thenBranch
        (elseCode, afterElse) = maybe ([], afterThen)
          (compileStmt prefix afterThen continuation) elseBranch
        elseLabel = label "else" afterElse
        conditionCode = compileExpr condition
    in case (null thenCode, null elseCode) of
         (_, True) ->
           (conditionCode ++ [JumpIfZero endLabel] ++ thenCode ++ endCode, afterElse)
         (True, False) ->
           (conditionCode ++ [JumpIfNonZero endLabel] ++ elseCode ++ endCode, afterElse)
         (False, False) ->
           (conditionCode ++ [JumpIfZero elseLabel] ++ thenCode
             ++ [Jump endLabel, DefineLabel elseLabel] ++ elseCode ++ endCode
           , afterElse + 1)
  While condition body ->
    let bodyLabel = label "while_cody" next
        conditionLabel = label "while_cond" (next + 1)
        (bodyCode, afterBody) = compileStmt prefix (next + 2) (Just conditionLabel) body
    in ([Jump conditionLabel, DefineLabel bodyLabel] ++ bodyCode
        ++ [DefineLabel conditionLabel] ++ compileExpr condition
        ++ [JumpIfNonZero bodyLabel], afterBody)
  DoWhile body condition ->
    let bodyLabel = label "while_cody" next
        conditionLabel = label "while_cond" (next + 1)
        (bodyCode, afterBody) = compileStmt prefix (next + 2) (Just conditionLabel) body
    in ([DefineLabel bodyLabel] ++ bodyCode ++ [DefineLabel conditionLabel]
        ++ compileExpr condition ++ [JumpIfNonZero bodyLabel], afterBody)
  For initial condition step body ->
    compileStmt prefix next continuation (Block [initial, While condition (Block [body, step])])

compileExpr :: Expr -> [Instruction]
compileExpr = runIdentity . emitExpr (pure . Glob) (\_ _ -> error requiresScope)

emitExpr :: Applicative f => (String -> f Location)
  -> (String -> [Expr] -> f [Instruction]) -> Expr -> f [Instruction]
emitExpr variable call = emit
  where
    emit expression = case expression of
      Var name -> (\location -> [LoadVar location]) <$> variable name
      Call name arguments -> call name arguments
      Const value -> pure [PushConst value]
      Bin op left right -> combine left right (ApplyBinOp op)
      StringLiteral value -> pure [PushString value]
      ArrayLiteral elements -> aggregate elements (MakeArray (length elements))
      SExpression name elements -> aggregate elements (MakeSExpression name (length elements))
      Index target index -> combine target index LoadIndex
      Length target -> (++ [ObjectLength]) <$> emit target
    combine left right instruction =
      (\first second -> first ++ second ++ [instruction]) <$> emit left <*> emit right
    aggregate elements instruction =
      (\items -> concat items ++ [instruction]) <$> traverse emit elements

label :: String -> Int -> String
label kind number = "L_" ++ kind ++ "_" ++ show number

statementNames :: Stmt -> [String]
statementNames statement = case statement of
  ReadVar name -> [name]
  Write expression -> expressionNames expression
  Assign name expression -> name : expressionNames expression
  AssignOp name _ expression -> name : expressionNames expression
  SetIndex target index value -> concatMap expressionNames [target, index, value]
  SetIndexOp target index _ value -> concatMap expressionNames [target, index, value]
  While condition body -> expressionNames condition ++ statementNames body
  DoWhile body condition -> statementNames body ++ expressionNames condition
  For initial condition step body -> expressionNames condition ++ concatMap statementNames [initial, step, body]
  If condition yes no -> expressionNames condition ++ statementNames yes ++ maybe [] statementNames no
  Block statements -> concatMap statementNames statements
  ScopedBlock _ -> error requiresScope
  CallStmt _ _ -> error requiresScope
  Return _ -> error requiresScope
  Skip -> []
  Switch _ _ -> error "switch requires framed compilation"

expressionNames :: Expr -> [String]
expressionNames expression = case expression of
  Var name -> [name]
  Bin _ left right -> expressionNames left ++ expressionNames right
  ArrayLiteral elements -> concatMap expressionNames elements
  SExpression _ elements -> concatMap expressionNames elements
  Index target index -> expressionNames target ++ expressionNames index
  Length target -> expressionNames target
  _ -> []

loadOccurrence :: Location -> PM.Occurrence -> [Instruction]
loadOccurrence root path = LoadVar root : concatMap (\i -> [PushConst i, LoadIndex]) path

emitDecision :: Location -> (Int -> String) -> Int -> PM.Decision -> ([Instruction], Int)
emitDecision root branchLabel next decision = case decision of
  PM.Failure -> ([MatchFail], next)
  PM.Success i -> ([Jump (branchLabel i)], next)
  PM.Test path test yes no ->
    let noLabel = label "match_no" next
        (yesCode, afterYes) = emitDecision root branchLabel (next + 1) yes
        (noCode, final) = emitDecision root branchLabel afterYes no
        load = loadOccurrence root path
        predicate = case test of
          PM.TypeHead kind -> load ++ [MatchPattern (TypeTest kind), JumpIfZero noLabel]
          PM.NumberHead n -> load ++ [MatchPattern (TypeTest IntType), JumpIfZero noLabel]
            ++ load ++ [PushConst n, ApplyBinOp Eq, JumpIfZero noLabel]
          PM.StringHead text -> load ++ [MatchPattern (TypeTest StringType), JumpIfZero noLabel]
            ++ load ++ [PushString text, ApplyBinOp Eq, JumpIfZero noLabel]
          PM.ArrayHead count -> load ++ [MatchPattern (TypeTest ArrayType), JumpIfZero noLabel]
            ++ load ++ [ObjectLength, PushConst count, ApplyBinOp Eq, JumpIfZero noLabel]
          PM.ConstructorHead name count -> load ++ [MatchPattern (TagTest name count), JumpIfZero noLabel]
    in (predicate ++ yesCode ++ [DefineLabel noLabel] ++ noCode, final)

data Binding = Variable Location | Function String Int
type Bindings = [Map.Map String Binding]

data BuildState = BuildState
  { nextLabel :: Int
  , nextLocal :: Int
  , functionBodies :: [[Instruction]]
  , implicitGlobals :: Bool
  }

type Build = StateT BuildState (Either String)

compileFramedProgram :: Bool -> Scope -> Either String MachineProgram
compileFramedProgram allowImplicitGlobals scope = do
  (mainCode, built) <- runStateT (buildScope True [] Nothing scope) (BuildState 0 0 [] allowImplicitGlobals)
  let locals = nextLocal built
      prologue = [Begin 0 locals | locals > 0]
  pure (MachineProgram (prologue ++ mainCode ++ [End] ++ concat (reverse (functionBodies built))))

buildScope :: Bool -> Bindings -> Maybe String -> Scope -> Build [Instruction]
buildScope global outer exit (Scope declarations statements) = do
  let variables = [(name, value) | VarDecl items <- declarations, (name, value) <- items]
      functions = [(name, parameters, body) | FunDecl name parameters body <- declarations]
  variableBindings <- forM variables $ \(name, _) -> do
    location <- if global then pure (Glob name) else freshLocal
    pure (name, Variable location)
  labeledFunctions <- forM functions $ \(name, parameters, body) -> do
    entry <- freshLabel ("fun_" ++ name)
    pure (name, entry, parameters, body)
  let functionBindings = [(name, Function entry (length parameters))
        | (name, entry, parameters, _) <- labeledFunctions]
  bindings <- uniqueBindings (variableBindings ++ functionBindings)
  let visible = bindings : outer
  mapM_ (\(_, entry, parameters, body) -> buildFunction visible entry parameters body) labeledFunctions
  defaults <- forM variables $ \(name, _) -> do
    location <- resolveVariable visible name
    pure [PushConst 0, StoreVar location]
  initializers <- forM [(name, value) | (name, Just value) <- variables] $ \(name, value) ->
    buildStatement visible exit (Assign name value)
  body <- concat <$> traverse (buildStatement visible exit) statements
  pure (concat defaults ++ concat initializers ++ body)

buildFunction :: Bindings -> String -> [String] -> Scope -> Build ()
buildFunction outer entry parameters scope = do
  callerLocals <- gets nextLocal
  modify' (\state -> state { nextLocal = 0 })
  args <- uniqueBindings (zip parameters (map (Variable . Arg) [0 ..]))
  exit <- freshLabel "return"
  let visibleFromFunction binding = case binding of
        Variable (Glob _) -> True
        Variable _ -> False
        Function _ _ -> True
      visible = args : map (Map.filter visibleFromFunction) outer
  body <- buildScope False visible (Just exit) scope
  locals <- gets nextLocal
  let code = [DefineLabel entry, Begin (length parameters) locals] ++ body
        ++ [PushConst 0, DefineLabel exit, End]
  modify' (\state -> state
    { nextLocal = callerLocals, functionBodies = code : functionBodies state })

uniqueBindings :: [(String, Binding)] -> Build (Map.Map String Binding)
uniqueBindings = foldM insert Map.empty
  where
    insert bindings (name, binding)
      | Map.member name bindings = compileError ("duplicate declaration of " ++ show name)
      | otherwise = pure (Map.insert name binding bindings)

lookupBinding :: Bindings -> String -> Maybe Binding
lookupBinding [] _ = Nothing
lookupBinding (scope : outer) name = case Map.lookup name scope of
  Just binding -> Just binding
  Nothing -> lookupBinding outer name

resolveVariable :: Bindings -> String -> Build Location
resolveVariable visible name = case lookupBinding visible name of
  Just (Variable location) -> pure location
  Just (Function _ _) -> compileError ("expected a variable: " ++ name)
  Nothing -> do
    allowImplicit <- gets implicitGlobals
    if allowImplicit then pure (Glob name) else compileError ("undefined variable: " ++ name)

compileError :: String -> Build a
compileError = lift . Left

freshLocal :: Build Location
freshLocal = do
  state <- get
  modify' (\current -> current { nextLocal = nextLocal state + 1 })
  pure (Loc (nextLocal state))

freshLabel :: String -> Build String
freshLabel kind = do
  state <- get
  modify' (\current -> current { nextLabel = nextLabel state + 1 })
  pure (label kind (nextLabel state))

buildExpr :: Bindings -> Expr -> Build [Instruction]
buildExpr visible = emitExpr (resolveVariable visible) (buildCall visible)

buildCall :: Bindings -> String -> [Expr] -> Build [Instruction]
buildCall visible name arguments = case lookupBinding visible name of
  Nothing -> compileError ("undefined function: " ++ name)
  Just (Variable _) -> compileError ("expected a function: " ++ name)
  Just (Function target arity)
    | length arguments /= arity -> compileError
        (name ++ " expects " ++ show arity ++ " arguments, got " ++ show (length arguments))
    | otherwise -> do
        operands <- traverse (buildExpr visible) arguments
        case operands of
          [] -> pure [M.Call target]
          [operand] -> pure (operand ++ [M.Call target])
          _ -> do
            slots <- traverse (const freshLocal) operands
            let save = concat (zipWith (\code slot -> code ++ [StoreVar slot]) operands slots)
            pure (save ++ map LoadVar (reverse slots) ++ [M.Call target])

buildStatement :: Bindings -> Maybe String -> Stmt -> Build [Instruction]
buildStatement visible exit statement = case statement of
  ReadVar name -> do
    location <- resolveVariable visible name
    pure [ReadInput, StoreVar location]
  Write value -> (++ [WriteOutput]) <$> expression value
  Assign name value -> do
    location <- resolveVariable visible name
    (++ [StoreVar location]) <$> expression value
  AssignOp name op value -> do
    location <- resolveVariable visible name
    code <- expression value
    pure (LoadVar location : code ++ [ApplyBinOp op, StoreVar location])
  SetIndex target index value -> do
    objectCode <- expression target
    indexCode <- expression index
    valueCode <- expression value
    pure (objectCode ++ indexCode ++ [PushConst 0, ApplyBinOp Sub] ++ valueCode ++ [StoreIndex])
  SetIndexOp target index op value -> do
    objectSlot <- freshLocal
    indexSlot <- freshLocal
    objectCode <- expression target
    indexCode <- expression index
    valueCode <- expression value
    pure (objectCode ++ [StoreVar objectSlot] ++ indexCode ++ [StoreVar indexSlot]
      ++ [LoadVar objectSlot, LoadVar indexSlot, LoadVar objectSlot, LoadVar indexSlot, LoadIndex]
      ++ valueCode ++ [ApplyBinOp op, StoreIndex])
  While condition body -> buildLoop True condition body
  DoWhile body condition -> buildLoop False condition body
  For initial condition step body -> build (Block [initial, While condition (Block [body, step])])
  If condition yes no -> do
    conditionCode <- expression condition
    alternative <- freshLabel "else"
    yesCode <- build yes
    case no of
      Nothing -> pure (conditionCode ++ [JumpIfZero alternative] ++ yesCode ++ [DefineLabel alternative])
      Just other -> do
        end <- freshLabel "endif"
        noCode <- build other
        pure (conditionCode ++ [JumpIfZero alternative] ++ yesCode
          ++ [Jump end, DefineLabel alternative] ++ noCode ++ [DefineLabel end])
  Switch value branches -> buildSwitch visible exit value branches
  Block statements -> concat <$> traverse build statements
  ScopedBlock scope -> buildScope False visible exit scope
  CallStmt name args -> (++ [DropTop]) <$> buildCall visible name args
  Return value -> case exit of
    Nothing -> compileError "return outside a function"
    Just target -> do
      code <- maybe (pure [PushConst 0]) expression value
      pure (code ++ [Jump target])
  Skip -> pure []
  where
    build = buildStatement visible exit
    expression = buildExpr visible
    buildLoop testFirst condition body = do
      start <- freshLabel "loop"
      test <- freshLabel "test"
      bodyCode <- build body
      conditionCode <- expression condition
      pure ([Jump test | testFirst] ++ [DefineLabel start] ++ bodyCode
        ++ [DefineLabel test] ++ conditionCode ++ [JumpIfNonZero start])

buildSwitch :: Bindings -> Maybe String -> Expr -> [(Pattern, Stmt)] -> Build [Instruction]
buildSwitch visible exit scrutinee branches = do
  root <- freshLocal
  code <- buildExpr visible scrutinee
  end <- freshLabel "match_end"
  entries <- traverse (const (freshLabel "match_branch")) branches
  counter <- gets nextLabel
  let (decision, afterDecision) = emitDecision root (entries !!) counter
        (PM.compileMatrix (map fst branches))
  modify' (\state -> state { nextLabel = afterDecision })
  bodies <- forM (zip entries branches) $ \(entry, (patternValue, body)) -> do
    bindings <- forM (PM.patternBindings patternValue) $ \(name, path) -> do
      slot <- freshLocal
      pure ((name, Variable slot), loadOccurrence root path ++ [StoreVar slot])
    let scope = Map.fromList (map fst bindings)
    bodyCode <- buildStatement (scope : visible) exit body
    pure ([DefineLabel entry] ++ concatMap snd bindings ++ bodyCode ++ [Jump end])
  pure (code ++ [StoreVar root] ++ decision ++ concat bodies ++ [DefineLabel end])
