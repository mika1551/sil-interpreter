module Compiler (compileProgram, compileProgramChecked, compileExpr) where

import AST
import Control.Monad (foldM, forM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', runStateT)
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as Map
import qualified PatternMatrix as PM
import Machine hiding (Call)
import qualified Machine as M
import StackDepth (analyzeStackDepth)

compileProgram :: Program -> MachineProgram
compileProgram = either error id . generateProgram

generateProgram :: Program -> Either String MachineProgram
generateProgram (Program [ScopedBlock scope]) = compileFramedProgram False scope
-- The JSON AST has no declarations and resolves global names at runtime.
generateProgram (Program statements) = compileFramedProgram True (Scope [] statements)

compileProgramChecked :: Program -> Either String MachineProgram
compileProgramChecked program = do
  compiled <- generateProgram program
  either (Left . show) (const (Right compiled)) (analyzeStackDepth compiled)

requiresScope :: String
requiresScope = "declarations, calls, and returns require a scoped compilation context"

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
