{-# LANGUAGE BangPatterns #-}

module MachineInterpreter
  ( MachineError (..)
  , validateMachine
  , runMachine
  , runMachineValues
  , runMachineInput
  ) where

import AST (PatternType (..))
import qualified Environment as Env
import Control.Monad (foldM, void)
import Data.Array (Array, bounds, (!), listArray)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Machine (Instruction (..), Location (..), MachineProgram (..), PatternTest (..))
import Input (InputValue (..))
import qualified Interpreter as I
import qualified Data.Set as Set

data MachineError
  = DuplicateLabel String
  | UnknownLabel String
  | StackUnderflow Int
  | UndefinedVariable String
  | InputExhausted
  | DivisionByZero
  | TypeError String
  | IndexOutOfBounds Int Int
  | InvalidCharacter Int
  | CyclicOutput
  | NoMatchingPattern
  deriving (Eq, Show)

runMachine :: [Int] -> MachineProgram -> Either MachineError [Int]
runMachine values program = runMachineValues values program >>= traverse numberOutput
  where
    numberOutput (I.OutputNumber n) = Right n
    numberOutput _ = Left (TypeError "integer output expected; use runMachineValues")

runMachineValues :: [Int] -> MachineProgram -> Either MachineError [I.OutputValue]
runMachineValues values = runMachineInput (map InputNumber values)

runMachineInput :: [InputValue] -> MachineProgram -> Either MachineError [I.OutputValue]
runMachineInput values (MachineProgram instructions) = do
  labels <- validatedLabels instructions
  let (inputs, allocated) = I.allocateInputs (I.Runtime Env.empty [] [] Map.empty 0) values
  final <- execute (listArray (0, length instructions - 1) instructions) labels
    allocated { I.input = inputs }
  runtimeResult (traverse (I.resolveOutput final Set.empty) (reverse (I.output final)))

runtimeResult :: Either I.StateError a -> Either MachineError a
runtimeResult = either (Left . convert) Right
  where
    convert err = case err of
      I.UndefinedVariable name -> UndefinedVariable name
      I.InputExhausted -> InputExhausted
      I.DivisionByZero -> DivisionByZero
      I.TypeError message -> TypeError message
      I.IndexOutOfBounds index size -> IndexOutOfBounds index size
      I.InvalidCharacter code -> InvalidCharacter code
      I.CyclicOutput -> CyclicOutput
      I.NoMatchingPattern -> NoMatchingPattern
      _ -> TypeError (show err)

validateMachine :: MachineProgram -> Either MachineError ()
validateMachine (MachineProgram instructions) = void (validatedLabels instructions)

validatedLabels :: [Instruction] -> Either MachineError (Map.Map String Int)
validatedLabels instructions = do
  labels <- indexLabels instructions
  let size = length instructions
      code = listArray (0, size - 1) instructions
  mapM_ (checkInstruction labels code size) instructions
  pure labels

indexLabels :: [Instruction] -> Either MachineError (Map.Map String Int)
indexLabels instructions = foldM addLabel Map.empty (zip [0 ..] instructions)
  where
    addLabel labels (position, DefineLabel name)
      | Map.member name labels = Left (DuplicateLabel name)
      | otherwise = Right (Map.insert name position labels)
    addLabel labels _ = Right labels

checkInstruction :: Map.Map String Int -> Array Int Instruction -> Int -> Instruction -> Either MachineError ()
checkInstruction labels code size instruction = case instruction of
  Jump name -> check name
  JumpIfZero name -> check name
  JumpIfNonZero name -> check name
  Call name -> do
    check name
    let entry = labels Map.! name + 1
    case if entry < size then code ! entry else End of
      Begin _ _ -> Right ()
      _ -> Left (TypeError ("CALL target must start with BEGIN: " ++ name))
  Begin arguments locals
    | arguments < 0 || locals < 0 -> Left (TypeError "negative BEGIN slot count")
  LoadVar location -> checkLocation location
  StoreVar location -> checkLocation location
  _ -> Right ()
  where
    check name
      | Map.member name labels = Right ()
      | otherwise = Left (UnknownLabel name)
    checkLocation location = case location of
      Loc index | index < 0 -> Left (TypeError "negative local slot")
      Arg index | index < 0 -> Left (TypeError "negative argument slot")
      _ -> Right ()

data LocalState = LocalState Slots Slots
data Slots = Slots Int (IntMap.IntMap I.Value)

emptyLocals :: LocalState
emptyLocals = LocalState (Slots 0 IntMap.empty) (Slots 0 IntMap.empty)

selectSlot :: Location -> LocalState -> Either MachineError (Int, Slots, Slots -> LocalState)
selectSlot location (LocalState args locals) = case location of
  Arg index -> check index args (`LocalState` locals)
  Loc index -> check index locals (LocalState args)
  Glob _ -> Left (TypeError "expected a frame location")
  where
    check index slots@(Slots count _) replace
      | index >= 0 && index < count = Right (index, slots, replace)
      | otherwise = Left (TypeError ("slot outside frame: " ++ show location))

execute :: Array Int Instruction -> Map.Map String Int -> I.Runtime -> Either MachineError I.Runtime
execute instructions labels = go 0 [] [] [] emptyLocals []
  where
    end = snd (bounds instructions) + 1
    -- Each suspended operand segment ends at its call's stack boundary.
    go !pc !stack !suspended !scopes !locals !control !state
      | pc == end = if null control then finish else Left (TypeError "function reached end of code")
      | otherwise = case instructions ! pc of
          ReadInput -> case I.input state of
            value : rest -> step (pc + 1) (value : stack) state { I.input = rest }
            [] -> Left InputExhausted
          WriteOutput -> case stack of
            value : rest -> step (pc + 1) rest state { I.output = value : I.output state }
            [] -> Left (StackUnderflow pc)
          LoadVar (Glob name) -> case Env.lookup name (I.variables state) of
            Just value -> step (pc + 1) (value : stack) state
            Nothing -> Left (UndefinedVariable name)
          LoadVar location -> do
            (index, Slots _ values, _) <- selectSlot location locals
            case IntMap.lookup index values of
              Just value -> step (pc + 1) (value : stack) state
              Nothing -> Left (TypeError ("uninitialized slot: " ++ show location))
          StoreVar (Glob name) -> case stack of
            value : rest ->
              step (pc + 1) rest state { I.variables = Env.define name value (I.variables state) }
            [] -> Left (StackUnderflow pc)
          StoreVar location -> case stack of
            value : rest -> do
              (index, Slots count values, replace) <- selectSlot location locals
              go (pc + 1) rest suspended scopes (replace (Slots count (IntMap.insert index value values))) control state
            [] -> Left (StackUnderflow pc)
          Call name
            | not (null scopes) -> Left (TypeError "CALL inside a legacy binding scope")
            | otherwise -> case instructions ! target name of
                Begin argumentCount localCount ->
                  let (arguments, caller) = splitAt argumentCount stack
                  in if length arguments /= argumentCount
                       then Left (StackUnderflow (target name))
                       else go (target name + 1) [] (caller : suspended) [] (allocateFrame arguments localCount)
                         ((pc + 1, locals) : control) state
                _ -> Left (TypeError "CALL target must start with BEGIN")
          Begin 0 localCount | pc == 0 -> go 1 stack suspended scopes (allocateFrame [] localCount) control state
          Begin _ _ -> Left (TypeError "BEGIN requires a call or a zero-argument main entry")
          End -> case (control, suspended, stack) of
            ([], _, _) -> finish
            (_, _, []) -> Left (StackUnderflow pc)
            ((returnPc, callerLocals) : rest, callerStack : outer, [result])
              | null scopes -> go returnPc (result : callerStack) outer [] callerLocals rest state
            _ -> Left (TypeError "END requires one result and no open binding scopes")
          PrepareScope -> case scopes of
            BuildingScope : _ -> Left (TypeError "scope must be entered before opening another scope")
            _ -> go (pc + 1) stack suspended (BuildingScope : scopes) locals control state
          EnterScope -> case scopes of
            BuildingScope : outer -> go (pc + 1) stack suspended (ActiveScope : outer) locals control state
            _ -> Left (TypeError "ENTER requires a scope under construction")
          LeaveScope -> case scopes of
            ActiveScope : outer -> go (pc + 1) stack suspended outer locals control state
            _ -> Left (TypeError "LEAVE requires an entered scope")
          DupTop -> case stack of
            value : _ -> step (pc + 1) (value : stack) state
            [] -> Left (StackUnderflow pc)
          DropTop -> case stack of
            _ : rest -> step (pc + 1) rest state
            [] -> Left (StackUnderflow pc)
          PushConst value -> step (pc + 1) (I.Number value : stack) state
          PushString text ->
            let (value, next) = I.allocate state (I.StringObject text)
            in step (pc + 1) (value : stack) next
          MakeArray count
            | count < 0 -> Left (TypeError "array size must be nonnegative")
            | otherwise ->
                let (items, rest) = splitAt count stack
                in if length items /= count then Left (StackUnderflow pc)
                   else let (value, next) = I.allocate state (I.ArrayObject (reverse items))
                        in step (pc + 1) (value : rest) next
          MakeSExpression name count
            | count < 0 -> Left (TypeError "S-expression arity must be nonnegative")
            | otherwise ->
                let (items, rest) = splitAt count stack
                in if length items /= count then Left (StackUnderflow pc)
                   else let (value, next) = I.allocate state (I.SExpressionObject name (reverse items))
                        in step (pc + 1) (value : rest) next
          LoadIndex -> case stack of
            index : object : rest -> do
              position <- runtimeResult (I.expectNumber index)
              value <- runtimeResult (I.readIndex state object position)
              step (pc + 1) (value : rest) state
            _ -> Left (StackUnderflow pc)
          StoreIndex -> case stack of
            value : index : object : rest -> do
              position <- runtimeResult (I.expectNumber index)
              next <- runtimeResult (I.writeIndex state object position value)
              step (pc + 1) rest next
            _ -> Left (StackUnderflow pc)
          MatchFail -> Left NoMatchingPattern
          MatchPattern test -> predicate $ \value -> case test of
            TypeTest kind -> case (kind, value, storedObject value) of
              (IntType, I.Number _, _) -> True
              (ArrayType, _, Just (I.ArrayObject _)) -> True
              (StringType, _, Just (I.StringObject _)) -> True
              (SExpressionType, _, Just (I.SExpressionObject _ _)) -> True
              _ -> False
            TagTest name count -> case storedObject value of
              Just (I.SExpressionObject actual items) -> name == actual && count == length items
              _ -> False
          ObjectLength -> case stack of
            value : rest -> do
              object <- runtimeResult (I.lookupObject state value)
              let size = case object of
                    I.ArrayObject items -> length items
                    I.StringObject text -> length text
                    I.SExpressionObject _ items -> length items
              step (pc + 1) (I.Number size : rest) state
            _ -> Left (StackUnderflow pc)
          ApplyBinOp op -> case stack of
            right : left : rest -> do
              (result, next) <- runtimeResult (I.apply state op left right)
              step (pc + 1) (result : rest) next
            _ -> Left (StackUnderflow pc)
          DefineLabel _ -> step (pc + 1) stack state
          Jump name -> step (target name) stack state
          JumpIfZero name -> branch (== 0) name
          JumpIfNonZero name -> branch (/= 0) name
      where
        step nextPc nextStack = go nextPc nextStack suspended scopes locals control
        finish
          | null scopes = Right state
          | otherwise = Left (TypeError "unclosed scope")
        storedObject (I.Ref address) = Map.lookup address (I.heap state)
        storedObject (I.Number _) = Nothing
        predicate test = case stack of
          value : rest -> step (pc + 1) (I.Number (if test value then 1 else 0) : rest) state
          [] -> Left (StackUnderflow pc)
        branch test name = case stack of
          value : rest -> do
            number <- runtimeResult (I.expectNumber value)
            step (if test number then target name else pc + 1) rest state
          [] -> Left (StackUnderflow pc)
    target name = labels Map.! name + 1
    allocateFrame arguments localCount = LocalState
      (Slots (length arguments) (IntMap.fromDistinctAscList (zip [0 ..] arguments)))
      (Slots localCount IntMap.empty)

data ScopePhase = BuildingScope | ActiveScope
