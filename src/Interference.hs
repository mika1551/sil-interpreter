module Interference
  ( Graph, Analysis(..), Live(..), analyzeIR, renderAnalysis ) where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (foldl', intercalate)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Machine (Instruction(..))
import RegisterIR

type Registers = S.Set Register
type Graph = M.Map Register Registers

data Live = Live { liveIn :: Registers, liveOut :: Registers }
  deriving (Eq, Show)

data Analysis = Analysis
  { functionName :: Maybe String
  , listing :: [(IR, Live)]
  , interference :: Graph
  } deriving (Eq, Show)

analyzeIR :: [IR] -> Either String [Analysis]
analyzeIR = traverse analyze . splitFunctions
operands :: IR -> (Registers, Registers)
operands ir = case ir of
  Compute dst _ args -> (S.fromList args, S.singleton dst)
  Move dst src -> (S.singleton src, S.singleton dst)
  Effect _ args -> (S.fromList args, S.empty)

analyze :: (Maybe String, [IR]) -> Either String Analysis
analyze (name, code) = do
  successors <- IM.traverseWithKey edges instructions
  let predecessors = IM.fromListWith IS.union
        [(j, IS.singleton i) | (i, js) <- IM.toList successors, j <- js]
      initial = IM.map (const (Live S.empty S.empty)) instructions
      solve pending states = case IS.maxView pending of
        Nothing -> states
        Just (i, rest) ->
          let (uses, defs) = facts IM.! i
              out = S.unions [liveIn (states IM.! j) | j <- successors IM.! i]
              entry = uses `S.union` (out S.\\ defs)
              next = if entry == liveIn (states IM.! i) then rest
                     else IS.union rest (IM.findWithDefault IS.empty i predecessors)
          in solve next (IM.insert i (Live entry out) states)
      rows = zip code (IM.elems (solve (IM.keysSet instructions) initial))
  pure (Analysis name rows (buildGraph rows))
  where
    instructions = IM.fromDistinctAscList (zip [0..] code)
    facts = IM.map operands instructions
    labels = M.fromList [(label,i) | (i,Effect (DefineLabel label) _) <- IM.toList instructions]
    edges i ir =
      let fall = [i+1 | IM.member (i+1) instructions]
          jump label rest = case M.lookup label labels of
            Just j -> Right (j:rest)
            Nothing -> Left ("Unknown IR label " ++ show label)
      in case ir of
        Effect (Jump label) _ -> jump label []
        Effect (JumpIfZero label) _ -> jump label fall
        Effect (JumpIfNonZero label) _ -> jump label fall
        Effect End _ -> Right []
        Effect MatchFail _ -> Right []
        _ -> Right fall

buildGraph :: [(IR, Live)] -> Graph
buildGraph rows = foldl' addRow initial rows
  where
    entry = case rows of
      [] -> S.empty
      (_,l):_ -> liveIn l
    initial = M.fromSet (`S.delete` entry) entry
    addRow graph (ir,l) =
      let (uses,defs) = operands ir
          nodes = S.foldl' (\g r -> M.insertWith S.union r S.empty g) graph (uses <> defs)
      in S.foldl' (\g r -> connect g r (S.delete r (liveOut l))) nodes defs
    connect graph r neighbors = S.foldl'
      (\g s -> M.insertWith S.union s (S.singleton r) g)
      (M.insertWith S.union r neighbors graph) neighbors

ranges :: [(IR, Live)] -> M.Map Register [(Int,Int)]
ranges rows = foldr add M.empty (zip [1..] rows)
  where
    add (i,(ir,l)) acc =
      let (_,defs) = operands ir
          after = extend (2*i+1) S.empty (liveOut l) acc
      in extend (2*i) defs (liveIn l) after
    extend point breaks regs acc = S.foldl' (\m r -> M.alter (Just . merge r) r m) acc regs
      where
        merge r (Just ((start,end):xs))
          | start == point+1 && S.notMember r breaks = (point,end):xs
        merge _ xs = (point,point):maybe [] id xs

renderAnalysis :: Bool -> [Analysis] -> String
renderAnalysis detailed = intercalate "\n" . map render
  where
    reg (V n) = "v" ++ show n
    regs rs = "{" ++ intercalate ", " (map reg (S.toAscList rs)) ++ "}"
    point p = show (p `div` 2) ++ if even p then ".in" else ".out"
    segment (a,b) = if a == b then point a else point a ++ "-" ++ point b
    render (Analysis name rows graph) = unlines $
      [maybe "main" ("function " ++) name] ++
      (if detailed then details rows else []) ++
      ["Interference"] ++ ["  " ++ reg r ++ "  " ++ regs ns | (r,ns) <- M.toAscList graph]
    details rows =
      [show i ++ "  " ++ line ++ "    in " ++ regs (liveIn l) ++ "  out " ++ regs (liveOut l)
      | (i,(line,(_,l))) <- zip [1::Int ..] (zip (lines (renderIR (map fst rows))) rows)] ++
      ["Live ranges"] ++
      ["  " ++ reg r ++ "  " ++ intercalate ", " (map segment spans)
      | (r,spans) <- M.toAscList (ranges rows)]
