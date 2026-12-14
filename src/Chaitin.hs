module Chaitin (Color(..), colorGraph, allocate) where

import Data.List (find, foldl', minimumBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import Data.Ratio ((%))
import qualified Data.Set as S
import Interference (Analysis(..), Graph)
import RegisterIR

data Color = Color Int | Spill Int deriving (Eq, Show)

allocate :: Int -> Analysis -> M.Map Register Color
allocate k analysis = colorGraph k costs (interference analysis)
  where
    costs = M.fromListWith (+) [(r,1) | (ir,_) <- listing analysis, r <- refs ir]
    refs (Move dst src) = [dst,src]
    refs (Compute dst _ args) = dst:args
    refs (Effect _ args) = args

colorGraph :: Int -> M.Map Register Int -> Graph -> M.Map Register Color
colorGraph k costs graph = simplify graph [] M.empty
  where
    simplify g stack spills
      | M.null g = foldl' select spills stack
      | Just (v,ns) <- find ((< k) . S.size . snd) (M.toAscList g) =
          simplify (remove v ns g) ((v,ns):stack) spills
      | otherwise =
          let (v,ns) = minimumBy (comparing priority) (M.toAscList g)
          in simplify (remove v ns g) stack (M.insert v (Spill (M.size spills)) spills)
    priority (v,ns) = toInteger (M.findWithDefault 1 v costs) % toInteger (max 1 (S.size ns))
    remove v ns g = S.foldl' (\m u -> M.adjust (S.delete v) u m) (M.delete v g) ns
    select result (v,ns) =
      let used = S.fromList [c | u <- S.toList ns, Just (Color c) <- [M.lookup u result]]
          free = head [c | c <- [0..], S.notMember c used]
      in M.insert v (Color free) result
