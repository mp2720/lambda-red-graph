module Reduct (betaCompatibles) where

import Data.Void (Void, absurd)
import Lambda (Term (..))

-- | @betaCompatibles m = [t_1, ..., t_n]@, such that m -> t_i
-- The `->' relation is defined as:
-- (λx.M)N -> M[x := N]
-- ZM -> ZN, MZ -> NZ if M -> N
-- λx.M -> λx.N
betaCompatibles :: Term Void -> [Term Void]
betaCompatibles (Var _) = []
betaCompatibles (App n m) =
  map (`App` m) (betaCompatibles n)
    ++ map (n `App`) (betaCompatibles m)
    ++ case n of
      Abs k -> [betaReduce k m]
      _ -> []
betaCompatibles (Abs n) = map Abs $ betaCompatibles n
betaCompatibles (Ext e) = absurd e

-- | (λx.M)N = M[x := N]
betaReduce :: Term Void -> Term Void -> Term Void
betaReduce m n = shiftVarIdxs (-1) 0 $ sub m 0 (shiftVarIdxs 1 0 n)
  where
    shiftVarIdxs i c (Var idx)
      | idxInt < c = Var idx
      | otherwise = Var (fromIntegral (idxInt + i))
      where
        idxInt = fromIntegral idx :: Int
    shiftVarIdxs i c (App k l) = App (shiftVarIdxs i c k) (shiftVarIdxs i c l)
    shiftVarIdxs i c (Abs k) = Abs (shiftVarIdxs i (c + 1) k)
    shiftVarIdxs _ _ (Ext e) = absurd e

    sub (Var idx) i e
      | idx == i = e
      | otherwise = Var idx
    sub (App k l) i e = App (sub k i e) (sub l i e)
    sub (Abs k) i e = Abs (sub k (i + 1) (shiftVarIdxs 1 0 e))
    sub (Ext e) _ _ = absurd e

