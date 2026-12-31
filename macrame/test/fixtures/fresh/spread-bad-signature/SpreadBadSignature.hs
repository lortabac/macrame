-- The arguments of a use of a macro whose signature is wrong are not
-- checked, so a fresh list there counts as a read wherever it stands.
module SpreadBadSignature where

import Macrame

data P = P Int Int

bad :: Macro (Int -> Expr)
macro bad e = e

noSpread :: Macro ([Ty] -> Expr)
macro noSpread tys = expand bad xs
  where xs = freshLocals tys

-- In scope: no error.
inScope :: Macro ([Ty] -> Expr)
macro inScope tys = \(P (Spread xs)) -> expand bad xs
  where xs = freshLocals tys
