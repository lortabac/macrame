-- freshLocals used in a wrong way, one macro per case.
module Malformed where

import Macrame

f :: Macro ([Ty] -> Expr)
macro f _tys = 1

-- An uppercase fresh list.
m1 :: Macro ([Ty] -> Expr)
macro m1 tys = 1
  where Xs = freshLocals tys

-- Not one operand.
m2 :: Macro ([Ty] -> Expr)
macro m2 _tys = 1
  where xs = freshLocals

m3 :: Macro ([Ty] -> Expr)
macro m3 _tys = 1
  where xs = (freshLocals)

m4 :: Macro ([Ty] -> Expr)
macro m4 tys = 1
  where xs = freshLocals tys tys

m5 :: Macro ([Ty] -> Expr)
macro m5 tys = 1
  where xs = freshLocals each [ ty | ty <- tys ]

m6 :: Macro ([[Ty]] -> Expr)
macro m6 tyss = each [ 1 | tys <- tyss, let xs = freshLocals tys tys ]

-- Below the top.
m7 :: Macro ([Ty] -> Expr)
macro m7 tys = 1
  where n = "a" ++ freshLocals tys

m8 :: Macro ([Ty] -> Expr)
macro m8 tys = 1
  where n = show (freshLocals tys)

m9 :: Macro ([Ty] -> Expr)
macro m9 _tys = 1
  where n = "a" ++ freshLocals

m10 :: Macro ([Ty] -> Expr)
macro m10 _tys = 1
  where n = capitalize freshLocals

m11 :: Macro ([Ty] -> Expr)
macro m11 _tys = 1
  where n = show freshLocals

-- An operand that is not a variable.
m12 :: Macro ([Ty] -> Expr)
macro m12 _tys = 1
  where
    n = "a"
    xs = freshLocals n

m13 :: Macro ([Ty] -> Expr)
macro m13 tys = 1
  where
    xs = freshLocals tys
    ys = freshLocals xs

m14 :: Macro ([Ty] -> Expr)
macro m14 _tys = 1
  where xs = freshLocals [Int]

m15 :: Macro ([Ty] -> Expr)
macro m15 tys = 1
  where xs = freshLocals (expand f tys)

m16 :: Macro ([Ty] -> Expr)
macro m16 tys = 1
  where xs = freshLocals (each [ ty | ty <- tys ])

m17 :: Macro ([Ty] -> Expr)
macro m17 _tys = 1
  where xs = freshLocals nope

m18 :: Macro ([Ty] -> Expr)
macro m18 _tys = 1
  where xs = freshLocals M.tys

m19 :: Macro ([[Ty]] -> Expr)
macro m19 tyss = each [ 1 | tys <- tyss, let xs = freshLocals [Int] ]

-- A loop word as the operand.
m20 :: Macro ([Ty] -> Expr)
macro m20 _tys = 1
  where xs = freshLocals each

-- expand without parentheses: not the name of a macro after it.
m21 :: Macro ([Ty] -> Expr)
macro m21 tys = 1
  where xs = freshLocals expand f tys

-- No form of a name binding.
m22 :: Macro ([Ty] -> Expr)
macro m22 tys = 1
  where xs = freshLocals $ tys

m23 :: Macro ([Ty] -> Expr)
macro m23 tys = 1
  where xs = (freshLocals) tys

m24 :: Macro ([Ty] -> Expr)
macro m24 tys = 1
  where xs = freshLocals @Int tys

m25 :: Macro ([Ty] -> Expr)
macro m25 tys = 1
  where n = capitalize freshLocals tys

m26 :: Macro ([Ty] -> Expr)
macro m26 tys = 1
  where xs = [freshLocals tys]

m27 :: Macro ([Ty] -> Expr)
macro m27 tys = 1
  where n = "a" <> freshLocals tys

m28 :: Macro ([Ty] -> Expr)
macro m28 tys = 1
  where xs | True = freshLocals tys

m29 :: Macro ([Ty] -> Expr)
macro m29 tys = 1
  where xs y = freshLocals tys

m30 :: Macro ([Ty] -> Expr)
macro m30 tys = 1
  where !xs = freshLocals tys

m31 :: Macro ([Ty] -> Expr)
macro m31 tys = 1
  where
    xs = freshLocals ys
      where ys = tys

-- One error: the use of xs adds none.
m32 :: Macro ([Ty] -> Expr)
macro m32 _tys = 1
  where
    xs = freshLocals [Int]
    n = "a" ++ xs

-- The other loop words as the operand.
m33 :: Macro ([Ty] -> Expr)
macro m33 _tys = 1
  where xs = freshLocals spread

m34 :: Macro ([Ty] -> Expr)
macro m34 _tys = 1
  where xs = freshLocals Each

m35 :: Macro ([Ty] -> Expr)
macro m35 _tys = 1
  where xs = freshLocals Spread

-- A loop word as the name: only that error, uppercase or not.
m36 :: Macro ([Ty] -> Expr)
macro m36 tys = 1
  where each = freshLocals tys

m37 :: Macro ([Ty] -> Expr)
macro m37 tys = 1
  where spread = freshLocals tys

m38 :: Macro ([Ty] -> Expr)
macro m38 tys = 1
  where Each = freshLocals tys

m39 :: Macro ([Ty] -> Expr)
macro m39 tys = 1
  where Spread = freshLocals tys
