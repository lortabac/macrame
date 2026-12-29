-- Fresh lists over lists bound in every way. The b of inner comes after
-- the names of the list: with a at 1 and n elements, it is n + 2.
-- In countEach, each copy counts on from the b before it.
module ListForms where

import Macrame

type F = Int -> Bool -> (Int, Bool)

inner :: Macro (Expr -> Expr)
macro inner e = \b -> (e, b)

count :: Macro ([Expr] -> Expr)
macro count es = \a -> expand inner a
  where _xs = freshLocals es

countEach :: Macro ([[Expr]] -> Expr)
macro countEach ess =
  each [ \a -> expand inner a | es <- ess, let _xs = freshLocals es ]

-- Two elements.
mk :: Macro (Expr -> [Expr])
macro mk e = [e, e]

-- Two more.
app :: Macro ([Expr] -> [Expr])
macro app es = [spread es, 8, 9]

-- The rest of a list: 2.
rest :: Macro ([Expr] -> Expr)
macro rest (_e : es) = \a -> expand inner a
  where _xs = freshLocals es
macro rest [] = 0

restOf :: F
restOf = expand rest [1, 2, 3]

-- A chain that ends in a use: 3.
chain :: F
chain = expand count (1 : expand mk 5)

-- The result of a use: 2.
use :: F
use = expand count (expand mk 5)

-- A spread in a list: 4.
spreadIn :: Macro ([Expr] -> Expr)
macro spreadIn es = expand count [spread es, 7]

spreadInList :: F
spreadInList = expand spreadIn [1, 2, 3]

-- A chain in a spread: 3.
spreadChain :: Macro ([Expr] -> Expr)
macro spreadChain es = expand count [spread (1 : es)]

chainInSpread :: F
chainInSpread = expand spreadChain [1, 2]

-- A loop: 6.
viaLoop :: Macro ([Expr] -> Expr)
macro viaLoop es = expand count (each [ e | e <- es, _n <- [1, 2] ])

loop :: F
loop = expand viaLoop [1, 2, 3]

-- Elements that are a chain and a use: 3 and 4.
viaNested :: Macro ([Expr] -> Expr)
macro viaNested es = expand countEach [1 : es, expand app es]

nestedInClause :: [F]
nestedInClause = expand viaNested [1, 2]

-- The same, written in the module: 3 and 2.
nestedInModule :: [F]
nestedInModule = expand countEach [1 : expand mk 5, expand mk 6]

-- In a tuple: 3.
inTuple :: Macro ((Expr, [Expr]) -> Expr)
macro inTuple (_e, es) = \a -> expand inner a
  where _xs = freshLocals es

tuple :: F
tuple = expand inTuple (0, 1 : expand mk 5)

-- In metadata: 3.
data Tagged = Tagged [Expr]

inMetadata :: Macro (Expr -> Expr)
macro inMetadata (_e :@ Tagged es) = \a -> expand inner a
  where _xs = freshLocals es
macro inMetadata _e = 0

metadata :: F
metadata = expand inMetadata (0 :@ Tagged (1 : expand mk 5))

-- From descOf: 3 constructors, 2 positional fields, 4 record fields.
data T = A Int Bool | B {p :: Int, q :: Int, r :: Int, s :: Int} | C

constructors :: Macro (DataDesc -> Expr)
macro constructors (DataDesc _ cs) = \a -> expand inner a
  where _xs = freshLocals cs

constructorsOf :: F
constructorsOf = expand constructors (expand descOf T)

positional :: Macro (DataDesc -> Expr)
macro positional (DataDesc _ (PosCon _ tys : _)) = \a -> expand inner a
  where _xs = freshLocals tys
macro positional _d = 0

positionalOf :: F
positionalOf = expand positional (expand descOf T)

record :: Macro (DataDesc -> Expr)
macro record (DataDesc _ [_, RecCon _ fs, _]) = \a -> expand inner a
  where _xs = freshLocals fs
macro record _d = 0

recordOf :: F
recordOf = expand record (expand descOf T)
