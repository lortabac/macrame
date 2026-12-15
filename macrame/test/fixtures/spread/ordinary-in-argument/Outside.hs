-- The clause rules don't apply in module code: arguments read as code,
-- with spread and Spread as ordinary names, are copied unchanged.
module Outside where

import Macrame

data Box = Spread Int

data R = R {spread :: Int}

direct :: Macro (Expr -> Expr)
macro direct x = x

f :: Int -> Int -> Int
f = (+)

a :: R -> Int
a = expand direct (\x -> f 1 (spread x))

b :: Box -> Int
b = expand direct (\v -> case v of Spread n -> n)

c :: R
c = expand direct (let r = R {spread = 1} in r {spread = 2})

d :: [Int]
d = expand direct (let each = R 3 in [spread each, Spread 1 `seq` 2])

g :: Int
g = expand direct (let spread = 1 in (spread, spread) `seq` spread)
