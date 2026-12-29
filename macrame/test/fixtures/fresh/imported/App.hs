-- The bindings are read again here: same numbers as in one module.
module App where

import Lib (outer, perElement)

two :: Int -> Bool -> (Int, Bool)
two = expand outer [Int, Bool]

copies :: [Int -> Bool -> (Int, Bool)]
copies = expand perElement [[Int], [Bool, Char]]
