{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE NamedFieldPuns #-}

-- A pun stands for label = name: the name is renamed, the label is not.
module Record where

import Data.Monoid qualified as M
import Macrame

mk :: Macro Decls
macro mk = [d|
    data T = T { name :: String }

    mkT :: String -> T
    mkT name = T { name = name }

    mkT' :: String -> T
    mkT' name = T { name }

    unT :: T -> String
    unT T { name } = name

    rename :: String -> T -> T
    rename name r = r { name }
  |]

expand mk

-- A qualified label binds the name without the qualifier.
qualified :: Macro (Expr -> Expr)
macro qualified x = (\M.Sum { M.getSum } -> getSum + x) (M.Sum 1)

getSum :: Int
getSum = 2

three :: Int
three = expand qualified getSum
