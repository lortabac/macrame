{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- Strictness marks, UNPACK pragmas, deriving clauses, docs and kind
-- signatures play no part.
module Ignored where

import Data.Kind (Type)
import Macrame

-- Each constructor's name and how many fields it has.
outline :: Macro (DataDesc -> Expr)
macro outline (DataDesc _ cs) = expand constrs cs

constrs :: Macro ([Constr] -> Expr)
macro constrs [] = []
macro constrs (PosCon c tys : rest) = (n, expand count tys) : expand constrs rest
  where n = show c
macro constrs (RecCon c fs : rest) = (n, expand countFields fs) : expand constrs rest
  where n = show c

count :: Macro ([Ty] -> Expr)
macro count [] = 0
macro count (_ : ts) = 1 + expand count ts

countFields :: Macro ([Field] -> Expr)
macro countFields [] = 0
macro countFields (_ : fs) = 1 + expand countFields fs

-- The field names of the first record constructor.
labels :: Macro (DataDesc -> Expr)
macro labels (DataDesc _ cs) = expand recLabels cs

recLabels :: Macro ([Constr] -> Expr)
macro recLabels [] = []
macro recLabels (RecCon _ fs : _) = expand names fs
macro recLabels (PosCon _ _ : rest) = expand recLabels rest

names :: Macro ([Field] -> Expr)
macro names [] = []
macro names ((f :: _) : rest) = n : expand names rest
  where n = show f

-- The type of the first field of the first constructor.
firstFieldType :: Macro (DataDesc -> Ty)
macro firstFieldType (DataDesc _ (PosCon _ (t : _) : _)) = [t| t |]
macro firstFieldType (DataDesc _ (RecCon _ ((_ :: t) : _) : _)) = [t| t |]

-- | A type with marks.
data S = S !Int {-# UNPACK #-} !Int ~Int deriving (Show)

type R :: Type

-- | A record.
data R = R
  { -- | The first field.
    a :: !Int,
    b, c :: {-# UNPACK #-} !Int -- ^ Two more.
  }

data W :: Type

data D
  = -- | A constructor.
    D Int
  | E {}

ss :: [(String, Int)]
ss = expand outline (expand descOf S)

rs :: [(String, Int)]
rs = expand outline (expand descOf R)

ws :: [(String, Int)]
ws = expand outline (expand descOf W)

ds :: [(String, Int)]
ds = expand outline (expand descOf D)

rLabels :: [String]
rLabels = expand labels (expand descOf R)

sFirst :: expand firstFieldType (expand descOf S)
sFirst = 0

rFirst :: expand firstFieldType (expand descOf R)
rFirst = 0
