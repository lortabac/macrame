-- After expand descOf OwnAsRecord.User the type is OwnAsRecord.User and
-- its constructor User: the repeated T of asRecord does not match.
module OwnAsRecord where

import Macrame

data RecordDesc = Record Con [Field]

asRecord :: Macro (DataDesc -> RecordDesc)
macro asRecord (DataDesc T [RecCon T fields]) = Record T fields

recordLabels :: Macro (RecordDesc -> Expr)
macro recordLabels (Record _ fs) = expand names fs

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

data User = User { userName :: String }

userFields :: [String]
userFields = expand recordLabels (expand asRecord (expand descOf OwnAsRecord.User))
