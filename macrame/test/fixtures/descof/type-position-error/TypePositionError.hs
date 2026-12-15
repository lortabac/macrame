{-# LANGUAGE TemplateHaskellQuotes #-}

-- A use written in a type, with a name that is not a type in scope.
module TypePositionError where

import Macrame

-- The type of the first field of the first constructor.
firstFieldType :: Macro (DataDesc -> Ty)
macro firstFieldType (DataDesc _ (PosCon _ (t : _) : _)) = [t| t |]
macro firstFieldType (DataDesc _ (RecCon _ ((_ :: t) : _) : _)) = [t| t |]

t :: expand firstFieldType (expand descOf Missing)
t = 0
