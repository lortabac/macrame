{-# LANGUAGE TemplateHaskellQuotes #-}

-- A field made by a spread with a mark or a pragma: one macro per case.
module MarkedFields where

import Macrame

strict :: Macro ([Ty] -> Decls)
macro strict tys = [d|
    data T = T Int !(spread tys)
  |]

lazy :: Macro ([Ty] -> Decls)
macro lazy tys = [d|
    data T = T ~(spread tys)
  |]

unpack :: Macro ([Ty] -> Decls)
macro unpack tys = [d|
    data T = T {-# UNPACK #-} (spread tys)
  |]

noUnpack :: Macro ([Ty] -> Decls)
macro noUnpack tys = [d|
    data T = T {-# NOUNPACK #-} (spread tys)
  |]

newtypeStrict :: Macro ([Ty] -> Decls)
macro newtypeStrict tys = [d|
    newtype T = T !(spread tys)
  |]

record :: Macro ([Field] -> Decls)
macro record fields = [d|
    data T = T {spread :: !fields}
  |]

recordUnpack :: Macro ([Field] -> Decls)
macro recordUnpack fields = [d|
    data T = T {spread :: {-# UNPACK #-} fields}
  |]

constructors :: Macro ([Constr] -> Decls)
macro constructors cons = [d|
    data T = Spread !cons
  |]
