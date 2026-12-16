{-# LANGUAGE TemplateHaskellQuotes #-}

-- A comprehension as a line of a declaration body must make
-- signatures: one macro per case.
module LineNotSignature where

import Macrame

notASignature :: Macro ([Var] -> Decls)
macro notASignature vs = [d|
    each [ v | v <- vs ]
  |]

uppercaseName :: Macro ([Var] -> Decls)
macro uppercaseName vs = [d|
    each [ F :: Int | _v <- vs ]
  |]

qualifiedName :: Macro ([Var] -> Decls)
macro qualifiedName vs = [d|
    each [ M.f :: Int | _v <- vs ]
  |]
