{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- each and Each used as names in clauses: one macro per case. A
-- qualified each is an ordinary name.
module Reserved where

import Macrame

each :: [Int] -> [Int]
each = reverse

generatorVariable :: Macro ([Expr] -> Expr)
macro generatorVariable xs = each [ 1 | each <- xs ]

generatorConstructor :: Macro ([Con] -> Expr)
macro generatorConstructor cs = each [ 1 | Each <- cs ]

generatorTag :: Macro ([Expr] -> Expr)
macro generatorTag xs = each [ x | x :@ Each <- xs ]

letPlaceholder :: Macro ([Var] -> Expr)
macro letPlaceholder vs = each [ v | v <- vs, let each = "x" ]

asName :: Macro Expr
macro asName = each

asBinder :: Macro Expr
macro asBinder = \each -> 1

asOperator :: Macro (Expr -> Expr)
macro asOperator x = x `each` x

asType :: Macro Ty
macro asType = [t| Maybe each |]

asLabel :: Macro (Expr -> Expr)
macro asLabel r = r.each

constructorValue :: Macro Expr
macro constructorValue = Each

constructorPattern :: Macro Expr
macro constructorPattern = \Each -> 1

recordValue :: Macro Expr
macro recordValue = Each {}

recordPattern :: Macro Expr
macro recordPattern = \Each {} -> 1

afterExpand :: Macro (Expr -> Expr)
macro afterExpand x = expand each x

wherePart :: Macro (Var -> Expr)
macro wherePart v = 1
  where
    each = v

macro each x = x

qualified :: Macro (Expr -> Expr)
macro qualified x = Reserved.each x

ok :: [Int]
ok = expand qualified [1, 2]

equationName :: Macro ([Con] -> Decls)
macro equationName cs = [d|
    each each C | C <- cs = 1
  |]
