-- Names after expand that are not in scope.
module UnknownMacroNotInScope where

import Macrame

x = expand nope 1

y :: expand nope2 Int
y = 1

m :: Macro Expr
macro m = expand nope3 1
