-- Fields whose type comes from another package.
module MalformedShapeFieldImported where

import Macrame (Expr, Macro)
import Shape (Boxed, Person)

data WithDouble = WithDouble Double

data WithString = WithString String

data WithMaybe = WithMaybe (Maybe Int)

data Twice = Twice Int Int

data Mid = Mid Int

data Top = Top Mid

data HasPerson = HasPerson Person

data HasBoxed = HasBoxed Boxed

data WithBool = WithBool Bool Ordering

double :: Macro (WithDouble -> Expr)
macro double _x = 1

string :: Macro (WithString -> Expr)
macro string _x = 1

maybe' :: Macro (WithMaybe -> Expr)
macro maybe' _x = 1

pair :: Macro (Mid -> Twice -> Expr)
macro pair _x _y = 1

top :: Macro (Top -> Expr)
macro top _x = 1

person :: Macro (HasPerson -> Expr)
macro person _x = 1

boxed :: Macro (HasBoxed -> Expr)
macro boxed _x = 1

fine :: Macro (WithBool -> Expr)
macro fine _x = 1
