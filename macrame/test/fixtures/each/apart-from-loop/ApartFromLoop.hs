{-# LANGUAGE InstanceSigs, TypeFamilies #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- A signature, a pragma or an associated type between two equations
-- keeps them apart, in a where, an instance or a class body, as at the
-- top of a declaration body: GHC reports them.
module ApartFromLoop where

import Macrame

data Color = Red | Green

class Named a where
  nameOf :: a -> String

whereSignature :: Macro (Var -> [Con] -> Decls)
macro whereSignature v cs = [d|
    v :: Color -> Int
    v c = g c
      where
        each g C | C <- cs = 1
        g :: Color -> Int
        g _ = 0
  |]

wherePragma :: Macro (Var -> [Con] -> Decls)
macro wherePragma v cs = [d|
    v :: Color -> Int
    v c = g c
      where
        each g C | C <- cs = 1
        {-# INLINE g #-}
        g _ = 0
  |]

instancePragma :: Macro (Con -> [Con] -> Decls)
macro instancePragma T cs = [d|
    instance Named T where
      each nameOf C | C <- cs = "one"
      {-# INLINE nameOf #-}
      nameOf _ = "other"
  |]

instanceSignature :: Macro (Con -> [Con] -> Decls)
macro instanceSignature T cs = [d|
    instance Named T where
      each nameOf C | C <- cs = "one"
      nameOf :: T -> String
      nameOf _ = "other"
  |]

expand whereSignature a [Red]

expand wherePragma b [Red]

expand instancePragma Color [Red]

newtype Shade = Shade Color

expand instanceSignature Shade [Shade]

class Sized a where
  type Unit a
  size :: a -> Int

newtype Flag = Flag Bool

data Size = Big | Small

typeBetween :: Macro (Con -> Decls)
macro typeBetween T = [d|
    instance Sized T where
      size (T True) = 1
      type Unit T = Int
      size (T False) = 0
  |]

typeAfterLoop :: Macro (Con -> [Con] -> Decls)
macro typeAfterLoop T cs = [d|
    instance Sized T where
      each size C | C <- cs = 1
      type Unit T = Int
      size _ = 0
  |]

classBody :: Macro ([Con] -> Decls)
macro classBody cs = [d|
    class Kinded a where
      type Kind a
      kindOf :: Color -> a -> Int
      each kindOf C _ | C <- cs = 1
      type Kind a = Int
      kindOf _ _ = 0
  |]

expand typeBetween Flag

expand typeAfterLoop Size [Big]

expand classBody [Red]
