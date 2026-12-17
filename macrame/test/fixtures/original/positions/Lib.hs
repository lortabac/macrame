{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- Names in every other place: deriving clauses, standalone deriving,
-- type family instances, associated types, an INLINE pragma and a
-- signature in an instance, a name quote.
module Lib (everything) where

import Language.Haskell.TH.Syntax (Name)
import Macrame (Con, Decls, Macro)

helper :: Int
helper = 1

type family Fam a

class Assoc a where
  type AT a
  assocM :: a -> AT a

class Marked a where
  mark :: a -> Int
  mark _ = 0

everything :: Macro (Con -> Decls)
macro everything T = [d|
    data T = T deriving (Eq, Show)

    deriving instance Ord T

    type instance Fam T = Int

    instance Assoc T where
      type AT T = Bool
      assocM _ = True

    instance Marked T where
      {-# INLINE mark #-}
      mark :: T -> Int
      mark _ = 1

    quoted :: Name
    quoted = 'helper
  |]
