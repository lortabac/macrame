-- A quoter that gives no declarations.
module PendingQuoter (decs) where

import Language.Haskell.TH.Quote (QuasiQuoter (..))

decs :: QuasiQuoter
decs =
  QuasiQuoter
    { quoteExp = undefined,
      quotePat = undefined,
      quoteType = undefined,
      quoteDec = const (pure [])
    }
