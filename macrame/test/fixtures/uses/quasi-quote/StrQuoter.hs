-- A quoter that gives its text as a string.
module StrQuoter (str) where

import Language.Haskell.TH (stringE)
import Language.Haskell.TH.Quote (QuasiQuoter (..))

str :: QuasiQuoter
str =
  QuasiQuoter
    { quoteExp = stringE,
      quotePat = undefined,
      quoteType = undefined,
      quoteDec = undefined
    }
