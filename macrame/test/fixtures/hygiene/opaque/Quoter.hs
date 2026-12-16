-- A quoter whose text is a variable name.
module Quoter (var) where

import Language.Haskell.TH (mkName, varE)
import Language.Haskell.TH.Quote (QuasiQuoter (..))

var :: QuasiQuoter
var =
  QuasiQuoter
    { quoteExp = varE . mkName . filter (/= ' '),
      quotePat = undefined,
      quoteType = undefined,
      quoteDec = undefined
    }
