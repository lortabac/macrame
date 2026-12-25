{-# LANGUAGE FieldSelectors #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The same description in another module, through the derive
-- shorthand. Text, in the description, is resolved where it is
-- written: this module doesn't import it.
module Examples.Json.Derived (User (..)) where

import Examples.Json.Consumers (derive, deriveFromJSON, deriveToJSON, record)
import Examples.Json.User (user)

expand derive user [record, deriveToJSON, deriveFromJSON]
