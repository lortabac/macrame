-- | Unit tests: a name and a check.
module Spec.Test
  ( -- * Types
    Test (..),
    Verdict (..),
  )
where

-- | The result of a test.
data Verdict
  = Passed
  | -- | What went wrong.
    FailedWith String

-- | A named check.
data Test = Test
  { name :: String,
    run :: IO Verdict
  }
