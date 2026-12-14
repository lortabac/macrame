-- Re-exports a macro of A.
module B (swap, other) where

import A (swap)

other :: Int
other = 1
