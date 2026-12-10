module SuspendedCycle where

import Macrame (Macro)

type A = B

type B = A

cyclic :: Macro A
macro cyclic = 1
