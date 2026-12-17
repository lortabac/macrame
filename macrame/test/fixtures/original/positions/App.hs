-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- Eq, Show and Ord are hidden here, and nothing of Lib is imported
-- but the macro.
module App (Thing (..), quoted) where

import Lib (everything)
import Prelude hiding (Eq, Ord, Show)

expand everything Thing
