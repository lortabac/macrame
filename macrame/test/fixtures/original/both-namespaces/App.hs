-- Imports that serve only macros are reported unused for now.
{-# OPTIONS_GHC -Wno-unused-imports #-}

{-# LANGUAGE DataKinds #-}

module App (mkIt, q, p) where

import Data.Proxy (Proxy (..))
import Lib (make, onCode, onTy)

expand make

q :: Proxy (expand onTy)
q = Proxy

expand onCode
