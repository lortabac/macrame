{-# LANGUAGE TemplateHaskell #-}

-- Only the second mempty is captured, as the last statement of a do. Up
-- to 9.12 GHC keeps only the place of the statement in a top-level
-- splice, so the first one is an extra error.
module SameSpellingExtraErrorDo where

import Macrame

end :: Macro (Expr -> Expr)
macro end z = do { _ <- Just (); z }

second :: Macro (Var -> Expr)
macro second v = (mempty, \v -> expand end mempty)

$(const (pure []) (expand second mempty :: (Maybe (), Maybe () -> Maybe ())))
