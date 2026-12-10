-- Compiled with a test plugin that has no renamer hook: the names are
-- compared after typechecking. 'data Gen = Gen' is added after the
-- plugin ran, so the plugin can't see it, but GHC can.
module Leftover where

x = Gen
