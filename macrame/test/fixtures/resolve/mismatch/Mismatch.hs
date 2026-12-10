-- The test plugin adds 'data Gen = Gen' after the plugin ran, so the
-- plugin can't see it, but GHC can.
module Mismatch where

x = Gen
