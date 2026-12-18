{-# LANGUAGE TemplateHaskell #-}

-- A declaration splice defines (:@), in a later group.
module Spliced where

data Before = Before

$([d| data Q = Int :@ Int |])
