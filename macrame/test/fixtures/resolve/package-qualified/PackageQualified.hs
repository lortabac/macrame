{-# LANGUAGE PackageImports #-}

module PackageQualified where

import "base" Data.Maybe (Maybe (..))
import qualified "base" Data.List as L

xs :: Maybe [Int]
xs = Just (L.sort [2, 1])

ys :: Maybe Int
ys = L.find (> 1) [1, 2]
