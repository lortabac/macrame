{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fplugin-opt=Macrame:resolve-all #-}

-- | A module that starts with a splice. The splice sees the imports
-- only: its Nothing is Prelude's, though the module defines another
-- Nothing later. With resolve-all, comparing it against the module's
-- final environment would wrongly find it ambiguous.
module Examples.FirstSplice (Shadow (..)) where

$(pure (const [] Nothing))

data Shadow = Nothing
