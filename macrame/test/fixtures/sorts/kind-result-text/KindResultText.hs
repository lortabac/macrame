{-# LANGUAGE CPP #-}

-- Non-ASCII text before the body: été, —, 🌳.
module KindResultText where

import Macrame (Decls, Macro)

#define UNUSED 1

#if UNUSED
tabbed :: Macro Decls
macro tabbed = (ä,	b)
#endif
