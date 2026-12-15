{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE TypeFamilies #-}

-- A qualified name at the binder of a type-level declaration.
module QualifiedTypeBinders where

import Macrame

dataCon :: Macro (Con -> Decls)
macro dataCon N = [d| data T1 = N |]

gadtCon :: Macro (Con -> Decls)
macro gadtCon N = [d| data T2 where N :: T2 |]

className :: Macro (Con -> Decls)
macro className N = [d| class N a |]

newtypeName :: Macro (Con -> Decls)
macro newtypeName N = [d| newtype N = MkN Int |]

synonym :: Macro (Con -> Decls)
macro synonym N = [d| type N = Int |]

typeFamily :: Macro (Con -> Decls)
macro typeFamily N = [d| type family N a |]

patternName :: Macro (Con -> Decls)
macro patternName N = [d| pattern N = () |]

expand dataCon M.A

expand gadtCon M.B

expand className M.C

expand newtypeName M.D

expand synonym M.E

expand typeFamily M.F

expand patternName M.G
