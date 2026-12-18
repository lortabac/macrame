-- A method binder is not a reference: the field name here never
-- counts against it.
module App where

import Desc (labelRec, nameRec)
import Gen (record, named, namedVia)

expand record (expand nameRec)

expand record (expand labelRec)

expand named (expand nameRec)

expand namedVia (expand labelRec)
