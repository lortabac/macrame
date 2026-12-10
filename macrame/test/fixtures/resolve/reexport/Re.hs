-- Stands for a module compiled without the plugin. The runner adds the
-- plugin to every module, which changes nothing here: Re's interface is
-- the same either way.
module Re (module Base) where

import Base
