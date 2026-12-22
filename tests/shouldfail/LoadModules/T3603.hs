{-# OPTIONS_GHC -fplugin=CheckedLiterals #-}

module T3603 where

import Clash.Prelude

-- The plugin rejects literal 3, as it does not fit in 'Index 3'.
topEntity :: Index 3 -> Bool
topEntity 1 = True
topEntity 3 = True
topEntity _ = False
