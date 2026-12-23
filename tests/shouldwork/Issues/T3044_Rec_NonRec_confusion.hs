-- | Mapping a newtype constructor over a vector compiles with
-- @-fclash-debug-invariants@, which the testsuite turns on.
module T3044_Rec_NonRec_confusion where

import Clash.Prelude
import Data.Monoid (Sum(..))

topEntity :: Vec 3 (Unsigned 8) -> Vec 3 (Sum (Unsigned 8))
topEntity = map Sum
