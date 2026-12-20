-- | The top entity returns a newtype of a function, and calls a function with
-- hidden clock, reset and enable that returns that newtype as well. Clash
-- specializes that function and inlines the specialization again.
module NewtypeFunctionInlined where

import Clash.Prelude
import NewtypeFunctionInlinedLib

example ::
  forall dom. KnownDomain dom =>
  Clock dom -> Reset dom -> Enable dom ->
  Circuit (Vec 3 (Stream dom (BitVector 8))) (Stream dom (BitVector 8))
example clk rst ena =
  withClockResetEnable clk rst ena $ debugMux (SNat @1024) (0xA :> 0xB :> 0xC :> Nil)

topEntity ::
  Clock System -> Reset System -> Enable System ->
  Circuit (Vec 3 (Stream System (BitVector 8))) (Stream System (BitVector 8))
topEntity = example
