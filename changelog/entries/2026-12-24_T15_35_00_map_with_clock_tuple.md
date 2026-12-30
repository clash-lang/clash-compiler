---
issues: []
---

# FIXED
Clash no longer crashes when `map` or another higher-order function gets an `OPAQUE` function that is already applied to a tuple with a clock or reset, as in `map (f (clk, rst)) xs`.
