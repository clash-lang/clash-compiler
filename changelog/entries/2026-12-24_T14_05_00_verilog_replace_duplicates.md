---
issues: [3629]
---

# FIXED
The Verilog for `replace` no longer shifts in zeros for `replace i (shiftR x 1) v` with a negative `x`, and no longer copies the logic for the new value for every element of the vector.
