---
issues: [3624]
---

# FIXED
The (System)Verilog for operations that are the argument of a wider operation, such as `add (a + b) c`, no longer keeps bits that Haskell drops.
