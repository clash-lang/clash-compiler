---
issues: [3641]
---

# FIXED
Clash no longer takes exponential time to compile a chain of constants, such as `iterateI (\x -> x * x + 1) 1`.
