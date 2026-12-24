---
issues: [3648]
---

# FIXED
Clash now reports recursion such as `f (B (x, y)) = negate (f (A (x, y)))` as unsupported, instead of generating wrong HDL for it.
