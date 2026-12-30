---
issues: [3636]
---

# FIXED
Clash could generate wrong HDL for a local function that is used more than once, such as directly and as an argument of `foldr` or `zipWith`.
