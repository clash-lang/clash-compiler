---
issues: [3650]
---

# FIXED
`pack (f x)`, where `f` always returns `errorX`, now has undefined bits in HDL, instead of making every expression that uses it undefined.
