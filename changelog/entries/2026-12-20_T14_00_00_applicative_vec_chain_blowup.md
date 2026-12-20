---
issues: []
prs: []
---

# FIXED
Compiling `f <$> xs <*> ys <*> ...` over vectors no longer takes time exponential in the number of `<*>`.
