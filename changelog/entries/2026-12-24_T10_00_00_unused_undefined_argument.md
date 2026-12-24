---
issues: [3642]
---

# FIXED
An unused `error` argument of `foldr`, `++`, `zipWith` or `iterateI`, as in `foldr const (error "empty") (x :> Nil)`, no longer makes the whole result undefined.
