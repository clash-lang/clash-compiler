---
issues: [3577]
prs: [3578]
---

# FIXED
A lazy pattern match on the result of a higher-order function argument, such as `(SimOnly t, a, b) = f i`, no longer duplicates the circuit of `f` when the pattern binds a non-representable value.
