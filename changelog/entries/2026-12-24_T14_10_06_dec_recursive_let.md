---
issues: []
---

# FIXED
A recursive `let` in an alternative of a `case` is no longer built more than once, unless it uses other variables that are bound in that alternative.
