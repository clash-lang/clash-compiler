---
prs: [3600]
---

# FIXED
Clash no longer makes a non-recursive let-binding that shadows a variable in scope refer to itself when it merges the binding with nested let-expressions.
