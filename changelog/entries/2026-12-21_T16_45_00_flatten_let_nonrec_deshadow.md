---
prs: [3600]
---

# FIXED
Clash no longer makes a non-recursive let-binding refer to itself when it flattens nested let-expressions whose binders shadow a variable in scope.
