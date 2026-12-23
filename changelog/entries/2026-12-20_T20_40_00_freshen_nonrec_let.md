---
prs: [3600]
---

# FIXED
Clash no longer gives a non-recursive let-binding the same name as a binding in its right-hand side when it renames them, which could fail normalization with an "accidentally creates shadowing" error.
