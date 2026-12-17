---
issues: [3584]
prs: []
---

# FIXED
Clash no longer hangs on recursive newtypes such as `newtype S = S [S]`.
