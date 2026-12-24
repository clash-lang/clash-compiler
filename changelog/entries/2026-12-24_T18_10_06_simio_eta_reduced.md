---
issues: []
---

# FIXED
Clash no longer crashes on `>>=` in `SimIO` with a function that isn't a lambda, such as `readReg a >>= writeReg b`.
