---
issues: [3570]
prs: [3576]

---

# FIXED
Clash no longer crashes on `writeWordArray#`, `setByteArray#`, `copyByteArray#`, `copyAddrToByteArray#` or `shrinkMutableByteArray#` with constant arguments that reach outside the array.
