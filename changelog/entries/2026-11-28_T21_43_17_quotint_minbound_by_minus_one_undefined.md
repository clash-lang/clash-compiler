---
issues: [3571]
prs: [3576]

---

# CHANGED
Clash now evaluates `quotInt#`, `quotRemInt#`, `divInt#`, `GHC.Base.quotInt` and `GHC.Base.divInt` of a constant `minBound` and -1 to an undefined result, like the sized versions of these primitives.
