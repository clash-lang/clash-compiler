---
issues: []
---

# FIXED
`-fclash-inline-limit` now only stops the inlining of recursive functions. Other functions give a warning (`-Wclash-inline-limit`), so designs that failed at the limit now either compile or take very long.
