---
issues: []
---

# FIXED
Clash can now compile functions that rearrange a `Vec` of functions, such as `reverse`, `select` and `transpose`, and `LR` and `BR` patterns on an `RTree` of functions, if the `Vec` or `RTree` depends on a run-time value.
