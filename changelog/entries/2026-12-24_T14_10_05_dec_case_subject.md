---
issues: []
---

# FIXED
If both branches of an `if` call the same higher-order function, such as `map`, the condition is no longer built once per vector element. Conditions of an `if` inside those branches still are.
