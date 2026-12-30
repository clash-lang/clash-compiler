---
issues: [3638]
---

# FIXED
Clash no longer duplicates the logic of higher-order functions whose function argument is a primitive, such as `foldr xor low v`, when the result is used more than once.
