---
issues: []
---

# FIXED
Clash now gives an error if a function given to `mealyIO` chooses a register, or a value that contains one, at run time, instead of HDL that loses writes. This includes functions that only read from it.
