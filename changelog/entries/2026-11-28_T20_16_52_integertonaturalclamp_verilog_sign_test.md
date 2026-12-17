---
issues: [3572]
prs: [3576]

---

# FIXED
In Verilog and SystemVerilog, `integerToNaturalClamp` now gives 0 for a negative number, and `integerToNaturalThrow` an undefined value.
