---
issues: [3635]
---

# FIXED
Signed operations such as `shiftR`, `quot` and `rem` are no longer unsigned in (System)Verilog if they are used next to an undefined value, `fromEnum`, `textract` or a signed field with an attribute or a custom bit representation.
