---
issues: [3625]
---

# FIXED
The lowest number of a `Signed` type, such as `-128 :: Signed 8`, no longer turns into a positive number in (System)Verilog when used in a wider operation.
