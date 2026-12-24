---
issues: []
---

# CHANGED
When a function matches on a tuple with a clock, reset or enable, the ports for its parts are now named after the variables in the pattern. For example, `f (clk, rst) = ..` gets ports `clk` and `rst`. This includes top entities without port names in their annotation.
