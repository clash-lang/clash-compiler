---
issues: [760]
prs: [3352]
---

# CHANGED
Clash no longer treats `Signal`, `BiSignalIn`, `BiSignalOut`, and newtypes as synonyms of the type they wrap. Type families applied to a newtype now reduce with the instance of the newtype itself.
