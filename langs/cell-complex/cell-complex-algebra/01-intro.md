---
title: intro
---

```meta-lisp
(combine (x v)
  (R x z)
  (S z v))

(combine (x v)
  (glue (z)
    (R x z)
    (S z v)))

(combine (x y w)
  (glue (z)
    (R x y z)
    (S z w)))
```
