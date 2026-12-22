# category-t

```meta-lisp
(define-struct category-t
  (object-t type-t)
  (morphism-t (-> object-t object-t type-t))
  (id (forall ((x object-t)) (morphism-t x x)))
  (compose
    (forall ((x object-t)
             (y object-t)
             (z object-t))
      (forall ((f (morphism-t x y))
               (g (morphism-t y z)))
        (morphism-t x z))))
  (id-left
    (forall ((x object-t)
             (y object-t))
      (forall ((f (morphism-t x y)))
        (the-equal-t (morphism-t x y)
          ((compose x x y) (id x) f)
          f))))
  (id-right
    (forall ((x object-t)
             (y object-t))
      (forall ((f (morphism-t x y)))
        (the-equal-t (morphism-t x y)
          ((compose x y y) f (id y))
          f))))
  (compose-associative
    (forall ((x object-t)
             (y object-t)
             (z object-t)
             (w object-t))
      (forall ((f (morphism-t x y))
               (g (morphism-t y z))
               (h (morphism-t z w)))
        (the-equal-t (morphism-t x w)
          ((compose x y w) f ((compose y z w) g h))
          ((compose x z w) ((compose x y z) f g) h))))))
```

# functor-t

```meta-lisp
(define-struct functor-t
  (dom category-t)
  (cod category-t)
  (map (-> (category-object-t dom) (category-object-t cod)))
  (fmap (forall ((x (category-object-t dom))
                 (y (category-object-t dom)))
          (forall ((f ((category-morphism-t dom) x y)))
            ((category-morphism-t cod) (map x) (map y)))))
  (fmap-preserve-compose
    (forall ((x (category-object-t dom))
             (y (category-object-t dom))
             (z (category-object-t dom)))
      (forall ((f ((category-morphism-t dom) x y))
               (g ((category-morphism-t dom) y z)))
        (the-equal-t ((category-morphism-t cod) (map x) (map z))
          ((fmap x z) (((category-compose dom) x y z) f g))
          (((category-compose cod) (map x) (map y) (map z))
           ((fmap x y) f)
           ((fmap y z) g))))))
  (fmap-preserve-id
    (forall ((x (category-object-t dom)))
      (the-equal-t ((category-morphism-t cod) (map x) (map x))
        ((fmap x x) (category-id dom x))
        (category-id cod (map x))))))
```
