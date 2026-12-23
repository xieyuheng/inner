# define-complex

设想一个语法关键词 `define-complex`，
用来定义 cell complex 的构造子函数，
并且生成这个 cell complex 的接口函数族：

```meta-lisp
(define-complex (<complex-name> <arg> ...)
  (define <cell-name> (make-cell <n> <cell-boundary>))
  ...

  <attach>
  ...

  (provide
    (<accessor-name> <name>)
    ...))
```

`attach` 是嵌套的：

- 每次 `attach` 是在某个 `<source-complex>`
  和某个 `<target-complex>` 之间进行的，
  但是我们只需指明 `attach` 的
  `<source-cell>` 和 `<target-cell>`，
  cell 所属的 complex 可以从 cell 反向获得。

```meta-lisp
<attach> := (attach <source-cell> <target-cell>
              <attach>
              ...)
```

辅助性的 endpoints 构造子：

```meta-lisp
(define-complex (make-endpoints)
  (define start (make-cell 0 (make-empty)))
  (define end (make-cell 0 (make-empty)))

  (provide
    (endpoints-start start)
    (endpoints-end end)))
```

带有参数的 complex 构造器 `make-polygon`：

```meta-lisp
(define-complex (make-polygon n)
  (define points
    (list-map (list-range n)
      (lambda (i)
        (make-cell 0 (make-empty)))))

  (define (point i) (list-get points i))

  (define edges
    (list-map (list-range n)
      (lambda (i)
        (define an-edge (make-cell 1 (make-endpoints)))
        (let ((dom (boundary an-edge)))
          (attach (endpoints-start dom) (point i))
          (attach (endpoints-end dom)
            (point (modulo (add1 i) n))))
        an-edge)))

  (define (edge i j)
    (assert-equal (modulo (add1 i) n) (modulo j n))
    (list-get edges (modulo i n)))

  (provide
    (polygon-point point)
    (polygon-edge edge)))
```

torus 构造器：

```meta-lisp
(define-complex (make-torus)
  (define origin (make-cell 0 (make-empty)))

  (define toro (make-cell 1 (make-endpoints)))
  (let ((dom (boundary toro)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define polo (make-cell 1 (make-endpoints)))
  (let ((dom (boundary polo)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define spoke (make-cell 2 (make-polygon 4)))
  (let ((dom (boundary spoke)))
    (attach (polygon-point dom 0) origin)
    (attach (polygon-point dom 1) origin)
    (attach (polygon-point dom 2) origin)
    (attach (polygon-point dom 3) origin)

    (attach (polygon-edge dom 0 1) toro
      (let ((dom (boundary
                   (polygon-edge
                     (boundary spoke) 0 1)))
            (cod (boundary toro)))
        (attach (endpoints-start dom) (endpoints-start cod))
        (attach (endpoints-end dom) (endpoints-end cod))))

    (attach (polygon-edge dom 1 2) polo
      (let ((dom (boundary
                   (polygon-edge
                     (boundary spoke) 1 2)))
            (cod (boundary polo)))
        (attach (endpoints-start dom) (endpoints-start cod))
        (attach (endpoints-end dom) (endpoints-end cod))))

    (attach (polygon-edge dom 2 3) toro
      (let ((dom (boundary
                   (polygon-edge
                     (boundary spoke) 2 3)))
            (cod (boundary toro)))
        (attach (endpoints-start dom) (endpoints-end cod))
        (attach (endpoints-end dom) (endpoints-start cod))))

    (attach (polygon-edge dom 3 0) polo
      (let ((dom (boundary
                   (polygon-edge
                     (boundary spoke) 3 0)))
            (cod (boundary polo)))
        (attach (endpoints-start dom) (endpoints-end cod))
        (attach (endpoints-end dom) (endpoints-start cod)))))

  (provide
    (torus-origin origin)
    (torus-toro toro)
    (torus-polo polo)
    (torus-spoke spoke)))
```

由于我们的 `define-complex` 语言是「浅嵌入」在一个 lisp 中的，
所以可以通过定义函数，对上面重复的代码形成抽象：

```meta-lisp
(define (attach-edge source target)
  (attach source target
    (let ((dom (boundary source))
          (cod (boundary target)))
      (attach (endpoints-start dom) (endpoints-start cod))
      (attach (endpoints-end dom) (endpoints-end cod)))))

(define (attach-edge-inv source target)
  (attach source target
    (let ((dom (boundary source))
          (cod (boundary target)))
      (attach (endpoints-start dom) (endpoints-end cod))
      (attach (endpoints-end dom) (endpoints-start cod)))))
```

从而简化 `make-torus` 的定义：

```meta-lisp
(define-complex (make-torus)
  (define origin (make-cell 0 (make-empty)))

  (define toro (make-cell 1 (make-endpoints)))
  (let ((dom (boundary toro)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define polo (make-cell 1 (make-endpoints)))
  (let ((dom (boundary polo)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define spoke (make-cell 2 (make-polygon 4)))
  (let ((dom (boundary spoke)))
    (attach (polygon-point dom 0) origin)
    (attach (polygon-point dom 1) origin)
    (attach (polygon-point dom 2) origin)
    (attach (polygon-point dom 3) origin)

    (attach-edge (polygon-edge dom 0 1) toro)
    (attach-edge (polygon-edge dom 1 2) polo)
    (attach-edge-inv (polygon-edge dom 2 3) toro)
    (attach-edge-inv (polygon-edge dom 3 0) polo))

  (provide
    (torus-origin origin)
    (torus-toro toro)
    (torus-polo polo)
    (torus-spoke spoke)))
```

TODO 上面用 square 的粘贴构造了二维 torus，
下面用 cube 的粘贴构造三维 torus。
