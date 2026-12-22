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

```meta-lisp
<attach> := (attach <source-cell> <target-cell>
              <attach>
              ...)
```

只需指明 `attach` 的 `<source-cell>` 和 `<target-cell>`，
`<source-complex>` 和 `<target-complex>`
可以从 `attach` 所在的上下文推导出来：

- 顶层 `attach`：
  `<source-complex>` = 当前 cell 的边界复形；
  - 当前 cell = 运行时最近一次 make-cell 创建的 cell。
  `<target-complex>` = 当前定义的 complex 的骨架。

- 嵌套 `attach`（在另一个 `attach` 内）：
  `<source-complex>` = 外层 `<source-cell>` 的边界复形；
  `<target-complex>` = 外层 `<target-cell>` 的边界复形。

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
