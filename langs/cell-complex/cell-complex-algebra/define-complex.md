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

每次 `attach` 是在某个 `<source-complex>`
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

    (attach (polygon-edge dom 0 1) toro)
    (let ((dom (boundary
                 (polygon-edge
                   (boundary spoke) 0 1)))
          (cod (boundary toro)))
      (attach (endpoints-start dom) (endpoints-start cod))
      (attach (endpoints-end dom) (endpoints-end cod)))

    (attach (polygon-edge dom 1 2) polo)
    (let ((dom (boundary
                 (polygon-edge
                   (boundary spoke) 1 2)))
          (cod (boundary polo)))
      (attach (endpoints-start dom) (endpoints-start cod))
      (attach (endpoints-end dom) (endpoints-end cod)))

    (attach (polygon-edge dom 2 3) toro)
    (let ((dom (boundary
                 (polygon-edge
                   (boundary spoke) 2 3)))
          (cod (boundary toro)))
      (attach (endpoints-start dom) (endpoints-end cod))
      (attach (endpoints-end dom) (endpoints-start cod)))

    (attach (polygon-edge dom 3 0) polo)
    (let ((dom (boundary
                 (polygon-edge
                   (boundary spoke) 3 0)))
          (cod (boundary polo)))
      (attach (endpoints-start dom) (endpoints-end cod))
      (attach (endpoints-end dom) (endpoints-start cod))))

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
  (attach source target)
  (let ((dom (boundary source))
        (cod (boundary target)))
    (attach (endpoints-start dom) (endpoints-start cod))
    (attach (endpoints-end dom) (endpoints-end cod))))

(define (attach-edge-inv source target)
  (attach source target)
  (let ((dom (boundary source))
        (cod (boundary target)))
    (attach (endpoints-start dom) (endpoints-end cod))
    (attach (endpoints-end dom) (endpoints-start cod))))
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

# 三维 torus (deepseek)

上面用 square 的粘贴构造了二维 torus，
下面用 cube 的粘贴构造三维 torus。

下面把「立方体边界」抽成辅助 complex `make-cube-boundary`，
用坐标访问器 `cube-vertex`、`cube-edge-x/y/z`、`cube-face-x/y/z`，
这样三维 torus 的 3-cell 边界可以写得很短。

先补三个全局辅助函数：

```meta-lisp
(define (attach-edge-directed source target dir)
  (if (eq? dir 'forward)
      (attach-edge source target)
      (attach-edge-inv source target)))

(define (attach-square source target)
  (attach source target)
  (let ((dom (boundary source))
        (cod (boundary target)))
    (attach (polygon-point dom 0) (polygon-point cod 0))
    (attach (polygon-point dom 1) (polygon-point cod 1))
    (attach (polygon-point dom 2) (polygon-point cod 2))
    (attach (polygon-point dom 3) (polygon-point cod 3))
    (attach-edge (polygon-edge dom 0 1) (polygon-edge cod 0 1))
    (attach-edge (polygon-edge dom 1 2) (polygon-edge cod 1 2))
    (attach-edge (polygon-edge dom 2 3) (polygon-edge cod 2 3))
    (attach-edge (polygon-edge dom 3 0) (polygon-edge cod 3 0))))

(define (attach-square-inv source target)
  (attach source target)
  (let ((dom (boundary source))
        (cod (boundary target)))
    (attach (polygon-point dom 0) (polygon-point cod 0))
    (attach (polygon-point dom 1) (polygon-point cod 3))
    (attach (polygon-point dom 2) (polygon-point cod 2))
    (attach (polygon-point dom 3) (polygon-point cod 1))
    (attach-edge-inv (polygon-edge dom 0 1) (polygon-edge cod 3 0))
    (attach-edge-inv (polygon-edge dom 1 2) (polygon-edge cod 2 3))
    (attach-edge-inv (polygon-edge dom 2 3) (polygon-edge cod 1 2))
    (attach-edge-inv (polygon-edge dom 3 0) (polygon-edge cod 0 1))))
```

然后是立方体边界：

```meta-lisp
(define-complex (make-cube-boundary)
  (define vertices
    (list-map (list-range 8)
      (lambda (n) (make-cell 0 (make-empty)))))

  (define (vertex i j k)
    (list-get vertices (+ (* i 4) (* j 2) k)))

  (define (add-edge a b)
    (define e (make-cell 1 (make-endpoints)))
    (let ((dom (boundary e)))
      (attach (endpoints-start dom) a)
      (attach (endpoints-end dom) b))
    e)

  (define edges-x
    (list-map (list-range 4)
      (lambda (n)
        (let ((j (quotient n 2))
              (k (modulo n 2)))
          (add-edge (vertex 0 j k) (vertex 1 j k))))))

  (define edges-y
    (list-map (list-range 4)
      (lambda (n)
        (let ((i (quotient n 2))
              (k (modulo n 2)))
          (add-edge (vertex i 0 k) (vertex i 1 k))))))

  (define edges-z
    (list-map (list-range 4)
      (lambda (n)
        (let ((i (quotient n 2))
              (j (modulo n 2)))
          (add-edge (vertex i j 0) (vertex i j 1))))))

  (define (edge-x j k) (list-get edges-x (+ (* j 2) k)))
  (define (edge-y i k) (list-get edges-y (+ (* i 2) k)))
  (define (edge-z i j) (list-get edges-z (+ (* i 2) j)))

  (define (add-face v0 v1 v2 v3 e0 d0 e1 d1 e2 d2 e3 d3)
    (define f (make-cell 2 (make-polygon 4)))
    (let ((dom (boundary f)))
      (attach (polygon-point dom 0) v0)
      (attach (polygon-point dom 1) v1)
      (attach (polygon-point dom 2) v2)
      (attach (polygon-point dom 3) v3)
      (attach-edge-directed (polygon-edge dom 0 1) e0 d0)
      (attach-edge-directed (polygon-edge dom 1 2) e1 d1)
      (attach-edge-directed (polygon-edge dom 2 3) e2 d2)
      (attach-edge-directed (polygon-edge dom 3 0) e3 d3))
    f)

  (define faces-x
    (list
      (add-face (vertex 0 0 0) (vertex 0 1 0)
                (vertex 0 1 1) (vertex 0 0 1)
                (edge-y 0 0) 'forward
                (edge-z 0 1) 'forward
                (edge-y 0 1) 'inverse
                (edge-z 0 0) 'inverse)
      (add-face (vertex 1 0 0) (vertex 1 1 0)
                (vertex 1 1 1) (vertex 1 0 1)
                (edge-y 1 0) 'forward
                (edge-z 1 1) 'forward
                (edge-y 1 1) 'inverse
                (edge-z 1 0) 'inverse)))

  (define faces-y
    (list
      (add-face (vertex 0 0 0) (vertex 1 0 0)
                (vertex 1 0 1) (vertex 0 0 1)
                (edge-x 0 0) 'forward
                (edge-z 1 0) 'forward
                (edge-x 0 1) 'inverse
                (edge-z 0 0) 'inverse)
      (add-face (vertex 0 1 0) (vertex 1 1 0)
                (vertex 1 1 1) (vertex 0 1 1)
                (edge-x 1 0) 'forward
                (edge-z 1 1) 'forward
                (edge-x 1 1) 'inverse
                (edge-z 0 1) 'inverse)))

  (define faces-z
    (list
      (add-face (vertex 0 0 0) (vertex 1 0 0)
                (vertex 1 1 0) (vertex 0 1 0)
                (edge-x 0 0) 'forward
                (edge-y 1 0) 'forward
                (edge-x 1 0) 'inverse
                (edge-y 0 0) 'inverse)
      (add-face (vertex 0 0 1) (vertex 1 0 1)
                (vertex 1 1 1) (vertex 0 1 1)
                (edge-x 0 1) 'forward
                (edge-y 1 1) 'forward
                (edge-x 1 1) 'inverse
                (edge-y 0 1) 'inverse)))

  (define (face-x i) (list-get faces-x i))
  (define (face-y j) (list-get faces-y j))
  (define (face-z k) (list-get faces-z k))

  (provide
    (cube-vertex vertex)
    (cube-edge-x edge-x)
    (cube-edge-y edge-y)
    (cube-edge-z edge-z)
    (cube-face-x face-x)
    (cube-face-y face-y)
    (cube-face-z face-z)))
```

三维 torus：

```meta-lisp
(define-complex (make-torus-3)
  (define origin (make-cell 0 (make-empty)))

  (define x-loop (make-cell 1 (make-endpoints)))
  (let ((dom (boundary x-loop)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define y-loop (make-cell 1 (make-endpoints)))
  (let ((dom (boundary y-loop)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define z-loop (make-cell 1 (make-endpoints)))
  (let ((dom (boundary z-loop)))
    (attach (endpoints-start dom) origin)
    (attach (endpoints-end dom) origin))

  (define (add-2-torus-face a-loop b-loop)
    (define f (make-cell 2 (make-polygon 4)))
    (let ((dom (boundary f)))
      (attach (polygon-point dom 0) origin)
      (attach (polygon-point dom 1) origin)
      (attach (polygon-point dom 2) origin)
      (attach (polygon-point dom 3) origin)
      (attach-edge (polygon-edge dom 0 1) a-loop)
      (attach-edge (polygon-edge dom 1 2) b-loop)
      (attach-edge-inv (polygon-edge dom 2 3) a-loop)
      (attach-edge-inv (polygon-edge dom 3 0) b-loop))
    f)

  (define xy-face (add-2-torus-face x-loop y-loop))
  (define xz-face (add-2-torus-face x-loop z-loop))
  (define yz-face (add-2-torus-face y-loop z-loop))

  (define solid (make-cell 3 (make-cube-boundary)))
  (let ((dom (boundary solid)))
    ;; 8 个顶点 -> origin
    (attach (cube-vertex dom 0 0 0) origin)
    (attach (cube-vertex dom 1 0 0) origin)
    (attach (cube-vertex dom 0 1 0) origin)
    (attach (cube-vertex dom 1 1 0) origin)
    (attach (cube-vertex dom 0 0 1) origin)
    (attach (cube-vertex dom 1 0 1) origin)
    (attach (cube-vertex dom 0 1 1) origin)
    (attach (cube-vertex dom 1 1 1) origin)

    ;; 12 条边 -> x-loop / y-loop / z-loop
    (attach-edge (cube-edge-x dom 0 0) x-loop)
    (attach-edge (cube-edge-x dom 0 1) x-loop)
    (attach-edge (cube-edge-x dom 1 0) x-loop)
    (attach-edge (cube-edge-x dom 1 1) x-loop)

    (attach-edge (cube-edge-y dom 0 0) y-loop)
    (attach-edge (cube-edge-y dom 0 1) y-loop)
    (attach-edge (cube-edge-y dom 1 0) y-loop)
    (attach-edge (cube-edge-y dom 1 1) y-loop)

    (attach-edge (cube-edge-z dom 0 0) z-loop)
    (attach-edge (cube-edge-z dom 0 1) z-loop)
    (attach-edge (cube-edge-z dom 1 0) z-loop)
    (attach-edge (cube-edge-z dom 1 1) z-loop)

    ;; 6 个面 -> 3 个 2-cell，每个方向一正一反
    (attach-square     (cube-face-z dom 0) xy-face)
    (attach-square-inv (cube-face-z dom 1) xy-face)

    (attach-square     (cube-face-y dom 0) xz-face)
    (attach-square-inv (cube-face-y dom 1) xz-face)

    (attach-square     (cube-face-x dom 0) yz-face)
    (attach-square-inv (cube-face-x dom 1) yz-face))

  (provide
    (torus3-origin origin)
    (torus3-x-loop x-loop)
    (torus3-y-loop y-loop)
    (torus3-z-loop z-loop)
    (torus3-xy-face xy-face)
    (torus3-xz-face xz-face)
    (torus3-yz-face yz-face)
    (torus3-solid solid)))
```

这里的关键是：`make-cube-boundary` 提供坐标访问器；
三维 torus 的 3-cell 把立方体的 8 个顶点映到 `origin`，
12 条边分别映到 `x-loop`、`y-loop`、`z-loop`，
6 个面分别映到 `xy-face`、`xz-face`、`yz-face`，
每个方向一正一反。
`attach-square` / `attach-square-inv`
负责把立方体面的 square 边界映到目标 2-cell 的 square 边界。

# define-object-type

我发现其实我不需要一个特殊的 `define-complex` 语法，
而是可以设计一个一般的 `define-object-type` 语法。

一种简单的 OOP 语法，不支持继承，
声明构造函数，直接返回用 array 所代表的 object，
然后生成每个 field 的访问函数。

并且可以完全融入 meta-lisp 的类型系统，
而不依赖动态类型语言的属性。

在 meta-lisp 中，
之所以在 `define-struct-type` 之外，
还需要 `define-object-type`，
是因为 field 之间有依赖关系，
构造器在构造后面的 field 时，
要依赖前面的 field 的值。

```meta-lisp
(define-object-type endpoints-t
  (make-endpoints)

  (define start (make-cell 0 (make-empty)))
  (define end (make-cell 0 (make-empty)))

  (provide
    (endpoints-start start cell-t)
    (endpoints-end end cell-t)))

(define-object-type polygon-t
  (make-polygon (n int-t))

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
    (polygon-point point (-> int-t cell-t))
    (polygon-edge edge (-> int-t int-t cell-t))))

(define (attach-edge source target)
  (attach source target)
  (let ((dom (boundary source))
        (cod (boundary target)))
    (attach (endpoints-start dom) (endpoints-start cod))
    (attach (endpoints-end dom) (endpoints-end cod))))

(define (attach-edge-inv source target)
  (attach source target)
  (let ((dom (boundary source))
        (cod (boundary target)))
    (attach (endpoints-start dom) (endpoints-end cod))
    (attach (endpoints-end dom) (endpoints-start cod))))

(define-object-type torus-t
  (make-torus)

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
    (torus-origin origin cell-t)
    (torus-toro toro cell-t)
    (torus-polo polo cell-t)
    (torus-spoke spoke cell-t)))
```
